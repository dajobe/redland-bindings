# -*- coding: utf-8 -*-
require 'test/unit'
require 'rdf/redland'

# librdf objects and strings that the caller must free are freed
class TestLeaks < Test::Unit::TestCase
  include Redland

  S = Uri.new('http://example.org/s')
  P = Uri.new('http://example.org/p')
  ONE_NT = 'file:'+File.expand_path('one.nt',File.dirname(__FILE__))

  def setup
    @context = Node.new(Uri.new('http://example.org/context'))
    @model = Model.new(HashStore.new('memory','test'))
    @statement = Statement.new(S,P,'value')
    @model.add_statement(@statement,@context)
  end

  # Run the block and check that each librdf node made from @context in it, and
  # each librdf stream that a parser returned, is freed once when it ends
  def assert_freed(streams=0)
    made = []
    freed = []
    context = @context.node
    names = [:librdf_new_node_from_node,:librdf_free_node,
             :librdf_parser_parse_as_stream,
             :librdf_parser_parse_string_as_stream,:librdf_free_stream]
    originals = names.map{|name| Redland.method(name)}
    new_node,free_node,new_stream,new_string_stream,free_stream = originals
    Redland.define_singleton_method(:librdf_new_node_from_node) do |node|
      copy = new_node.call(node)
      made << copy if node.equal?(context)
      copy
    end
    Redland.define_singleton_method(:librdf_free_node) do |node|
      freed << node
      free_node.call(node)
    end
    [new_stream,new_string_stream].each do |method|
      Redland.define_singleton_method(method.name) do |*args|
        stream = method.call(*args)
        made << stream if stream
        stream
      end
    end
    Redland.define_singleton_method(:librdf_free_stream) do |stream|
      freed << stream
      free_stream.call(stream)
    end
    begin
      yield
    ensure
      names.zip(originals){|name,method| Redland.define_singleton_method(name,method)}
    end
    assert_equal(1+streams,made.size)
    made.each do |object|
      assert_equal(1,freed.count{|other| other.equal?(object)},"#{object.inspect} freed")
    end
  end

  def test_add()
    assert_freed{ @model.add(S,P,'another',@context) }
    assert_freed{ @model.add_statement(@statement,@context) }
    other = Model.new
    other.add_statement(@statement)
    stream = other.as_stream
    assert_freed{ @model.add_statements(stream,@context) }
  end

  def test_delete()
    assert_freed{ @model.delete_statement(@statement,@context) }
    assert_equal(0,@model.size)
    @model.add_statement(@statement,@context)
    assert_freed{ @model.delete_context(@context) }
    assert_equal(0,@model.size)
  end

  # The stream does not use the node after it was freed
  def test_read()
    stream = nil
    assert_freed{ stream = @model.as_stream(@context) }
    assert_equal(@context,stream.context)
    assert_equal(@statement,stream.current)
    found = nil
    assert_freed{ found = @model.find(S,nil,nil,@context) }
    assert_equal([@statement],found)
  end

  def test_parse()
    parser = Parser.ntriples
    assert_freed(1){ parser.parse_into_model(@model,ONE_NT,nil,@context) }
    assert_equal([@context],@model.contexts)
    string = File.read(File.expand_path('one.nt',File.dirname(__FILE__)))
    assert_freed(1){ parser.parse_string_into_model(@model,string,P,@context) }
    assert_freed(0){ parser.parse_into_model(@model,ONE_NT+'.missing',nil,@context) }
  end

  # The node is also freed when the call does not return
  def test_exception()
    assert_freed do
      assert_raise(NoMethodError){ @model.add_statement(nil,@context) }
    end
  end

  # These objects cannot be made into a node
  def test_bad_context()
    [proc{ @model.add_statement(@statement,'text') },
     proc{ @model.add_statements(@model.as_stream,'text') },
     proc{ @model.delete_statement(@statement,'text') },
     proc{ @model.delete_context('text') },
     proc{ @model.as_stream('text') },
     proc{ @model.find(S,nil,nil,'text') },
     proc{ Parser.ntriples.parse_into_model(@model,ONE_NT,nil,'text') },
     proc{ Parser.ntriples.parse_string_into_model(@model,'',P,'text') }].each do |call|
      error = assert_raise(RedlandError){ call.call }
      assert_equal('Cannot make a Node from an object of String',error.message)
    end
  end

  # Run the block and check that each librdf node that the librdf function
  # called name returned in it was freed once, or belongs to one of the objects
  # that the block returned, whose finalizer frees it.
  def assert_owned(name)
    made = []
    freed = []
    originals = [name,:librdf_free_node].map{|n| [n,Redland.method(n)]}
    new_node,free_node = originals.map{|n,method| method}
    Redland.define_singleton_method(name) do |*args|
      node = new_node.call(*args)
      made << node if node
      node
    end
    Redland.define_singleton_method(:librdf_free_node) do |node|
      freed << node
      free_node.call(node)
    end
    begin
      objects = yield
    ensure
      originals.each{|n,method| Redland.define_singleton_method(n,method)}
    end
    assert_equal(objects.size,made.size)
    made.each do |node|
      owners = objects.count{|object| object.node.equal?(node)}
      owners += freed.count{|other| other.equal?(node)}
      assert_equal(1,owners,"owners of the node from #{name}")
    end
    return objects
  end

  def test_object()
    objects = assert_owned(:librdf_model_get_target){ [@model.object(S,P)] }
    assert_instance_of(Literal,objects[0])
    assert_equal('value',objects[0].value)
    @model.add(P,P,S)
    objects = assert_owned(:librdf_model_get_target){ [@model.object(P,P)] }
    assert_instance_of(Resource,objects[0])
    assert_equal(Node.new(S),objects[0])
    assert_nil(@model.object(P,S))
  end

  def test_subject()
    objects = assert_owned(:librdf_model_get_source){ [@model.subject(P,'value')] }
    assert_instance_of(Resource,objects[0])
    assert_equal(Node.new(S),objects[0])
    assert_nil(@model.subject(P,'other'))
  end

  # No librdf store returns a subject that is a literal, so pretend
  def test_literal_subject()
    original = Redland.method(:librdf_model_get_source)
    Redland.define_singleton_method(:librdf_model_get_source) do |*args|
      Redland.librdf_new_node_from_literal($world.world,'literal','',0)
    end
    objects = assert_owned(:librdf_model_get_source){ [@model.subject(P,'value')] }
    assert_equal('literal',objects[0].value)
  ensure
    Redland.define_singleton_method(:librdf_model_get_source,original)
  end

  def test_binding_values()
    results = Query.new('SELECT ?s ?p ?o WHERE { ?s ?p ?o }').execute(@model)
    expected = [Node.new(S),Node.new(P),Node.new('value')]
    values = assert_owned(:librdf_query_results_get_binding_value){ results.binding_values }
    assert_equal(expected,values)
    values = assert_owned(:librdf_query_results_get_binding_value_by_name) do
      ['s','p','o'].map{|name| results.binding_value_by_name(name)}
    end
    assert_equal(expected,values)
    assert_nil(results.binding_value(3))
    assert_nil(results.binding_value_by_name('other'))
  end

  def test_features()
    feature = 'http://feature.librdf.org/raptor-'
    [[:librdf_parser_get_feature,Parser.new,'scanForRDF'],
     [:librdf_serializer_get_feature,Serializer.new,'relativeURIs']].each do |name,object,option|
      values = assert_owned(name){ [object.feature(feature+option)] }
      assert(values[0].literal?)
      assert_nil(object.feature(feature+'bogus'))
    end
  end

  # Return the resident memory of this process in kilobytes, or nil
  def memory()
    if File.readable?('/proc/self/status')
      return File.read('/proc/self/status')[/^VmRSS:\s*(\d+)/,1].to_i
    end
    size = `ps -o rss= -p #{$$}`.to_i
    return size > 0 ? size : nil
  rescue Errno::ENOENT
    return nil
  end

  # Setting a part of a statement frees the node that was there.  When it does
  # not, each part loses 100 megabytes.
  def test_statement_parts()
    omit('cannot find the memory used') if not memory
    text = 'a'*1_000_000
    [:subject=,:predicate=,:object=].each do |name|
      statement = Statement.new(S,P,'value')
      set = proc do |count|
        count.times do
          node = Redland.librdf_new_node_from_literal($world.world,text,'',0)
          # A librdf node counts its users, so the statement keeps it
          statement.send(name,Struct.new(:node).new(node))
          Redland.librdf_free_node(node)
        end
        GC.start
        memory
      end
      before = set.call(20)
      growth = set.call(100) - before
      assert(growth < 50_000,"memory grew by #{growth} kilobytes with #{name}")
    end
  end

  # The part can be set to itself, and to nothing and back
  def test_statement_same_part()
    [:subject,:predicate,:object].each do |part|
      3.times do
        value = @statement.send(part)
        @statement.send("#{part}=",value)
        assert_equal(value,@statement.send(part))
        @statement.send("#{part}=",nil)
        assert_nil(@statement.send(part))
        @statement.send("#{part}=",value)
      end
    end
    assert_equal(Statement.new(S,P,'value'),@statement)
  end

  # The C string is freed by the SWIG wrapper, so this can only be seen in the
  # memory used.  When it is not freed, 100 calls lose 100 megabytes.
  def test_latin1()
    omit('cannot find the memory used') if not memory
    literal = Literal.new('é'*1_000_000)
    read = proc do |count|
      count.times do
        string = Redland.librdf_node_get_literal_value_as_latin1(literal.node)
        assert_equal(1_000_000,string.bytesize)
        string.clear
      end
      GC.start
      memory
    end
    before = read.call(20)
    growth = read.call(100) - before
    assert(growth < 50_000,"memory grew by #{growth} kilobytes")
  end

end
