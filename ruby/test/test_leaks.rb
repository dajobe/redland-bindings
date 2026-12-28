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
             :librdf_parser_parse_as_stream,:librdf_free_stream]
    originals = names.map{|name| Redland.method(name)}
    new_node,free_node,new_stream,free_stream = originals
    Redland.define_singleton_method(:librdf_new_node_from_node) do |node|
      copy = new_node.call(node)
      made << copy if node.equal?(context)
      copy
    end
    Redland.define_singleton_method(:librdf_free_node) do |node|
      freed << node
      free_node.call(node)
    end
    Redland.define_singleton_method(:librdf_parser_parse_as_stream) do |*args|
      stream = new_stream.call(*args)
      made << stream if stream
      stream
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
     proc{ Parser.ntriples.parse_into_model(@model,ONE_NT,nil,'text') }].each do |call|
      error = assert_raise(RedlandError){ call.call }
      assert_equal('Cannot make a Node from an object of String',error.message)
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
