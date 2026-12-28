require 'test/unit'
require 'rbconfig'
require 'timeout'
require 'rdf/redland'

# Ruby runs finalizers in any order, so these check that the librdf objects are
# still freed in the order that librdf needs.  Getting it wrong crashes the
# process, makes it hang, or makes librdf print an assertion failure, so the
# scripts run in a Ruby process of their own.
class TestFinalizers < Test::Unit::TestCase
  include Redland

  SETUP = <<'EOS'
require 'rdf/redland'
include Redland
S = Uri.new('http://example.org/s')
P = Uri.new('http://example.org/p')
NTRIPLES = "<http://example.org/s> <http://example.org/p> \"a\" .\n" * 5

def make_model
  model = Model.new
  5.times{|i| model.add(S,P,"value #{i}")}
  model
end

def make_iterator(model)
  model.subjects(P,'value 1'){|s| break}
end

def make_results(model)
  Query.new('CONSTRUCT { ?s ?p ?o } WHERE { ?s ?p ?o }','sparql').execute(model)
end

def make_parser_stream(parser)
  parser.parse_string_as_stream(NTRIPLES,'http://example.org/')
end
EOS

  def run_script(script)
    args = $LOAD_PATH.map{|dir| "-I#{File.expand_path(dir)}"}
    output = ''
    IO.popen([RbConfig.ruby,*args,'-e',SETUP+script,{:err=>[:child,:out]}]) do |io|
      begin
        Timeout.timeout(120){ output = io.read }
      rescue Timeout::Error
        Process.kill(:KILL,io.pid)
        output = 'timed out'
      end
    end
    assert($?.success?,"#{$?}: #{output[0,1000]}")
    assert_equal("done\n",output)
  end

  # The object and what it was made from become garbage together
  def test_drop_parser_and_stream()
    run_script("50.times{ make_parser_stream(Parser.ntriples) }; GC.start; puts 'done'")
  end

  def test_drop_model_and_stream()
    run_script("50.times{ make_model.as_stream }; GC.start; puts 'done'")
  end

  def test_drop_model_and_iterator()
    run_script("50.times{ make_iterator(make_model) }; GC.start; puts 'done'")
  end

  def test_drop_results_and_stream()
    run_script("50.times{ make_results(make_model).as_stream }; GC.start; puts 'done'")
  end

  # All objects are still referenced at exit
  def test_exit()
    run_script(<<'EOS')
$keep = []
20.times do
  model = make_model
  parser = Parser.ntriples
  results = make_results(model)
  $keep << [model,model.as_stream,parser,make_parser_stream(parser),
            results,results.as_stream]
end
puts 'done'
EOS
  end

  # A stream keeps what it needs alive when only the stream is referenced
  def test_stream_outlives_owner()
    run_script(<<'EOS')
streams = []
20.times do
  streams << make_model.as_stream
  streams << make_parser_stream(Parser.ntriples)
  streams << make_results(make_model).as_stream
end
GC.start
streams.each do |stream|
  count = 0
  while not stream.end?
    count += 1 if stream.current
    stream.next
  end
  raise "read #{count} statements" if count != 5
end
puts 'done'
EOS
  end

  # The objects are not kept alive for ever.  Ruby may miss a few.
  def test_objects_are_collected()
    run_script(<<'EOS')
200.times do
  make_model.as_stream
  make_iterator(make_model)
  make_parser_stream(Parser.ntriples)
  make_results(make_model).as_stream
end
# The handles are garbage only after the finalizers have run
3.times{ GC.start }
[Model,Parser,QueryResults,Stream,NodeIterator,LibrdfHandle].each do |c|
  count = ObjectSpace.each_object(c).count
  raise "#{count} of #{c} left" if count > 50
end
puts 'done'
EOS
  end

  # Every blank node made by Node.anon or Node#bnode is freed, and only once.
  # Ruby may miss a few.
  def test_blank_nodes_are_freed()
    run_script(<<'EOS')
$made = []
$freed = []
new_node = Redland.method(:librdf_new_node_from_blank_identifier)
free_node = Redland.method(:librdf_free_node)
Redland.define_singleton_method(:librdf_new_node_from_blank_identifier) do |*args|
  node = new_node.call(*args)
  $made << node.object_id
  node
end
Redland.define_singleton_method(:librdf_free_node) do |node|
  $freed << node.object_id
  free_node.call(node)
end
200.times do |i|
  Node.anon("anon#{i}")
  node = Node.new('text')
  node.bnode("first#{i}")
  node.bnode("second#{i}")
  raise "node is #{node}" if node.blank_identifier != "second#{i}"
end
3.times{ GC.start }
missed = ($made - $freed).size
raise "made #{$made.size} nodes" if $made.size != 600
raise "#{missed} nodes not freed" if missed > 50
raise "a node was freed twice" if $freed.uniq.size != $freed.size
puts 'done'
EOS
  end

  # The models on one store share its statements, also after one has gone
  def test_models_on_one_store()
    ['MemoryStore.new','HashStore.new'].each do |store|
      run_script(<<EOS)
store = #{store}
20.times do |i|
  first = Model.new(store)
  second = Model.new(store)
  first.add(S,P,"first \#{i}")
  second.add(S,P,"second \#{i}")
  raise "sizes \#{first.size} and \#{second.size}" if first.size != second.size
  GC.start
end
model = Model.new(store)
raise "size \#{model.size}" if model.size != 40
stream = model.as_stream
store = model = nil
GC.start
count = 0
while not stream.end?
  count += 1 if stream.current
  stream.next
end
raise "read \#{count} statements" if count != 40
puts 'done'
EOS
    end
  end

  # Models on one store are still referenced at exit, with or without it
  def test_exit_with_models_on_one_store()
    run_script(<<'EOS')
$keep = []
20.times do |i|
  store = MemoryStore.new
  models = [Model.new(store),Model.new(store)]
  models[0].add(S,P,'value')
  $keep << models << models[1].as_stream
  $keep << store if i.odd?
end
puts 'done'
EOS
  end

  # A storage is freed once, after the librdf model on it
  def test_storage_handle_order()
    freed = []
    originals = [:librdf_new_model,:librdf_free_model,:librdf_free_storage].map do |name|
      [name,Redland.method(name)]
    end
    Redland.define_singleton_method(:librdf_new_model){|world,storage,options| 'model'}
    Redland.define_singleton_method(:librdf_free_model){|model| freed << model}
    Redland.define_singleton_method(:librdf_free_storage){|storage| freed << storage}
    Redland.define_singleton_method(:test_free){|object| freed << object}
    storage = StorageHandle.new('storage')
    assert_equal('model',storage.model)
    assert_same(storage.model,storage.model)
    storage.retain
    stream = LibrdfHandle.new('stream',:test_free,storage)
    storage.release
    storage.release
    assert_equal([],freed)
    stream.release
    assert_equal(['stream','model','storage'],freed)

    freed.clear
    StorageHandle.new('unused').release
    assert_equal(['unused'],freed)
  ensure
    originals.each{|name,method| Redland.define_singleton_method(name,method)}
    Redland.singleton_class.send(:remove_method,:test_free)
  end

  # An object is freed once, after everything that was made from it
  def test_handle_order()
    freed = []
    Redland.define_singleton_method(:test_free){|object| freed << object}
    parser = LibrdfHandle.new('parser',:test_free)
    stream1 = LibrdfHandle.new('stream1',:test_free,parser)
    stream2 = LibrdfHandle.new('stream2',:test_free,parser)
    parser.release
    assert_equal([],freed)
    stream2.release
    assert_equal(['stream2'],freed)
    stream1.release
    assert_equal(['stream2','stream1','parser'],freed)
  ensure
    Redland.singleton_class.send(:remove_method,:test_free)
  end

end
