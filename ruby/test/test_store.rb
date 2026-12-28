require 'rdf/redland'
require 'test/unit'
require_relative 'test_helper'

class TestStore < Test::Unit::TestCase
  include Redland
  include TestHelper

  def test_hash_store()
    store = HashStore.new()
    assert_equal('memory',store.hash_type)
    model = Model.new(store)
    model = nil
    store = nil
  end

  # librdf decides which types there are
  def test_store_types()
    ['memory','hashes','trees'].each do |type|
      options = type == 'hashes' ? "hash-type='memory'" : ''
      store = TripleStore.new(type,'thestore',options)
      assert_equal(type,store.store_type)
      model = Model.new(store)
      st = Statement.new(Uri.new('http://example.org/s'),Uri.new('http://example.org/p'),'v')
      model.add_statement(st)
      assert_equal([st],model.triples)
    end
    error = assert_raise(RedlandError){ TripleStore.new('bogus','thestore') }
    assert(error.message.include?('[bogus]'))
  end

  # with_bdb_dir omits tests, so check that it can tell what librdf has
  def test_hash_type()
    assert(hash_type?('memory'))
    assert(!hash_type?('bogus'))
  end

  # The stores are closed when the process that uses them exits.  Berkeley DB
  # complains if that is after the directory was removed, so these use another
  # process.
  def test_hash_bdb()
    with_bdb_dir do |dir|
      run_script(<<EOS)
require 'rdf/redland'
include Redland
store = HashStore.new('bdb','mystore',#{dir.inspect})
raise 'wrong hash type' if store.hash_type != 'bdb'
model = Model.new(store)
model.add(Uri.new('http://xmlns.com'),Uri.new('http://predicate'),'baz')
st = Statement.new(Uri.new('http://xmlns.com'),Uri.new('http://predicate'),'baz')
raise 'no statement' if not model.include_statement?(st)
puts 'done'
EOS
      assert(!Dir.glob(File.join(dir,'mystore*.db')).empty?)
    end
  end

  # Open a store that exists already
  def test_open_bdb()
    with_bdb_dir do |dir|
      setup = "require 'rdf/redland'; include Redland; uri = Uri.new('http://example.org/'); "
      run_script(setup+"Model.new(HashStore.new('bdb','mystore',#{dir.inspect})).add(uri,uri,'v'); puts 'done'")
      # HashOpen only looks in the current directory
      ["HashStore.read_store('mystore',#{dir.inspect},false)",
       "(Dir.chdir(#{dir.inspect}); HashOpen.new('mystore'))"].each do |store|
        run_script(setup+<<EOS)
triples = Model.new(#{store}).triples
raise triples.to_s if triples != [Statement.new(uri,uri,'v')]
puts 'done'
EOS
      end
    end
  end

  # All the classes check that librdf made the storage
  def test_failure()
    original = Redland.method(:librdf_new_storage)
    Redland.define_singleton_method(:librdf_new_storage){|*args| nil}
    [proc{ TripleStore.new }, proc{ MemoryStore.new }, proc{ HashStore.new },
     proc{ HashOpen.new('thestore') }, proc{ FileStore.new('thestore','') }].each do |call|
      assert_raise(RedlandError){ call.call }
    end
  ensure
    Redland.define_singleton_method(:librdf_new_storage,original)
  end

  def test_hash_raises()
    assert_raises(RedlandError){
    store = HashStore.new('bdb')
    } # bdb needs a name
  end

  def test_read_store()
    store = HashStore.new('memory','thestore')
    model = Model.new(store)
    parser = Parser.new(name="ntriples",mime_type=nil)
    parser.parse_into_model(model,"file:./one.nt")
    st = Statement.new(
      Uri.new("http://example.org/dom"),
      Uri.new("http://example.org/project"),
      "2334"
    )
    assert(model.include_statement?(st))
    #model.triples(){|s,p,o| puts "#{s}:#{p}:#{o}"}
  end
end
