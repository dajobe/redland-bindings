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

  # need_bdb omits tests, so check that it can tell what librdf has
  def test_hash_type()
    assert(hash_type?('memory'))
    assert(!hash_type?('bogus'))
  end

  def test_hash_bdb()
    need_bdb
    store = HashStore.new('bdb','mystore')
    assert_equal('bdb',store.hash_type)
    model = Model.new(store)
    model.add(
      Uri.new("http://xmlns.com"),
      Uri.new("http://predicate"),
      "baz"
    )
    st = Statement.new(
      Uri.new("http://xmlns.com"),
      Uri.new("http://predicate"),
      "baz"
    )
    assert(model.include_statement?(st))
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
