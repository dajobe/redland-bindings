require 'test/unit'
require 'rdf/redland'
require 'rdf/redland/uri'


class TestUri < Test::Unit::TestCase
  include Redland

  def test_initialize()
    uri = Uri.new("http://www.rdf.com")
    assert_equal('http://www.rdf.com',uri.to_s)
  end

  def test_uri_from_uri()
    uri = Uri.new("http://www.rdf.com")
    uri2 = Uri.new(uri)
    assert_equal('http://www.rdf.com',uri2.to_s)
  end

  # A URI object of the Ruby library
  def test_uri_from_ruby_uri()
    ['http://www.rdf.com/a?b#c','urn:isbn:0451450523','mailto:a@example.org'].each do |string|
      uri = Uri.new(URI.parse(string))
      assert_equal(string,uri.to_s)
      assert_equal(Uri.new(string),uri)
    end
    assert_raise(RedlandError){ Uri.new(5) }
    assert_raise(RedlandError){ Uri.new(nil) }
  end

  # A Uri is equal only to another Uri
  def test_equality_with_others()
    uri = Uri.new('http://www.rdf.com')
    [nil,'http://www.rdf.com',5,URI.parse('http://www.rdf.com'),Node.new(uri)].each do |other|
      assert_equal(false,uri == other)
    end
    assert_equal(true,uri == Uri.new(uri))
  end

  def test_equality()
    uri = Uri.new("http://www.rdf.com")
    uri2 = Uri.new("http://www.rdf.com")
    assert_equal(uri,uri2)
    uri = nil
    assert_not_equal(uri,uri2)
    uri2 = nil
    assert_equal(uri,uri2)
    uri = 'http://www.rdf.com'
    uri2 = Uri.new('http://www.rdf.com')
    assert_not_equal(uri,uri2)
  end
end
