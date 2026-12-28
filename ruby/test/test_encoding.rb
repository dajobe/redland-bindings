# -*- coding: utf-8 -*-
require 'test/unit'
require 'rdf/redland'

# librdf strings are UTF-8, so the strings that come back from it must be
# tagged as UTF-8 to compare equal to and combine with other Ruby strings
class TestEncoding < Test::Unit::TestCase
  include Redland

  CAFE = 'café'
  CAFE_URI = 'http://example.org/café'

  def setup
    @uri = Uri.new(CAFE_URI)
    @literal = Literal.new(CAFE,'fr')
    @model = Model.new()
    @model.add(@uri,@uri,@literal)
  end

  def assert_utf8(string)
    assert_equal(Encoding::UTF_8,string.encoding)
    assert(string.valid_encoding?)
  end

  def test_values()
    assert_equal(CAFE_URI,@uri.to_s)
    assert_equal(CAFE_URI,Node.new(@uri).to_s)
    assert_equal(CAFE,@literal.to_s)
    assert_equal(CAFE,Node.new(CAFE).literal.value)
    assert_equal(CAFE,BNode.new(CAFE).blank_identifier)
    assert_equal(CAFE,@model.object(@uri,@uri).value)
  end

  def test_use_with_other_strings()
    assert_equal('found',{CAFE=>'found'}[@literal.to_s])
    assert_equal('ücafé','ü'+@literal.to_s)
    assert_equal('ü café',"ü #{@literal}")
    assert_equal(CAFE_URI+'ü',Namespace.new(CAFE_URI)['ü'].to_s)
  end

  def test_encodings()
    assert_utf8(@uri.to_s)
    assert_utf8(@literal.to_s)
    assert_utf8(@model.object(@uri,@uri).language)
    assert_utf8(BNode.new(CAFE).blank_identifier)
    assert_utf8(Redland.librdf_node_to_string(@literal.node))
    assert_utf8(Statement.new(@uri,@uri,@literal).to_s)
  end

  def test_serialized()
    [@model.to_string('rdfxml'),Serializer.new.model_to_string(nil,@model)].each do |string|
      assert_utf8(string)
      assert(string.include?(CAFE))
    end
  end

  # These come from librdf functions that return const char*
  def test_query_results()
    results = Query.new("SELECT ?#{CAFE} WHERE { ?s ?p ?#{CAFE} }",'sparql').execute(@model)
    assert_equal([CAFE],results.binding_names)
    assert_equal(CAFE,results.binding_value_by_name(CAFE).to_s)
    string = results.to_string
    assert_utf8(string)
    assert(string.include?(CAFE))
  end

  # The one function that does not return UTF-8
  def test_latin1()
    string = Redland.librdf_node_get_literal_value_as_latin1(@literal.node)
    assert_equal(Encoding::ISO_8859_1,string.encoding)
    assert_equal(CAFE,string.encode('UTF-8'))
  end

  def test_nil()
    assert_nil(Redland.librdf_node_get_literal_value_language(Node.new(CAFE).node))
  end

end
