require 'test/unit'
require 'tmpdir'
require 'rdf/redland'

class TestParser < Test::Unit::TestCase
  include Redland

  def setup
    world = $world
    @foaf = Namespace.new("http://xmlns.com/foaf/0.1/")
    @faa = Namespace.new("http://http://www.faa.gov/ontology/people#")
    @data_rdf_string =<<EOF
<?xml version="1.0"?>
<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" 
  xmlns="http://www.faa.gov/ontology/people#"
  xmlns:site="http://www.faa.gov/ontology/site#"
  xmlns:foaf="http://xmlns.com/foaf/0.1/"
  xml:base="http://www.faa.gov/ontology/people">

<foaf:Person>
    <foaf:name>Pat Richardson</foaf:name>
    <foaf:title>NISC Program Manager</foaf:title>
    <foaf:firstName>Pat</foaf:firstName>
    <foaf:surname>Richardson</foaf:surname>
    <foaf:mbox rdf:resource="mailto:pat.ctr.richardson@faa.gov" />
    <foaf:phone>202-646-2352</foaf:phone>
    <worksFor rdf:resource="http://www.faa.gov/people#NISC" />
</foaf:Person>

<foaf:Person>
    <foaf:name>Jack Nager</foaf:name>
    <foaf:title>Director of NAS Implementation Program</foaf:title>
    <foaf:firstName>Jack</foaf:firstName>
    <foaf:surname>Nager</foaf:surname>
    <foaf:mbox rdf:resource="mailto:jack.nager@bogus.com" />
   
</foaf:Person>

<foaf:Person>
    <foaf:name>Dominic Sisneros</foaf:name>
    <foaf:title>Electronic Engineer</foaf:title>
    <foaf:firstName>Dominic</foaf:firstName>
    <foaf:surname>Sisneros</foaf:surname>
    <foaf:mbox rdf:resource="mailto:dominic@bogus.com" />
</foaf:Person>

</rdf:RDF>

EOF

    @data_triples_string=<<TRIPLES
_:r1081452401r1 <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://xmlns.com/foaf/0.1/Person> .
_:r1081452401r1 <http://xmlns.com/foaf/0.1/name> "Pat Richardson" .
_:r1081452401r1 <http://xmlns.com/foaf/0.1/title> "NISC Program Manager" .
_:r1081452401r1 <http://xmlns.com/foaf/0.1/firstName> "Pat" .
_:r1081452401r1 <http://xmlns.com/foaf/0.1/surname> "Richardson" .
_:r1081452401r1 <http://xmlns.com/foaf/0.1/mbox> <mailto:pat.ctr.richardson@bogus.com> .
_:r1081452401r1 <http://xmlns.com/foaf/0.1/phone> "202-646-2352" .
_:r1081452401r1 <http://www.faa.gov/ontology/people#worksFor> <http://www.faa.gov/people#NISC> .
_:r1081452401r2 <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://xmlns.com/foaf/0.1/Person> .
_:r1081452401r2 <http://xmlns.com/foaf/0.1/name> "Jack Nager" .
_:r1081452401r2 <http://xmlns.com/foaf/0.1/title> "Director of NAS Implementation Program" .
_:r1081452401r2 <http://xmlns.com/foaf/0.1/firstName> "Jack" .
_:r1081452401r2 <http://xmlns.com/foaf/0.1/surname> "Nager" .
_:r1081452401r2 <http://xmlns.com/foaf/0.1/mbox> <mailto:jack.nager@bogus.com> .
_:r1081452401r3 <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://xmlns.com/foaf/0.1/Person> .
_:r1081452401r3 <http://xmlns.com/foaf/0.1/name> "Dominic Sisneros" .
_:r1081452401r3 <http://xmlns.com/foaf/0.1/title> "Electronic Engineer" .
_:r1081452401r3 <http://xmlns.com/foaf/0.1/firstName> "Dominic" .
_:r1081452401r3 <http://xmlns.com/foaf/0.1/surname> "Sisneros" .
_:r1081452401r3 <http://xmlns.com/foaf/0.1/mbox> <mailto:dominic@bogus.com> .
TRIPLES
    
  end
  
  def test_parse
    model = Model.new()
    foaf = Namespace.new("http://xmlns.com/foaf/0.1/")
    faa = Namespace.new("http://http://www.faa.gov/ontology/people#")
    parser = Parser.new()
    parser.parse_into_model(model,"file:./ical.rdf")
    #model.triples(){|s,p,o| puts "#{s}:#{p}:#{o}"}
  end

  def test_stream
    parser = Parser.new()
    model = Model.new()
    parser.parse_as_stream("file:./ical.rdf"){|s| model.add_statement(s)}
  end

  def test_parser_with_contexts()
    store = HashStore.new('memory','thestore')
    model = Model.new(store)
    context = Node.new(Uri.new('http://www.faa.gov'))
    parser = Parser.new()
    parser.parse_into_model(model,"file:./ical.rdf",nil,context)
    contexts = model.contexts
    assert_equal(1,contexts.size)
    assert_equal(contexts[0],Node.new(Uri.new('http://www.faa.gov')))
  end

  def check_foaf_model(model)
    jack = model.subject(@foaf['mbox'],Node.new(:uri_string=>'mailto:jack.nager@bogus.com'))
    assert_equal('Jack',model.object(jack,@foaf['firstName']).to_s)
    assert_equal('Nager',model.object(jack,@foaf['surname']).to_s)
    assert_equal('Director of NAS Implementation Program', model.object(jack,@foaf['title']).to_s)
  end

  # The name is enough to find a parser
  def test_parser_names()
    [['turtle','<a> <b> "c" .'],
     ['ntriples','<http://example.org/a> <http://example.org/b> "c" .'],
     ['rdfxml',@data_rdf_string]].each do |name,string|
      model = Model.new()
      assert(Parser.new(name).parse_string_into_model(model,string,'http://example.org/'))
      assert(model.size > 0,name)
    end
    assert_raise(RedlandError){ Parser.new('bogus') }
    assert_raise(RedlandError){ Parser.new('turtle','application/rdf+xml') }
  end

  def test_default_parser()
    [Parser.new,Parser.new(nil),Parser.new('')].each do |parser|
      model = Model.new()
      assert(parser.parse_string_into_model(model,@data_rdf_string,'http://xml.com'))
      check_foaf_model(model)
    end
  end

  def test_parse_string_into_model
    model = Model.new()
    parser = Parser.new()
    parser.parse_string_into_model(model,@data_rdf_string,'http://xml.com')
    check_foaf_model(model)
  end

  def test_parse_string_into_model_from_triples
    model = Model.new()
    parser = Parser.ntriples()
    parser.parse_string_into_model(model,@data_triples_string,'http://xml.com')
    check_foaf_model(model)
  end

  def test_parse_string_into_model_with_context()
    model = Model.new(HashStore.new('memory','thestore'))
    context = Uri.new('http://www.faa.gov')
    parser = Parser.ntriples()
    assert(parser.parse_string_into_model(model,@data_triples_string,'http://xml.com',context))
    check_foaf_model(model)
    assert_equal([Node.new(context)],model.contexts)
    assert_equal(20,model.triples(context).size)
    # Without one, the context that the parser has is used
    parser.context = Node.new(Uri.new('http://example.org/other'))
    assert(parser.parse_string_into_model(model,@data_triples_string,Uri.new('http://xml.com')))
    assert_equal(2,model.contexts.size)
  end

  def test_context_of_parser()
    context = Uri.new('http://www.faa.gov')
    parser = Parser.new('ntriples',nil,nil,context)
    assert_same(context,parser.context)
    model = Model.new(HashStore.new('memory','thestore'))
    parser.parse_into_model(model,'file:./one.nt')
    assert_equal([Node.new(context)],model.contexts)
    assert_nil(Parser.new.context)
  end

  def test_context_parser()
    st = Statement.new(Uri.new('http://example.org/dom'),
                       Uri.new('http://example.org/project'),'2334')
    # The library must percent-encode the name of the file
    Dir.mktmpdir do |dir|
      path = File.join(dir,'one file.nt')
      File.write(path,File.read('one.nt'))
      File.open(path) do |file|
        [path,file].each do |arg|
          model = Model.new(HashStore.new('memory','thestore'))
          assert_equal(0,ContextParser.new(arg,'ntriples').parse_into_model(model))
          assert_equal([st],model.triples)
          contexts = model.contexts.map{|context| context.to_s}
          assert_equal(1,contexts.size)
          assert_match(%r{\Afile:/.*/one%20file\.nt\z},contexts[0])
        end
      end
    end
  end

  # The default syntax is RDF/XML like that of Parser
  def test_context_parser_syntax()
    model = Model.new(HashStore.new('memory','thestore'))
    ContextParser.new('triples.rdf').parse_into_model(model)
    assert(model.size > 0)
    assert_raise(RedlandError){ ContextParser.new('missing.rdf') }
    assert_raise(RedlandError){ ContextParser.new('.') }
    assert_raise(RedlandError){ ContextParser.new('one.nt','bogus') }
  end

  def test_string_needs_base_uri()
    parser = Parser.ntriples()
    assert_raise(RedlandError){ parser.parse_string_into_model(Model.new,'') }
    assert_raise(RedlandError){ parser.parse_string_as_stream('',nil) }
  end

  # librdf returns no stream for a file that is missing.  Using it made librdf
  # print an assertion failure, so check that nothing is called with it.
  def test_missing_file_with_context()
    model = Model.new(HashStore.new('memory','thestore'))
    name = :librdf_model_context_add_statements
    original = Redland.method(name)
    called = false
    Redland.define_singleton_method(name){|*args| called = true; original.call(*args)}
    begin
      parser = Parser.ntriples()
      status = parser.parse_into_model(model,'file:./missing.nt',nil,Uri.new('http://www.faa.gov'))
      assert_not_equal(0,status)
      assert_not_equal(0,parser.parse_into_model(model,'file:./missing.nt'))
    ensure
      Redland.define_singleton_method(name,original)
    end
    assert(!called)
    assert_equal(0,model.size)
  end

  def test_parse_string_as_stream
    model = Model.new()
    parser = Parser.new()
    parser.parse_string_as_stream(@data_rdf_string,'http://xml.com'){|s| model.add_statement(s)}
    check_foaf_model(model)
  end

  def smush_tester(model,dom)
    assert_equal('Electronic Engineer',model.object(dom,@foaf['title']).to_s)
    assert_equal('Sisneros',model.object(dom,@foaf['surname']).to_s)
  end  

  def no_test_string_smush
    model = Model.new()
    dom = BNode.new('dom')
    model.add(dom,@foaf['mbox'],Node.new(:uri_string=>'mailto:dominic@bogus.com'))
    model.add(dom,@foaf['name'],'Dominic Sisneros')
    #puts "Dom title before = #{model.object(dom,@foaf['title'])}"
    assert_nil(model.object(dom,@foaf['title']))
    parser = Parser.ntriples()
    parser.add_ident(@foaf['mbox'])
    parser.smush_string(@data_triples_string,model)
    smush_tester(model,dom)
  end

  def test_file_smush()
    #temp_model = Model.new()
    #parser = Parser.new()
    #parser.parse_string_into_model(temp_model,@data_rdf_string,"http://www.faa.gov")
    #serializer = Serializer.new()
    #serializer.to_file('triples.rdf',temp_model)
    model = Model.new()
    dom = BNode.new('dom')
    model.add(dom,@foaf['mbox'],Node.new(:uri_string=>'mailto:dominic@bogus.com'))
    model.add(dom,@foaf['name'],'Dominic Sisneros')
    parser = Parser.new()
    parser.add_ident(@foaf['mbox'])
    parser.smush_file(model,'file:./triples.rdf')
    smush_tester(model,dom)
    #model.statements{|s| puts s}
  end
end
