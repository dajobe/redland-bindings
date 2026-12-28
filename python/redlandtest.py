#!/usr/bin/python3
# 
# redlandtest.py - Redland Python RDF model unit tests
#
# Authors:
#   Matt Biddulph <mb@picdiary.com>
#   Edd Dumbill <edd@usefulinc.com>

import copy
import io
import os
import pickle
import shutil
import subprocess
import sys
import tempfile
import unittest
import warnings
import RDF
import Redland
from RDF import *
from RDF import RDFXMLParser, RedlandError, RedlandWarning

def have_hash_type(name):
    """Test if librdf has a type of hash, without opening any files"""
    hash = Redland.librdf_new_hash(RDF._world._world, name)
    if hash is None:
        return False
    Redland.librdf_free_hash(hash)
    return True

# librdf always has memory hashes, so without them this test does not work
# and nothing should be skipped
needs_bdb = unittest.skipIf(have_hash_type("memory") and
                            not have_hash_type("bdb"),
                            "librdf has no Berkeley DB storage")

class RedlandHashTypeCase (unittest.TestCase):
    def testHashTypes (self):
        self.assertTrue(have_hash_type("memory"))
        self.assertFalse(have_hash_type("no-such-type"))

@needs_bdb
class RedlandModelCase (unittest.TestCase):
    def setUp (self):
        # A directory of its own, so that runs at the same time or by
        # different users do not share files
        self.directory = tempfile.mkdtemp()
        options = "hash-type='bdb',contexts='%s',dir='%s',new='yes'"

        self.storage_no_context = Storage (storage_name="hashes",
            name="redland_testcase_nc",
            options_string=options % ("no", self.directory))

        self.storage_context = Storage (storage_name="hashes",
            name="redland_testcase_c",
            options_string=options % ("yes", self.directory))

        self.context_node = Node(Uri("http://mycontext/"))
        self.alien_context_node = Node(Uri("http://mycontext/alien"))

    def tearDown (self):
        # Close the stores before their files are removed
        del self.storage_no_context
        del self.storage_context
        shutil.rmtree(self.directory)

    def make_statement (self, n):
        return Statement (
                Uri ("http://subject/%d" % n),
                Uri ("http://pred/%d" % n),
                Uri ("http://object/%d" % n))

    def testListnessNoContext (self):
        model = Model (self.storage_no_context)
        for i in range(0,4):
            s = self.make_statement (i)
            model.append (s)

        for i in range(0,4):
            s = self.make_statement (i)
            self.assertTrue(s in model,
                "statement %s should be in model" % (str(s)))
            
        s_two = self.make_statement (2)

        s_two_again = self.make_statement (2)

        self.assertTrue(s_two == s_two_again,
                "equality; statement %s should equal statement %s" % \
                        (str(s_two), str(s_two_again)))

        s_three = self.make_statement (3)

        self.assertTrue(s_two != s_three,
                "inequality; statement %s should not equal statement %s" % \
                        (str(s_two), str(s_three)))

        del model[s_two]

        self.assertTrue(s_two not in model,
                "del failed; statement %s should not be in model" % \
                        (str(s_two)))

    def testListnessContext (self):
        model = Model (self.storage_context)
        for i in range(0,4):
            s = self.make_statement (i)
            model.append (s, self.context_node)

        for i in range(0,4):
            s = self.make_statement (i)
            self.assertTrue((s, self.context_node) in model,
                "statement %s context %s should be in model" % (
                    str(s), str(self.context_node)))
            self.assertTrue((s, self.alien_context_node) not in model,
                "statement %s context %s should be in model" % (
                    str(s), str(self.alien_context_node)))
            
        s_two = self.make_statement (2)

        del model[s_two, self.context_node]

        self.assertTrue((s_two, self.context_node) not in model,
                "del failed; statement %s context %s should not be in model" % \
                        (str(s_two), str(self.context_node)))

class RedlandSimpleGetsCase(unittest.TestCase):
    def setUp(self):
        self.storage = MemoryStorage()
        self.model = Model(self.storage)
        self.node1 = Node(Uri("http://node1/"))
        self.node2 = Node(Uri("http://node2/"))
        self.node3 = Node(Uri("http://node3/"))
        self.model.append (Statement(self.node1, self.node2, self.node3))

    def testSimpleGets(self):
        self.assertTrue(
                self.model.get_source(self.node2, self.node3) == self.node1,
                "Source should be node1")
        self.assertTrue(
                self.model.get_target(self.node1, self.node2) == self.node3,
                "Target should be node3")
        self.assertTrue(
                self.model.get_predicate(self.node1, self.node3) == self.node2,
                "Predicate should be node2")

class RedlandGetsCase(unittest.TestCase):
    def setUp(self):
        self.storage = MemoryStorage()
        self.model = Model(self.storage)
        self.node1 = Node(Uri("http://node1/"))
        self.node2 = Node(Uri("http://node2/"))
        self.node3 = Node(Uri("http://node3/"))
        self.node4 = Node(Uri("http://node4/"))
        self.node5 = Node(Uri("http://node5/"))
        self.node6 = Node(Uri("http://node6/"))
        self.nodeb = Node()
        self.model.append(Statement(self.node1, self.node2, self.node3))
        self.model.append(Statement(self.node1, self.node2, self.node4))
        self.model.append(Statement(self.node6, self.node2, self.node4))
        self.model.append(Statement(self.node5, self.node3, self.node6))
        self.model.append(Statement(self.node5, self.node1, self.node6))
        # and now, with context
        self.storageC = MemoryStorage(options_string="contexts='yes'")
        self.modelC = Model(self.storageC)
        self.context_node = Node(Uri("http://mycontext/"))

        self.modelC.append(Statement(self.node1, self.node2, self.node3),
                self.context_node)
        self.modelC.append(Statement(self.node1, self.node2, self.node4),
                self.context_node)
        self.modelC.append(Statement(self.node6, self.node2, self.node4),
                self.context_node)
        self.modelC.append(Statement(self.node5, self.node3, self.node6),
                self.context_node)
        self.modelC.append(Statement(self.node5, self.node1, self.node6),
                self.context_node)

    def testGets(self):
        sources = list(self.model.get_sources(self.node2, self.node4))
        self.assertTrue( (self.node1 in sources) and (self.node6 in sources),
                "sources should contain node1 and node6")
    
        targets = list(self.model.get_targets(self.node1, self.node2))
        self.assertTrue( (self.node3 in targets) and (self.node4 in targets),
                "targets should contain node3 and node4")

        predicates = list(self.model.get_predicates(self.node5, self.node6))
        self.assertTrue( (self.node3 in predicates) and (self.node1 in predicates),
                "predicates should contain node3 and node1")

    def testIteratorHaveElements(self):
        iterator = self.model.get_targets(self.node1, self.node2)
        count = 0
        while iterator.have_elements():
            count += 1
            next(iterator)
        self.assertEqual(count, 2)
        self.assertTrue(iterator.end())

    def testGetsC(self):
        sources = list(self.modelC.get_sources_context(self.node2, self.node4))
        self.assertTrue( ((self.node1, self.context_node) in sources) and
                ((self.node6, self.context_node) in sources),
                "sources should contain (node1,c) and (node6,c)")

        targets = list(self.modelC.get_targets_context(self.node1, self.node2))
        self.assertTrue( ((self.node3, self.context_node) in targets) and
                ((self.node4, self.context_node) in targets),
                "targets should contain (node3,c) and (node4,c)")

        predicates = list(self.modelC.get_predicates_context(self.node5,
            self.node6))
        self.assertTrue( ((self.node3, self.context_node) in predicates) and
                ((self.node1, self.context_node) in predicates),
                "predicates should contain (node3,c) and (node1,c)")

class RedlandStreamsCase(unittest.TestCase):
    def setUp(self):
        self.storage = MemoryStorage(options_string="contexts='yes'")
        self.model = Model(self.storage)
        self.parser = Parser()

    def testParseNTriplesIntoModel(self):
        a = "file:../data/dc.nt"
        p = NTriplesParser()
        p.parse_into_model(self.model,a)
        self.assertTrue(len(self.model) == 3,"dc.rdf should have 3 statements")

    def testParseTurtleIntoModel(self):
        a = "file:../data/dc.ttl"
        p = TurtleParser()
        p.parse_into_model(self.model,a)
        self.assertTrue(len(self.model) == 3,"dc.rdf should have 3 statements")

    def testParseIntoModel(self):
        a = "file:../data/dc.rdf"
        self.parser.parse_into_model(self.model,a)
        self.assertTrue(len(self.model) == 3,"dc.rdf should have 3 statements")

    def testIterateModel(self):
        a = "file:../data/dc.rdf"
        self.parser.parse_into_model(self.model,a)
        counter = 0
        for s in self.model:
            counter += 1
        self.assertTrue(counter == 3,"dc.rdf should have 3 statements")

    def testParseAsStream(self):
        a = "file:../data/dc.rdf"
        for s in self.parser.parse_as_stream(a):
            self.model.append(s)
        self.assertTrue(len(self.model) == 3,"dc.rdf should have 3 statements")

    def testFindStatements1(self):
        self.parser.parse_into_model(self.model,"file:../data/dc.rdf")
        statement = Statement(
                Uri("http://www.dajobe.org/"),
                None, None)

        count = 0
        found_stmts = self.model.find_statements(statement)
        for i in found_stmts:
            count += 1
        self.assertTrue(count == 3, "Should have found_stmts 3 statements")

    def testModelNotCountable(self):
        class NotCountable(Model):
            def size(self):
                return -1
        model = NotCountable(self.storage)
        self.parser.parse_into_model(model, "file:../data/dc.rdf")
        self.assertRaises(TypeError, len, model)
        self.assertEqual(len(list(model)), 3)
        self.assertEqual(len(sorted(model, key=str)), 3)

    def testContains(self):
        self.parser.parse_into_model(self.model,"file:../data/dc.rdf")
        statement = Statement(
                Uri("http://www.dajobe.org/"),
                Uri("http://purl.org/dc/elements/1.1/creator"), 
                "Dave Beckett")

        count = 0
        found_stmts = self.model.find_statements(statement)
        for i in found_stmts:
            count += 1
        self.assertTrue(count == 1, "Should have found_stmts 1 statement") # test we can find it at all, for comparison
        self.assertTrue(statement in self.model, "Should have found a statement via __contains__")

    def testContainsPartial(self):
        s, p = Uri("http://s/"), Uri("http://p/")
        for options in ("contexts='no'", "contexts='yes'"):
            for storage in (MemoryStorage(options_string=options),
                            HashStorage("h", options=options +
                                        ",hash-type='memory'")):
                model = Model(storage)
                model.append(Statement(s, p, "o"))
                for statement, expect in (
                        (Statement(s, p, "o"), True),
                        (Statement(s, p, "other"), False),
                        (Statement(s, None, None), True),
                        (Statement(None, p, None), True),
                        (Statement(None, None, "o"), True),
                        (Statement(None, p, "o"), True),
                        (Statement(s, None, "o"), True),
                        (Statement(s, p, None), True),
                        (Statement(None, None, None), True),
                        (Statement(p, None, None), False),
                        (Statement(None, s, None), False),
                        (Statement(None, None, "other"), False),
                        (Statement(None, p, "other"), False),
                        (Statement(s, None, "other"), False),
                        (Statement(s, s, None), False),
                        # not legal in RDF, so never in a model
                        (Statement("literal", p, "o"), False)):
                    self.assertEqual(statement in model, expect,
                                     str(statement))
                self.assertEqual(
                    model.contains_statement(Statement(s, None, None)), True)
                self.assertEqual(
                    model.contains_statement(Statement(p, None, None)), False)
        self.assertFalse(Statement(None, None, None) in Model())

    def testFindStatementsWithContext(self):
        a = "file:../data/dc.rdf"
        intended_context = Node(Uri("http://example.org/"))
        for s in self.parser.parse_as_stream(a):
            self.model.append (s, intended_context)

        subject = Node(Uri("http://www.dajobe.org/"))
        statement = Statement(subject, None, None)

        count = 0

        for s,c in self.model.find_statements_context(statement):
            self.assertFalse(c is None,
                    "Didn't get context back from find_statements")
            self.assertTrue(c == intended_context,
                    "Didn't get the right context back from find_statements")
            self.assertTrue(statement.subject == subject,
                    "find_statements_context didn't find statements with the right subject")
            count += 1

        self.assertTrue(count == 3, "Should have found 3 statements")

    def testParseStringAsStream(self):
        content = """<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#" xmlns:dc="http://purl.org/dc/elements/1.1/"><rdf:Description rdf:about="http://librdf.org/"><dc:title>Redland RDF</dc:title></rdf:Description></rdf:RDF>"""
        base_uri = Uri("http://example.org/base#")
        s=self.parser.parse_string_as_stream(content, base_uri)
        self.assertTrue(s is not None, "parse_string_as_stream should have succeeded")
        rc=self.model.add_statements(s)
        self.assertTrue(rc == 0, "add statements should have succeeded")

    def testNamespacesSeen(self):
        self.parser.parse_into_model(self.model,"file:../data/dc.rdf")
        seen = self.parser.namespaces_seen()
        self.assertEqual(dict((p, str(u)) for p, u in seen.items()),
                {"rdf": "http://www.w3.org/1999/02/22-rdf-syntax-ns#",
                 "dc": "http://purl.org/dc/elements/1.1/"})

    def testParseResults(self):
        # An error handler stops a failure from raising an exception
        errors = []
        def handler(*args):
            errors.append(args)
            return 1

        good = "file:../data/dc.ttl"
        missing = "file:../data/no-such-file.ttl"
        base = "http://example.org/"

        # Use a new parser each time as Raptor 2.0.16 may read uninitialised
        # memory when a Turtle parser is used again
        self.assertTrue(TurtleParser().parse_into_model(self.model, good,
                handler=handler))
        self.assertTrue(TurtleParser().parse_string_into_model(self.model,
                "<a> <b> <c> .", base, handler=handler))
        self.assertTrue(self.model.load(good, name="turtle", handler=handler))
        self.assertEqual(errors, [])

        self.assertFalse(TurtleParser().parse_into_model(self.model, missing,
                handler=handler))
        self.assertFalse(TurtleParser().parse_string_into_model(self.model,
                "<a> <b> .", base, handler=handler))
        self.assertFalse(self.model.load(missing, name="turtle",
                handler=handler))
        self.assertTrue(len(errors) >= 3)

@needs_bdb
class RedlandModelGeneral (unittest.TestCase):
    def setUp (self):
        self.directory = tempfile.mkdtemp()

    def tearDown (self):
        shutil.rmtree(self.directory)

    def open(self, name="test"):
        return Model(HashStorage(name, options="hash-type='bdb',dir='%s'" %
                                 self.directory))

    def testSync(self):
        self.open().sync()

    def testCopy(self):
        def contents(model):
            return sorted(str(statement) for statement in model)
        s, p = Uri("http://s/"), Uri("http://p/")
        model = self.open()
        for name in ("a", "b"):
            model.append(Statement(s, p, name))
        expect = contents(model)
        self.assertEqual(len(expect), 2)

        new = Model(model=model)
        self.assertEqual(contents(new), expect)
        new.append(Statement(s, p, "c"))
        self.assertEqual(contents(model), expect)
        self.assertEqual(len(contents(new)), 3)

        # The copy is stored with a name made by librdf
        del model, new
        self.assertEqual(contents(self.open()), expect)
        self.assertEqual(len(contents(self.open("test1"))), 3)

        # and is not changed by making another
        self.assertRaises(RedlandError, Model, model=self.open())
        self.assertEqual(len(contents(self.open("test1"))), 3)

class RasqalQueryTestCase (unittest.TestCase):
    def setUp(self):
        self.model = Model()
        self.parser = Parser()
        a = "file:../data/dc.rdf"
        self.parser.parse_into_model(self.model,a)

    def testSPARQLQueryAsStream(self):
        q = SPARQLQuery("PREFIX dc: <http://purl.org/dc/elements/1.1/> CONSTRUCT {?a dc:title ?c} WHERE {?a dc:title ?c}")
        s = q.execute(self.model).as_stream()
        self.assertTrue(s is not None, "execute as_stream should have succeeded")
        rc=self.model.add_statements(s)
        self.assertTrue(rc == 0, "add statements should have succeeded")

    def testSPARQLQueryAsk(self):
        q = SPARQLQuery("PREFIX dc: <http://purl.org/dc/elements/1.1/> ASK WHERE {<http://www.dajobe.org/> dc:creator \"Dave Beckett\"}")
        rc = q.execute(self.model).get_boolean()
        self.assertTrue(rc, "execute get_boolean should have returned True")

    def testSPARQLQueryAsString(self):
        q = SPARQLQuery("PREFIX dc: <http://purl.org/dc/elements/1.1/> SELECT * WHERE {?a dc:title ?c}")

        r = q.execute(self.model)
        expect = 372
        self.assertTrue(r is not None, "execute to_string should have succeeded")
        s = r.to_string()
        self.assertTrue(len(s) == expect, "to_string should have returned "+str(expect)+" not " + str(len(s)))


    def testSPARQLQueryTwice(self):
        q = SPARQLQuery("SELECT ?x ?y ?z WHERE {?x ?y ?z}")
        results1 = q.execute(self.model)
        count1 = 0
        for result in results1:
            count1 += 1
        self.assertTrue(count1 == 3, "Should have found three results in execution 1")

        results2 = q.execute(self.model)
        count2 = 0
        for result2 in results2:
            count2 += 1
        self.assertTrue(count2 == 3, "Should have found three results in execution 2")


    def testSPARQLQueryTwiceOverwriteVar(self):
        # The old results are destroyed after the query is executed again
        for execute in (lambda q: q.execute(self.model),
                        lambda q: self.model.execute(q)):
            q = SPARQLQuery("SELECT ?x ?y ?z WHERE {?x ?y ?z}")
            for i in range(4):
                results = execute(q)
                count = 0
                for result in results:
                    count += 1
                self.assertEqual(count, 3, "execution %d" % i)

            q = SPARQLQuery("CONSTRUCT {?x ?y ?z} WHERE {?x ?y ?z}")
            for i in range(4):
                results = execute(q)
                self.assertEqual(len(list(results.as_stream())), 3)
            for i in range(4):
                stream = execute(q).as_stream()
                self.assertEqual(len(list(stream)), 3)

    def testSPARQLQueryTwiceOverwriteVarWithStream(self):
        q = SPARQLQuery("CONSTRUCT {?x ?y ?z} WHERE {?x ?y ?z}")
        results = q.execute(self.model)
        results = self.model.run_as_statements(q)
        self.assertEqual(len(list(results)), 3)

    def testQueryResultsAsSequence(self):
        q = SPARQLQuery("SELECT ?x ?y ?z WHERE {?x ?y ?z}")
        self.assertEqual(len(list(q.execute(self.model))), 3)
        self.assertEqual(len(sorted(q.execute(self.model),
                                    key=lambda row: str(row["y"]))), 3)
        results = q.execute(self.model)
        # The number of results is not known until they have all been read
        self.assertRaises(TypeError, len, results)
        self.assertTrue(results)
        self.assertEqual(len(list(results)), 3)

    def testSPARQLQueryTriplesToString(self):
        q = SPARQLQuery("PREFIX dc: <http://purl.org/dc/elements/1.1/> CONSTRUCT {?a dc:title ?c} WHERE {?a dc:title ?c}")

        r = q.execute(self.model)
        expect = 289
        self.assertTrue(r is not None, "execute to_string should have succeeded")
        s = r.to_string()
        self.assertTrue(len(s) == expect, "to_string should have returned "+str(expect)+" not " + str(len(s)))

    # Formats that Rasqal writes and how their documents start
    json = "http://www.w3.org/ns/formats/SPARQL_Results_JSON"
    formats = ((None, "<?xml"),
               ("http://www.w3.org/2005/sparql-results#", "<?xml"),
               (json, "{"),
               ("http://www.w3.org/ns/formats/SPARQL_Results_CSV", "x,y,z"),
               ("http://www.w3.org/TeamSubmission/turtle/", "@prefix"))

    def results(self, query="SELECT ?x ?y ?z WHERE {?x ?y ?z}"):
        return SPARQLQuery(query).execute(self.model)

    def write(self, results, *args, **kwargs):
        """Return the result of to_file and what is in the file"""
        name = kwargs.pop("name", "results.txt")
        cwd = os.getcwd()
        directory = tempfile.mkdtemp()
        try:
            os.chdir(directory)
            rc = results.to_file(name, *args, **kwargs)
            with io.open(name, encoding="utf-8", newline="") as f:
                return rc, f.read()
        finally:
            os.chdir(cwd)
            shutil.rmtree(directory)

    def testResultsFormats(self):
        for uri, start in self.formats:
            for format_uri in (uri, uri and Uri(uri)):
                string = self.results().to_string(format_uri)
                self.assertEqual(string[:len(start)], start, uri)
                self.assertTrue("Dave Beckett" in string, uri)
                rc, content = self.write(self.results(), format_uri)
                self.assertEqual(rc, 0, uri)
                if start != "@prefix":
                    # Turtle has new blank node identifiers each time
                    self.assertEqual(content, string)
                self.assertEqual(content[:len(start)], start, uri)
                self.assertTrue("Dave Beckett" in content, uri)

        for bad in ("http://example.org/bad", Uri("http://example.org/bad")):
            self.assertTrue(self.results().to_string(bad) is None)
            self.assertEqual(self.write(self.results(), bad), (1, ""))

    def testResultsBaseUri(self):
        for base in ("http://example.org/", Uri("http://example.org/")):
            string = self.results().to_string(self.json, base)
            self.assertEqual(string[0], "{")
            self.assertEqual(self.write(self.results(), self.json, base),
                             (0, string))

    def testResultsFileName(self):
        # A file can have the name of a format
        for name in ("xml", "json", "turtle", "results.txt"):
            for uri, start in self.formats:
                rc, content = self.write(self.results(), uri, name=name)
                self.assertEqual((rc, content[:len(start)]), (0, start),
                                 (name, uri))
        with self.assertRaises(RedlandError) as raised:
            self.results().to_file("no-such-directory/file")
        self.assertTrue("no-such-directory/file" in raised.exception.value)


    def testGraphFormats(self):
        query = "CONSTRUCT {?x ?y ?z} WHERE {?x ?y ?z}"
        for uri, name in (
                (None, "rdfxml"),
                ("http://www.w3.org/TR/rdf-syntax-grammar", "rdfxml"),
                ("http://www.w3.org/ns/formats/N-Triples", "ntriples"),
                ("http://www.w3.org/ns/formats/Turtle", "turtle")):
            expect = Serializer(name=name).serialize_model_to_string(
                    self.model)
            for format_uri in (uri, uri and Uri(uri)):
                self.assertEqual(self.results(query).to_string(format_uri),
                                 expect)
                self.assertEqual(self.write(self.results(query), format_uri),
                                 (0, expect))
        for uri in (self.json, Uri(self.json)):
            self.assertRaises(RedlandError, self.results(query).to_string,
                              uri)
            self.assertRaises(RedlandError, self.write, self.results(query),
                              uri)

    def testBooleanFormats(self):
        query = "ASK {?x ?y ?z}"
        self.assertEqual(self.results(query).to_string(), "True")
        for uri, expect in (
                (self.formats[1][0], "<boolean>true</boolean>"),
                (self.json, '"boolean" : true')):
            for format_uri in (uri, Uri(uri)):
                string = self.results(query).to_string(format_uri)
                self.assertTrue(expect in string, string)
                self.assertEqual(self.write(self.results(query), format_uri),
                                 (0, string))
        # The default format of a file is not the one of a string
        rc, content = self.write(self.results(query))
        self.assertTrue(rc == 0 and "<boolean>true</boolean>" in content)



class RedlandCallbackCase(unittest.TestCase):
    """Python code called by librdf: message handlers, warnings, filters"""
    base = "http://example.org/"
    missing = "file:../data/no-such-file.ttl"
    # This gives a warning and is parsed
    warning = """<rdf:RDF
 xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
 xmlns:e="http://example.org/">
 <rdf:Description rdf:nothing="x"><e:p>o</e:p></rdf:Description>
</rdf:RDF>"""

    def tearDown(self):
        # Do not let a handler that was left set change other tests
        import Redland_python
        Redland_python.reset_callback()

    def parses(self):
        """Return functions that fail to parse with an error handler"""
        return (lambda handler: TurtleParser().parse_string_into_model(
                    Model(), "<a> <b> .", self.base, handler=handler),
                lambda handler: TurtleParser().parse_into_model(
                    Model(), self.missing, handler=handler),
                lambda handler: Model().load(
                    self.missing, name="turtle", handler=handler))

    def testHandlerException(self):
        for parse in self.parses():
            for error in (ValueError, KeyboardInterrupt, RedlandError):
                calls = []
                def handler(*args):
                    calls.append(args)
                    raise error("from handler")
                self.assertRaises(error, parse, handler)
                self.assertEqual(len(calls), 1)

    def testHandlerResult(self):
        for parse in self.parses():
            for result in (None, 0, 1, 2 ** 70, "result"):
                self.assertFalse(parse(lambda *args: result))

    def testHandlerRemovedAfterException(self):
        for parse in self.parses():
            calls = []
            def handler(*args):
                calls.append(args)
                raise ValueError("from handler")
            self.assertRaises(ValueError, parse, handler)
            del calls[:]
            # Without a handler an error is raised as an exception
            self.assertRaises(RedlandError, parse, None)
            self.assertEqual(calls, [])

    def testHandlerInHandler(self):
        # The first handler is replaced while librdf is calling it
        class Handler(object):
            def __init__(self, parse):
                self.parse = parse
                self.called = 0
            def __call__(self, *args):
                self.called += 1
                if self.parse is not None:
                    inner = Handler(None)
                    assert self.parse(inner) is False and inner.called
        for parse in self.parses():
            outer = Handler(parse)
            self.assertFalse(parse(outer))
            self.assertTrue(outer.called)

    def testWarningAsError(self):
        model = Model()
        with warnings.catch_warnings():
            warnings.simplefilter("error")
            self.assertRaises(RedlandWarning,
                    RDFXMLParser().parse_string_into_model, model,
                    self.warning, self.base)
        size = model.size()
        self.assertTrue(size > 0)
        for execute in (lambda q: q.execute(model),
                        lambda q: model.execute(q)):
            # Preparing the query gives a warning, the first time only
            query = SPARQLQuery("SELECT ?s WHERE {?s ?unused ?o}")
            with warnings.catch_warnings():
                warnings.simplefilter("error")
                self.assertRaises(RedlandWarning, execute, query)
            for i in range(3):
                self.assertEqual(len(list(execute(query))), size)

        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            self.assertTrue(RDFXMLParser().parse_string_into_model(model,
                    self.warning, self.base))
        self.assertEqual([w.category for w in caught], [RedlandWarning])

    def testWarningHookUsesRedland(self):
        calls = []
        def show(message, *args, **kwargs):
            calls.append(str(Uri(self.base)))
        with warnings.catch_warnings():
            warnings.simplefilter("always")
            warnings.showwarning = show
            self.assertTrue(RDFXMLParser().parse_string_into_model(Model(),
                    self.warning, self.base))
        self.assertEqual(calls, [self.base])

    def testMessageNotUTF8(self):
        # Raptor quotes the first byte only of the two that are the e acute
        text = "<a> <b> \u00e9 ."
        def parse_file(function):
            # not NamedTemporaryFile, to have it closed when it is parsed
            directory = tempfile.mkdtemp()
            try:
                path = os.path.join(directory, "test.ttl")
                with open(path, "wb") as f:
                    f.write(text.encode("utf-8"))
                return function("file:" + path)
            finally:
                shutil.rmtree(directory)

        for parse in (
                lambda **args: TurtleParser().parse_string_into_model(
                    Model(), text, self.base, **args),
                lambda **args: parse_file(
                    lambda uri: TurtleParser().parse_into_model(
                        Model(), uri, **args)),
                lambda **args: parse_file(
                    lambda uri: Model().load(uri, name="turtle", **args))):
            with self.assertRaises(RedlandError) as raised:
                parse()
            self.assertTrue("\ufffd" in raised.exception.value,
                            ascii(raised.exception.value))

            messages = []
            def handler(*args):
                messages.append(args[3])
            self.assertFalse(parse(handler=handler))
            self.assertTrue("\ufffd" in "".join(messages), ascii(messages))

        with self.assertRaises(RedlandError):
            list(TurtleParser().parse_string_as_stream(text, self.base))

    def testErrorNotPrinted(self):
        # The error message has a character that ASCII output cannot have
        output = io.BytesIO()
        stdout = sys.stdout
        sys.stdout = io.TextIOWrapper(output, encoding="ascii")
        try:
            self.assertRaises(RedlandError, TurtleParser().parse_into_model,
                              Model(), "file:../data/no-such-\u00e9.ttl")
            sys.stdout.flush()
            self.assertEqual(output.getvalue(), b"")
        finally:
            sys.stdout = stdout

    def testMessageIsNotFormat(self):
        messages = []
        def handler(*args):
            messages.append(args[3])
        uri = "file:../data/%25s%25n.ttl"
        TurtleParser().parse_into_model(Model(), uri, handler=handler)
        self.assertTrue("%s%n" in messages[0], messages)
        with self.assertRaises(RedlandError) as raised:
            TurtleParser().parse_into_model(Model(), uri)
        self.assertEqual(raised.exception.value, messages[0])

    def testUriNotUTF8(self):
        # A URI from a file can have any bytes and be used to parse again
        directory = tempfile.mkdtemp()
        try:
            path = os.path.join(directory, "test.ttl")
            with open(path, "wb") as f:
                f.write(b"<file:/no-such-\xe9> <http://p/> <http://o/> .\n")
            model = Model()
            TurtleParser().parse_into_model(model, "file:" + path)
        finally:
            shutil.rmtree(directory)
        uri = list(model.as_stream())[0].subject.uri
        self.assertEqual(str(uri), "file:/no-such-\udce9")

        filtered, messages = [], []
        def accept(uri):
            filtered.append(uri)
            return False
        def handler(*args):
            messages.append(args[8])
        parser = RDFXMLParser()
        parser.set_uri_filter(accept)
        self.assertFalse(parser.parse_into_model(model, uri,
                                                 handler=handler))
        self.assertEqual(filtered, [str(uri)])
        self.assertFalse(TurtleParser().parse_string_into_model(model,
                "<a> <b> .", uri, handler=handler))
        self.assertEqual(messages[-1], str(uri))

    def testUriFilterException(self):
        for error in (ValueError, KeyboardInterrupt, RedlandError):
            calls = []
            def reject(uri):
                calls.append(uri)
                raise error("from filter")
            parser = RDFXMLParser()
            parser.set_uri_filter(reject)
            for i in range(2):
                model = Model()
                self.assertRaises(error, parser.parse_into_model, model,
                                  "file:../data/dc.rdf")
                self.assertEqual(model.size(), 0)
            self.assertEqual(calls, ["file:../data/dc.rdf"] * 2)

    def testUriFilterResult(self):
        for result, size in ((False, 3), (0, 3), (None, 3), (True, 0),
                             (1, 0), (-1, 0), (2 ** 32, 0), (2 ** 70, 0),
                             ("", 3), ("yes", 0), ([], 3), ([0], 0),
                             (0.0, 3), (0.5, 0), (object(), 0)):
            parser = RDFXMLParser()
            parser.set_uri_filter(lambda uri: result)
            model = Model()
            parser.parse_into_model(model, "file:../data/dc.rdf")
            self.assertEqual(model.size(), size, repr(result))

    def testUriFilterReplaced(self):
        # The first filter is replaced and freed while librdf is calling it
        parser = RDFXMLParser()
        calls = []
        def second(uri):
            calls.append("second")
            return True
        class First(object):
            def __call__(self, uri):
                calls.append("first")
                parser.set_uri_filter(second)
                self.used = True
                return False
        parser.set_uri_filter(First())
        for size in (3, 0):
            model = Model()
            parser.parse_into_model(model, "file:../data/dc.rdf")
            self.assertEqual(model.size(), size)
        self.assertEqual(calls, ["first", "second"])

    def testUriFilterNotCallable(self):
        parser = RDFXMLParser()
        self.assertRaises(TypeError, parser.set_uri_filter, "filter")
        self.assertRaises(TypeError, parser.set_uri_filter, None)
        parser.set_uri_filter(lambda uri: True)
        self.assertRaises(TypeError, parser.set_uri_filter, None)
        model = Model()
        parser.parse_into_model(model, "file:../data/dc.rdf")
        self.assertEqual(model.size(), 0)

    def testUriFilterFunctions(self):
        # The functions of the C code, as used by a Parser
        import Redland_python
        parser = RDFXMLParser()
        calls = []
        def reset(uri):
            calls.append(uri)
            Redland_python.reset_parser_uri_filter(parser._parser)
            return True
        def replace(uri):
            Redland_python.set_parser_uri_filter(parser._parser, reset)
            return True
        Redland_python.reset_parser_uri_filter(parser._parser)
        Redland_python.set_parser_uri_filter(parser._parser, replace)
        for size in (0, 0, 3, 3):
            model = Model()
            parser.parse_into_model(model, "file:../data/dc.rdf")
            self.assertEqual(model.size(), size)
        self.assertEqual(len(calls), 1)
        for bad in (None, "parser", Uri(self.base)._reduri):
            self.assertRaises(TypeError,
                              Redland_python.reset_parser_uri_filter, bad)
            self.assertRaises(TypeError,
                              Redland_python.set_parser_uri_filter, bad, reset)

    def testUriFilterResultException(self):
        class Result(object):
            def __bool__(self):
                raise ValueError("from result")
        parser = RDFXMLParser()
        parser.set_uri_filter(lambda uri: Result())
        model = Model()
        self.assertRaises(ValueError, parser.parse_into_model, model,
                          "file:../data/dc.rdf")
        self.assertEqual(model.size(), 0)


class RedlandFeaturesCase(unittest.TestCase):
    prefix = "http://feature.librdf.org/raptor-"

    def testSerializerFeatures(self):
        for name in (self.prefix + "xmlDeclaration",
                     Uri(self.prefix + "xmlDeclaration")):
            for value, declared in (("0", False), (Node("0"), False),
                                    ("1", True), (Node("1"), True)):
                serializer = RDFXMLSerializer()
                feature = serializer.get_feature(name)
                self.assertTrue(isinstance(feature, Node))
                self.assertEqual(feature, Node("1"))
                serializer.set_feature(name, value)
                self.assertEqual(serializer.get_feature(name), Node(value))
                string = serializer.serialize_model_to_string(Model())
                self.assertEqual(string.startswith("<?xml "), declared)

    def testSerializerFeatureErrors(self):
        serializer = Serializer()
        self.assertTrue(serializer.get_feature("http://bad/") is None)
        self.assertRaises(TypeError, serializer.get_feature, None)
        self.assertRaises(TypeError, serializer.set_feature, None, "1")
        self.assertRaises(TypeError, serializer.set_feature,
                          self.prefix + "xmlDeclaration", object())


class RedlandHashCase(unittest.TestCase):
    s = Uri("http://example.org/s")
    p = Uri("http://example.org/p")

    def testEqualStatements(self):
        for make in (lambda: Statement(self.s, self.p, "o"),
                     lambda: Statement(self.s, self.p, self.s),
                     lambda: Statement(Node(blank="b"), self.p, "o"),
                     lambda: Statement(self.s, self.p,
                                       Node(literal="1", datatype=self.p)),
                     lambda: Statement(self.s, self.p, "caf\u00e9")):
            one, two = make(), make()
            self.assertTrue(one is not two and one == two)
            self.assertEqual(hash(one), hash(two))
            self.assertEqual(hash(one), hash(copy.copy(one)))
            self.assertEqual({one: 1}[two], 1)
            self.assertEqual(len(set((one, two))), 1)

        # Some versions of Raptor ignore the case of a language when they
        # compare nodes, so the hash must not use it
        one, two = [Statement(self.s, self.p, Node(literal="o", language=l))
                    for l in ("en", "EN")]
        self.assertEqual(hash(one), hash(two))

    def testDifferentStatements(self):
        statements = [Statement(self.s, self.p, "o"),
                      Statement(self.p, self.s, "o"),
                      Statement(self.s, self.p, "other"),
                      Statement(self.s, self.p,
                                Node(literal="o", language="en")),
                      Statement(self.s, self.p,
                                Node(literal="o", datatype=self.p))]
        self.assertEqual(len(set(statements)), len(statements))
        self.assertTrue(len(set(map(hash, statements))) > 1)

    def testIncompleteStatement(self):
        for nodes in ((None, None, None), (self.s, None, None),
                      (None, self.p, "o")):
            statement = Statement(*nodes)
            self.assertEqual(hash(statement), hash(Statement(*nodes)))
            self.assertTrue(statement in set((statement,)))

    def testModelStatements(self):
        model = Model()
        for name in ("a", "b", "c"):
            model.append(Statement(self.s, self.p, name))
        self.assertEqual(set(model), set(model.as_stream()))
        self.assertEqual(len(set(model)), 3)
        self.assertTrue(Statement(self.s, self.p, "a") in set(model))


class RedlandBytesCase(unittest.TestCase):
    """Text and URIs given as bytes rather than str"""
    base = "http://example.org/"
    text = "caf\u00e9"

    def testUri(self):
        name = self.base + self.text
        for uri in (Uri(name.encode("utf-8")),
                    Uri(string=name.encode("utf-8"))):
            self.assertEqual(uri, Uri(name))
            self.assertEqual(str(uri), name)
        self.assertRaises(UnicodeDecodeError, Uri, name.encode("latin-1"))

    def testNode(self):
        text, base = self.text.encode("utf-8"), self.base.encode("utf-8")
        integer = Uri("http://www.w3.org/2001/XMLSchema#integer")
        for node, expect in (
                (Node(text), Node(self.text)),
                (Node(b""), Node("")),
                (Node(literal=text), Node(self.text)),
                (Node(literal=text, language=b"fr"),
                 Node(literal=self.text, language="fr")),
                (Node(literal=b"1", datatype=integer),
                 Node(literal="1", datatype=integer)),
                (Node(uri_string=base), Node(Uri(self.base))),
                (Node(blank=b"b1"), Node(blank="b1"))):
            self.assertEqual(node, expect)
            self.assertEqual(str(node), str(expect))
        self.assertRaises(UnicodeDecodeError, Node,
                          self.text.encode("latin-1"))

    def testModel(self):
        s, p = Uri(self.base + "s"), Uri(self.base + "p")
        text = self.text.encode("utf-8")
        model = Model()
        model.append(Statement(s, p, text))
        self.assertTrue(Statement(s, p, self.text) in model)
        self.assertEqual(str(model.get_source(p, text)), str(s))
        self.assertEqual(str(model.get_predicate(s, text)), str(p))
        self.assertEqual(len(list(model.get_sources(p, text))), 1)
        self.assertEqual(len(list(model.get_predicates(s, text))), 1)
        base = self.base.encode("utf-8")
        self.assertEqual(model.to_string(base_uri=base),
                         model.to_string(base_uri=self.base))
        self.assertTrue(Model().load(b"file:../data/dc.ttl", name="turtle"))

    def testQuery(self):
        model = Model()
        model.append(Statement(Uri(self.base), Uri(self.base), self.text))
        for text, expect in ((self.text, True), ("other", False)):
            query = 'ASK {?s ?p "%s"}' % text
            self.assertEqual(SPARQLQuery(query.encode("utf-8")).execute(
                                model).get_boolean(), expect)
        self.assertRaises(UnicodeDecodeError, SPARQLQuery,
                          query.encode("utf-8") + b"\xe9")

    def parse(self, parser, content):
        """Parse in both ways and return the only object, or None"""
        model = Model()
        self.assertTrue(parser().parse_string_into_model(model, content,
                                                         self.base))
        found = [str(s.object) for s in model]
        stream = parser().parse_string_as_stream(content,
                                                 self.base.encode("utf-8"))
        self.assertEqual([str(s.object) for s in stream], found)
        self.assertTrue(len(found) < 2)
        return found[0] if found else None

    def testParse(self):
        turtle = '<s> <p> "%s" .' % self.text
        self.assertEqual(self.parse(TurtleParser, turtle.encode("utf-8")),
                         self.text)
        self.assertTrue(self.parse(TurtleParser, b"") is None)

    def testParseEncodings(self):
        # The content of a file has to be parsed as it is
        xml = """<?xml version="1.0" encoding="%s"?>
<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
         xmlns:e="http://example.org/">
 <rdf:Description rdf:about=""><e:p>%s</e:p></rdf:Description>
</rdf:RDF>"""
        for encoding in ("utf-8", "iso-8859-1", "utf-16"):
            content = (xml % (encoding, self.text)).encode(encoding)
            self.assertEqual(self.parse(RDFXMLParser, content), self.text,
                             encoding)

    def testParseBytesType(self):
        parser = TurtleParser()
        uri = Uri(self.base)
        self.assertRaises(TypeError,
                Redland.librdf_python_parser_parse_bytes_as_stream,
                parser._parser, "text", uri._reduri)
        self.assertRaises(TypeError,
                Redland.librdf_python_parser_parse_bytes_into_model,
                parser._parser, None, uri._reduri, Model()._model)


class RedlandLifetimeCase(unittest.TestCase):
    # Code run before each program: expressions for one object of each class
    prelude = """
import copy, gc, pickle, sys
import RDF
def model(storage=None):
    m = RDF.Model(storage)
    for i in range(3):
        m.append(RDF.Statement(uri("s"), uri("p"), str(i)))
    return m
def uri(name):
    return RDF.Uri("http://example.org/" + name)
def triples(m):
    return RDF.SPARQLQuery("CONSTRUCT {?s ?p ?o} WHERE {?s ?p ?o}").execute(m)
def rows(m):
    return RDF.SPARQLQuery("SELECT ?s ?p ?o WHERE {?s ?p ?o}").execute(m)
"""
    values = ["uri('u')", "RDF.Node('literal')", "RDF.Node(uri('u'))",
              "RDF.Node(literal='1', datatype=uri('d'))",
              "RDF.Node(literal='1', language='en')", "RDF.Node(blank='b')",
              "RDF.Statement(uri('s'), uri('p'), 'o')"]
    others = ["RDF.World()", "RDF.MemoryStorage()", "model()",
              "model().as_stream()", "model().get_targets(uri('s'), uri('p'))",
              "RDF.Parser()",
              "RDF.NTriplesParser().parse_string_as_stream("
              "'<a:a> <a:b> <a:c> .', uri('b'))",
              "RDF.Serializer()", "RDF.SPARQLQuery('ASK {?s ?p ?o}')",
              "rows(model())", "triples(model())",
              "triples(model()).as_stream()"]

    def run_program(self, program, status=0):
        """Run a program in a new process as a failure may be a crash"""
        process = subprocess.Popen([sys.executable, "-c",
                self.prelude + program],
                stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        out, err = process.communicate()
        self.assertEqual((process.returncode, out if status == 0 else None),
                (status, out if status == 0 else None),
                "failed with status %d: %s%s" % (process.returncode, program,
                                                 err.decode("utf-8")))
        return out.decode("utf-8"), err.decode("utf-8")

    def testCopyValues(self):
        for value in self.values:
            for function in ("copy.copy", "copy.deepcopy"):
                self.run_program("""
old = %s
old.note = ["a"]
new = %s(old)
assert type(new) is type(old) and new == old and str(new) == str(old)
assert new.note == old.note
text = str(old)
del old
gc.collect()
assert str(new) == text
del new
""" % (value, function))

    def testCopyIsIndependent(self):
        old = Statement(Uri("http://s/"), Uri("http://p/"), "o")
        for new in (copy.copy(old), copy.deepcopy(old)):
            new.object = Node("changed")
            self.assertEqual(str(old.object), "o")

    def testCopyRefused(self):
        for other in self.others:
            self.run_program("""
old = %s
for function in (copy.copy, copy.deepcopy, lambda o: copy.deepcopy([o])):
    try:
        function(old)
    except TypeError:
        pass
    else:
        raise AssertionError("copied")
del old
""" % other)

    def testPickleRefused(self):
        for item in self.values + self.others:
            self.run_program("""
for protocol in range(pickle.HIGHEST_PROTOCOL + 1):
    try:
        pickle.loads(pickle.dumps(%s, protocol))
    except TypeError:
        pass
    else:
        raise AssertionError("pickled")
""" % item)

    def testCopyNamespace(self):
        ns = NS("http://example.org/")
        node = ns.name
        for new in (copy.copy(ns), copy.deepcopy(ns),
                    pickle.loads(pickle.dumps(ns))):
            self.assertTrue(isinstance(new, NS))
            self.assertEqual(new.name, node)

    # Expressions for storages that need no files
    storages = ["RDF.MemoryStorage()",
                "RDF.HashStorage('h', options=\"hash-type='memory'\")",
                "RDF.Storage(storage_name='trees', name='', "
                "options_string='')"]

    def testModelsOnOneStorage(self):
        for storage in self.storages:
            for first, second in (("m1", "m2"), ("m2", "m1")):
                self.run_program("""
storage = %s
m1 = model(storage)
m2 = RDF.Model(storage)
m2.append(RDF.Statement(uri("s"), uri("p"), "m2"))
assert m1.size() == m2.size() == 4
del %s
gc.collect()
%s.append(RDF.Statement(uri("s"), uri("p"), "last"))
assert len(list(%s.as_stream())) == 5
del %s, storage
""" % (storage, first, second, second, second))

    def testModelReplacedOnStorage(self):
        self.run_program("""
storage = RDF.MemoryStorage()
m = model(storage)
m = RDF.Model(storage)
assert m.size() == 3
del m
m = model(storage)
assert m.size() == 3
del m, storage
""")

    def testModelCopyConstructor(self):
        for contexts in ("no", "yes"):
            for first, second in (("m1", "m2"), ("m2", "m1")):
                self.run_program("""
contexts = "%s"
m1 = RDF.Model(RDF.HashStorage("h",
    options="hash-type='memory',contexts='%%s'" %% contexts))
context = RDF.Node(uri("c")) if contexts == "yes" else None
m1.append(RDF.Statement(uri("s"), uri("p"), "o"), context)
m1.append(RDF.Statement(uri("s"), uri("p"), "no context"))
def contents(m):
    return sorted((str(s), str(c)) for s, c in m.as_stream_context())
before = contents(m1)
m2 = RDF.Model(model=m1)
assert len(before) == 2 and contents(m2) == before, contents(m2)
m1.append(RDF.Statement(uri("s"), uri("p"), "m1"))
m2.append(RDF.Statement(uri("s"), uri("p"), "m2"))
m2.append(RDF.Statement(uri("s"), uri("p"), "m2 again"))
assert (m1.size(), m2.size()) == (3, 4)
m3 = RDF.Model(model=m2)
size = %s.size()
stream = %s.as_stream()
del %s
gc.collect()
assert %s.size() == len(list(stream)) == size
assert m3.size() == 4
""" % (contexts, second, second, first, second))

    def testModelCopyRefused(self):
        # Only some librdf storages can be copied
        self.run_program("""
m = model()
try:
    RDF.Model(model=m)
except RDF.RedlandError:
    pass
else:
    raise AssertionError("copied")
assert m.size() == 3
""")

    def testModelCopyNotEmpty(self):
        # The storage of the copy may be an existing persistent one
        self.run_program("""
import Redland
old = model(RDF.HashStorage("h", options="hash-type='memory'"))
def existing(storage):
    return Redland.librdf_new_storage(RDF._world._world, "uri",
                                      "file:../data/dc.rdf", "")
Redland.librdf_new_storage_from_storage = existing
try:
    RDF.Model(model=old)
except RDF.RedlandError:
    pass
else:
    raise AssertionError("copied")
""")

    def testStorageKeptWithoutModel(self):
        # A storage is closed when its librdf model is freed, which empties
        # a memory storage and leaves others unusable or without their data
        for storage in self.storages:
            self.run_program("""
try:
    storage = %s
except RDF.RedlandError:
    sys.exit(0)
m = model(storage)
del m
gc.collect()
m = RDF.Model(storage)
assert len(list(m.as_stream())) == 3
m.append(RDF.Statement(uri("s"), uri("p"), "more"))
stream = m.as_stream()
del m
gc.collect()
m = RDF.Model(storage)
del storage
gc.collect()
assert len(list(stream)) == 4
assert len(list(m.as_stream())) == 4
del stream, m
""" % storage)

    def testModelKeptByQuery(self):
        # The librdf query uses the model until it is executed again
        storage = MemoryStorage()
        model = Model(storage)
        statement = Statement(Uri("http://s/"), Uri("http://p/"), "o")
        model.append(statement)
        query = SPARQLQuery("ASK {?s ?p ?o}")
        query.execute(model)
        del model
        model = Model(storage)
        self.assertEqual(model.size(), 1)
        del model
        other = Model()
        self.assertFalse(query.execute(other).get_boolean())
        # The storage keeps its statements while it has no Model
        model = Model(storage)
        self.assertEqual(model.size(), 1)

    def testExitWithLiveObjects(self):
        for item in self.values + self.others:
            for ending, status in (("", 0), ("sys.exit()", 0),
                                   ("raise ValueError", 1)):
                out, err = self.run_program("""
class Holder(object):
    pass
keep = %s
cycle = Holder()
cycle.me = cycle
cycle.keep = %s
sys.keep = %s
%s
""" % (item, item, item, ending), status)
                self.assertFalse("ignored" in err, err)

    def testWorldFreedLast(self):
        for item in self.values + self.others[1:]:
            self.run_program("""
freed = []
free = RDF.World._free
def free_world(self, world):
    freed.append(world)
    free(world)
RDF.World._free = free_world
keep = %s
RDF._world.__del__()
assert not freed
del keep
gc.collect()
assert len(freed) == 1
""" % item)

    def testFreedInOrder(self):
        # Python may call __del__ in any order for the objects in a cycle
        self.run_program("""
import itertools
freed = []
def record(cls, name, freeing=None):
    free = getattr(cls, name)
    def method(self, object):
        freed.append(freeing or cls.__name__)
        free(object)
    setattr(cls, name, method)
for cls in (RDF.Iterator, RDF.Stream):
    record(cls, "_free")
# A Query frees the librdf results of its QueryResults
record(RDF.Query, "_free_results", "QueryResults")
# A Storage frees the librdf model that its Models share
record(RDF.Storage, "_free_model", "Model")
record(RDF.Storage, "_free_storage")
record(RDF.Query, "_free_query")

def objects():
    storage = RDF.MemoryStorage()
    m = model(storage)
    query = RDF.SPARQLQuery("CONSTRUCT {?s ?p ?o} WHERE {?s ?p ?o}")
    results = query.execute(m)
    return [storage, m, m.get_targets(uri("s"), uri("p")), query, results,
            results.as_stream()]

for order in itertools.permutations(range(6)):
    del freed[:]
    all = objects()
    for i in order:
        all[i].__del__()
    assert len(freed) == 6, freed
    for before, after in (("Stream", "QueryResults"),
                          ("QueryResults", "Query"), ("Query", "Model"),
                          ("Iterator", "Model"), ("Model", "Storage")):
        assert freed.index(before) < freed.index(after), (order, freed)
""")

    def testResultValuesFreed(self):
        self.run_program("""
import Redland
made, freed = [], []
def record(name):
    function = getattr(Redland, name)
    def method(*args):
        node = function(*args)
        made.append(int(node))
        return node
    setattr(Redland, name, method)
m = model()
# Both give a reference to a node that has to be freed
record("librdf_query_results_get_binding_value")
record("librdf_new_node_from_node")
free = RDF.Node._free
def free_node(self, node):
    freed.append(int(node))
    free(node)
RDF.Node._free = free_node
all = list(rows(m))
assert len(all) == 3 and len(made) >= 9 and not freed
del all
gc.collect()
assert sorted(freed) == sorted(made)
""")

    def testFeatureValuesFreed(self):
        self.run_program("""
import Redland
made, freed = [], []
def record(name):
    function = getattr(Redland, name)
    def method(*args):
        node = function(*args)
        made.append(int(node))
        return node
    setattr(Redland, name, method)
m = model()
# All give a reference to a node that has to be freed
for name in ("model_get_feature", "parser_get_feature",
             "serializer_get_feature", "new_node_from_node"):
    record("librdf_" + name)
free = RDF.Node._free
def free_node(self, node):
    freed.append(int(node))
    free(node)
RDF.Node._free = free_node
prefix = "http://feature.librdf.org/"
values = [m.get_feature(prefix + "model-contexts"),
          RDF.Parser().get_feature(prefix + "raptor-scanForRDF"),
          RDF.Serializer().get_feature(prefix + "raptor-xmlDeclaration")]
assert [str(value) for value in values] == ["0", "0", "1"]
assert len(made) >= 3 and not freed
del values
gc.collect()
assert sorted(freed) == sorted(made), (made, freed)
""")

    def testUriFilterFreed(self):
        self.run_program("""
import weakref
class Filter(object):
    calls = 0
    def __call__(self, uri):
        self.calls += 1
        return False
def parse(parser):
    parser.parse_into_model(RDF.Model(), "file:../data/dc.rdf")
def freed(filter):
    gc.collect()
    return filter() is None

# The filter is freed with the parser
parser, filter = RDF.RDFXMLParser(), Filter()
ref = weakref.ref(filter)
parser.set_uri_filter(filter)
del filter
parse(parser)
assert ref().calls == 1
del parser
assert freed(ref)

# or when it is replaced
parser, filter = RDF.RDFXMLParser(), Filter()
ref = weakref.ref(filter)
parser.set_uri_filter(filter)
parser.set_uri_filter(lambda uri: False)
del filter
assert freed(ref)
parse(parser)

# or when they refer to each other
parser, filter = RDF.RDFXMLParser(), Filter()
ref, parser_ref = weakref.ref(filter), weakref.ref(parser)
filter.parser = parser
parser.set_uri_filter(filter)
del filter
parse(parser)
assert ref().calls == 1
del parser
assert freed(ref) and freed(parser_ref)

# but not before a stream that needs the parser
filter = Filter()
ref = weakref.ref(filter)
def stream(filter):
    parser = RDF.RDFXMLParser()
    parser.set_uri_filter(filter)
    return parser.parse_as_stream("file:../data/dc.rdf")
s = stream(filter)
del filter
assert not freed(ref)
assert len(list(s)) == 3
del s
assert freed(ref)

# Some are left at exit
parser = RDF.RDFXMLParser()
parser.set_uri_filter(Filter())
cycle, filter = RDF.RDFXMLParser(), Filter()
filter.parser = cycle
cycle.set_uri_filter(filter)
""")

    def testDebug(self):
        for item in self.values + self.others:
            out, err = self.run_program("""
RDF.debug(1)
keep = %s
assert RDF.debug() == 1
""" % item)
            self.assertTrue("Destroying RDF." in out, out)
            self.assertFalse("Traceback" in err, err)

    def testDebugDoesNotSerialize(self):
        # The string of a Model or QueryResults is all of its triples
        out, err = self.run_program("""
class Creator(object):
    def __str__(self):
        raise AssertionError("made a string")
RDF.debug(1)
RDF.Stream(None, Creator())
RDF.Iterator(None, Creator())
""")
        self.assertTrue("Creating RDF.Stream" in out, out)
        self.assertTrue("Creating RDF.Iterator" in out, out)
        self.assertFalse("Traceback" in err, err)

    def testCollectCycle(self):
        for other in self.others:
            self.run_program("""
def tie(object):
    # Put each of the objects in a reference cycle with itself
    if isinstance(object, RDF._Wrapper) and object is not RDF._world:
        needs = object._needs
        object.me = object
        for needed in needs:
            tie(needed)
users = RDF._world._users
for i in range(5):
    tie(%s)
    gc.collect()
assert RDF._world._users == users
""" % other)

    def testStorageWrittenAtExit(self):
        directory = tempfile.mkdtemp()
        try:
            path = os.path.join(directory, "test.rdf")
            for keep in ("m", "m.as_stream()", "rows(m)", "triples(m)",
                         "m.run_as_statements(RDF.SPARQLQuery("
                         "'CONSTRUCT {?s ?p ?o} WHERE {?s ?p ?o}'))"):
                self.run_program("""
m = model(RDF.FileStorage(%r))
keep = [%s]
keep.append(keep)
""" % (path, keep))
                storage = Storage(storage_name="file", name=path,
                                  options_string="")
                self.assertEqual(Model(storage).size(), 3, keep)
                os.remove(path)
        finally:
            shutil.rmtree(directory)


if __name__ == '__main__':
    unittest.main()
