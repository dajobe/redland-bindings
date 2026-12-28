--[[
 * test.lua - Redland Lua Interface test program
 *
 * Joe Presbrey - http://presbrey.mit.edu/
 * 2010-09-20
 *
 * This package is Free Software and part of Redland http://librdf.org/
 * 
 * It is licensed under the following three licenses as alternatives:
 *   1. GNU Lesser General Public License (LGPL) V2.1 or any newer version
 *   2. GNU General Public License (GPL) V2 or any newer version
 *   3. Apache License, V2.0 or any newer version
 * 
 * You may not use this file except in compliance with at least one of
 * the above three licenses.
 * 
 * See LICENSE.html or LICENSE.txt at the top of this package for the
 * full license terms.
 *
]]--

failures = 0;

function check(ok, what)
    if not ok then
        print("FAILED: "..what);
        failures = failures + 1;
    end
end

function contains(str, text)
    return str ~= nil and string.find(str, text, 1, true) ~= nil;
end

-- Test the module in the current directory and not an installed one
package.cpath = "./?.so";

print("Testing Redland...");
require("redland");

world = redland.librdf_new_world();
check(world ~= nil, "create world");
print("Redland world opened");

storage = redland.librdf_new_storage(world,'hashes','dummy',"new=yes,hash-type='memory'");
check(storage ~= nil, "create storage");
print("Redland storage created");

model = redland.librdf_new_model(world,storage,'');
check(model ~= nil, "create model");
print("Redland model created");

parser = redland.librdf_new_parser(world,'rdfxml','application/rdf+xml',null);
check(parser ~= nil, "create parser");
print("Redland parser created");

uri = redland.librdf_new_uri(world,'file:../data/dc.rdf');

print("Parsing...");
status = redland.librdf_parser_parse_into_model(parser,uri,uri,model);
check(status == 0, "parse into model");
check(redland.librdf_model_size(model) == 3, "model has 3 statements");
print("Done...");

redland.librdf_free_uri(uri);

redland.librdf_free_parser(parser);

query = redland.librdf_new_query(world, 'sparql', null, "PREFIX dc: <http://purl.org/dc/elements/1.1/> SELECT ?a ?c ?d WHERE { ?a dc:title ?c . OPTIONAL { ?a dc:related ?d } }", null);
print("Querying for dc:titles:");
results = redland.librdf_model_query_execute(model, query);
count=0;
while not(results == nil) and redland.librdf_query_results_finished(results) == 0 do
    print("result "..count..": {");
    for i = 0, redland.librdf_query_results_get_bindings_count(results) - 1, 1 do
        val = redland.librdf_query_results_get_binding_value(results, i);
        if val then
            nval = redland.librdf_node_to_string(val);
        else
            nval = "(unbound)";
        end
        name = redland.librdf_query_results_get_binding_name(results, i);
        print("  "..name.."="..(nval or "(nil)"));
        if name == "c" then
            check(nval == '"Dave Beckett\'s Home Page"', "value of ?c");
        end
    end
    print("}");
    redland.librdf_query_results_next(results);
    count = count + 1;
end
if not(results == nil) then
    print("Returned "..count.." results");
end
check(count == 1, "query returned 1 result");

results = nil;

print "\nExecuting query again";
results = redland.librdf_model_query_execute(model, query);
if not(results == nil) then
  str = redland.librdf_query_results_to_string(results, nil, nil);
  check(contains(str, "Dave Beckett's Home Page"), "query results as an XML string");
  print("Query results serialized to an XML string size "..string.len(str or "").." bytes");
else
  check(false, "execute query again");
end

serializer = redland.librdf_new_serializer(world, "rdfxml", "", nil);
check(serializer ~= nil, "create serializer");
print("Redland serializer created");

base = redland.librdf_new_uri(world, "http://example.org/base.rdf");

print("Serializing...");
status = redland.librdf_serializer_serialize_model_to_file(serializer,'./test-out.rdf',base,model);
check(status == 0, "serialize model to file");
file = io.open("./test-out.rdf");
check(file ~= nil and contains(file:read("*a"), "Dave Beckett's Home Page"), "content of the serialized file");
if file then
    file:close();
end
print("Done...");

redland.librdf_free_serializer(serializer);

redland.librdf_free_uri(base);

redland.librdf_free_model(model);

redland.librdf_free_storage(storage);

if failures > 0 then
    print(failures.." tests FAILED");
    os.exit(1);
end

print("Done");