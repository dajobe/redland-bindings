<?php
/* -*- Mode: php; c-basic-offset: 2 -*-
 *
 * test.php - Redland PHP Interface test program
 *
 * Copyright (C) 2002-2007 David Beckett - http://www.dajobe.org/
 * Copyright (C) 2003 Morten Frederiksen - http://purl.org/net/morten/
 * Copyright (C) 2002-2004 University of Bristol - http://www.bristol.ac.uk/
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
 *
 */

/* ------------------------------------------------------------------------ */

error_reporting(E_ALL);

$failures=0;

function check($ok, $what) {
  global $failures;
  if(!$ok) {
    print "FAILED: $what\n";
    $failures++;
  }
}

/* Any PHP warning, notice or deprecation message is a test failure */
function check_error_handler($level, $message, $file, $line) {
  check(false, "PHP error at $file line $line: $message");
  return true;
}
set_error_handler('check_error_handler');


print "Testing Redland...\n";
$dlls = array("redland.so", "php_redland.dll", "redland.dylib", "redland.bundle");
foreach ($dlls as $dll) {
  if(file_exists($dll)) {
    dl($dll);
  }
}

if(!extension_loaded('redland')) {
  print "FAILED: could not load the redland extension\n";
  exit(1);
}

$world=librdf_php_get_world();
check($world !== null, 'get world');

print "Redland world opened\n";

$storage=librdf_new_storage($world,'hashes','dummy',"new=yes,hash-type='memory'");
check($storage !== null, 'create storage');
print "Redland storage created\n";

$model=librdf_new_model($world,$storage,'');
check($model !== null, 'create model');
print "Redland model created\n";

$parser=librdf_new_parser($world,'rdfxml','application/rdf+xml',null);
check($parser !== null, 'create parser');
print "Redland parser created\n";

$uri=librdf_new_uri_from_filename($world,realpath(dirname(__FILE__).'/../data/dc.rdf'));

print "Parsing...\n";
$status=librdf_parser_parse_into_model($parser,$uri,$uri,$model);
check($status === 0, 'parse into model');
check(librdf_model_size($model) === 3, 'model has 3 statements');
print "Done...\n";

librdf_free_uri($uri);

librdf_free_parser($parser);


/* A NULL librdf_uri* or librdf_node* is a PHP null in both directions */
check(librdf_php_get_null_uri() === null, 'NULL URI is returned as null');
check(librdf_php_get_null_node() === null, 'NULL node is returned as null');
$node=librdf_new_node_from_typed_literal($world,'text',null,null);
check($node !== null, 'null is accepted for a URI argument');
$caught=false;
try {
  librdf_node_to_string($storage);
} catch (Throwable $e) {
  $caught=true;
}
check($caught, 'argument of the wrong type is rejected');
librdf_free_node($node);


/* A null librdf_world* is rejected except where librdf allows it */
foreach (array(array('librdf_new_uri', 'http://example.org/'),
               array('librdf_new_node'),
               array('librdf_new_storage', 'memory', 'test', ''),
               array('librdf_parser_check_name', 'rdfxml')) as $args) {
  $function=array_shift($args);
  $message='';
  try {
    $function(null, ...$args);
  } catch (Throwable $e) {
    $message=$e->getMessage();
  }
  check(strpos($message, 'NULL librdf_world') !== false,
        "$function: null world is rejected");
}
check(librdf_free_world(null) === null, 'free of a null world does nothing');
check(librdf_parser_guess_name2(null,'text/turtle',null,null) === null,
      'guess parser name with a null world is null');


/* A length may be shorter than its string but not longer */
function check_length_rejected($what, $function, ...$args) {
  $message='';
  try {
    $function(...$args);
  } catch (Throwable $e) {
    $message=$e->getMessage();
  }
  check(strpos($message, 'larger than the string') !== false,
        "$what: length larger than the string is rejected");
}

function digest_of($string, $length) {
  global $world;
  $digest=librdf_new_digest($world,'MD5');
  librdf_digest_init($digest);
  librdf_digest_update($digest,$string,$length);
  librdf_digest_final($digest);
  return librdf_digest_to_string($digest);
}

$content="<http://example.org/s> <http://example.org/p> \"o\" .\n";
$length=strlen($content);
$uri=librdf_new_uri($world,'http://example.org/');
$parser=librdf_new_parser($world,'ntriples',null,null);
$counted_storage=librdf_new_storage($world,'memory','counted','');
$counted_model=librdf_new_model($world,$counted_storage,'');

check(digest_of('abc', 3) === md5('abc'), 'digest of a whole string');
check(digest_of('abc', 2) === md5('ab'), 'digest of the start of a string');
check(digest_of("a\0b", 3) === md5("a\0b"), 'digest of a string with a NUL');
check(digest_of('', 0) === md5(''), 'digest of an empty string');
$status=librdf_parser_parse_counted_string_into_model($parser,$content,$length,$uri,$counted_model);
check($status === 0, 'parse counted string into model');
check(librdf_model_size($counted_model) === 1, 'counted string has 1 statement');
$stream=librdf_parser_parse_counted_string_as_stream($parser,$content.'junk',$length,$uri);
check($stream !== null && !librdf_stream_end($stream),
      'parse the start of a string as a stream');
librdf_free_stream($stream);

foreach (array(1, 5000) as $extra) {
  check_length_rejected("digest update +$extra", 'digest_of', 'abc', 3 + $extra);
  check_length_rejected("parse into model +$extra",
                        'librdf_parser_parse_counted_string_into_model',
                        $parser, $content, $length + $extra, $uri, $counted_model);
  check_length_rejected("parse as stream +$extra",
                        'librdf_parser_parse_counted_string_as_stream',
                        $parser, $content, $length + $extra, $uri);
}
/* A negative length becomes a very large size_t */
check_length_rejected('digest update -1', 'digest_of', 'abc', -1);

librdf_free_model($counted_model);
librdf_free_storage($counted_storage);
librdf_free_parser($parser);
librdf_free_uri($uri);


$query = librdf_new_query($world, 'sparql', null, "PREFIX dc: <http://purl.org/dc/elements/1.1/> SELECT ?a ?c ?d WHERE { ?a dc:title ?c . OPTIONAL { ?a dc:related ?d } }", null);
print "Querying for dc:titles:\n";
$results=librdf_model_query_execute($model, $query);
$count=0;
while($results !== null && !librdf_query_results_finished($results)) {
  $count++;
  print "result $count: {\n";
  for ($i=0; $i < librdf_query_results_get_bindings_count($results); $i++)
  {
    $val=librdf_query_results_get_binding_value($results, $i);
    if ($val !== null)
      $nval=librdf_node_to_string($val);
    else
      $nval='(unbound)';
    $name=librdf_query_results_get_binding_name($results, $i);
    print "  ".$name."=".$nval."\n";
    if ($name == 'c')
      check($nval === '"Dave Beckett\'s Home Page"', 'value of ?c');
  }
  print "}\n";
  librdf_query_results_next($results);
}
if ($results !== null)
  print "Returned $count results\n";
check($count === 1, 'query returned 1 result');
$results=null;

print "\nExecuting query again\n";
$results=librdf_model_query_execute($model, $query);
if ($results !== null) {
  $str=librdf_query_results_to_string($results, null, null);
  print "Query results serialized to an XML string size ".strlen($str)." bytes\n";
  check(strpos($str, "Dave Beckett's Home Page") !== false,
        'query results as an XML string');
} else
  check(false, 'execute query again');


$serializer=librdf_new_serializer($world,'rdfxml',null, null);
check($serializer !== null, 'create serializer');
print "Redland serializer created\n";

$base=librdf_new_uri($world,'http://example.org/base.rdf');

print "Serializing...\n";
$status=librdf_serializer_serialize_model_to_file($serializer,'./test-out.rdf',$base,$model);
check($status === 0, 'serialize model to file');
check(strpos(file_get_contents('./test-out.rdf'), "Dave Beckett's Home Page") !== false,
      'content of the serialized file');
print "Done...\n";

librdf_free_serializer($serializer);

librdf_free_uri($base);

librdf_free_model($model);

librdf_free_storage($storage);


if ($failures) {
  print "$failures tests FAILED\n";
  exit(1);
}

print "Done\n";

?>
