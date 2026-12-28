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


/* A null is rejected for every other argument where librdf would crash */
function check_null_rejected($argnum, $function, ...$args) {
  $message='';
  try {
    $function(...$args);
  } catch (Throwable $e) {
    $message=$e->getMessage();
  }
  check($message === "NULL value in argument $argnum of $function",
        "$function: null in argument $argnum is rejected");
}

foreach (array('librdf_digest_final',
               'librdf_digest_init',
               'librdf_digest_to_string',
               'librdf_iterator_get_context',
               'librdf_iterator_get_object',
               'librdf_log_message_code',
               'librdf_log_message_facility',
               'librdf_log_message_level',
               'librdf_log_message_locator',
               'librdf_log_message_message',
               'librdf_model_transaction_commit',
               'librdf_model_transaction_rollback',
               'librdf_model_transaction_start',
               'librdf_node_get_blank_identifier',
               'librdf_node_get_literal_value_datatype_uri',
               'librdf_node_is_blank',
               'librdf_node_is_literal',
               'librdf_node_is_resource',
               'librdf_parser_get_accept_header',
               'librdf_parser_get_namespaces_seen_count',
               'librdf_query_get_limit',
               'librdf_query_get_offset',
               'librdf_stream_get_context',
               'librdf_stream_get_object') as $function)
  check_null_rejected(1, $function, null);
foreach (array('librdf_parser_get_namespaces_seen_prefix',
               'librdf_parser_get_namespaces_seen_uri',
               'librdf_query_set_limit',
               'librdf_query_set_offset') as $function)
  check_null_rejected(1, $function, null, 0);

$uri=librdf_new_uri($world,'http://example.org/');
$digest=librdf_new_digest($world,'MD5');
librdf_digest_init($digest);
check_null_rejected(1, 'librdf_digest_update', null, 'abc', 3);
check_null_rejected(1, 'librdf_digest_update_string', null, 'abc');
check_null_rejected(2, 'librdf_digest_update_string', $digest, null);
check_null_rejected(1, 'librdf_model_load', null, $uri, null, null, null);
check_null_rejected(1, 'librdf_model_to_string', null, $uri, null, null, null);
check_null_rejected(3, 'librdf_new_hash_from_array_of_strings',
                    $world, 'memory', null);
check_null_rejected(4, 'librdf_new_query', $world, 'sparql', null, null, null);
librdf_free_uri($uri);

/* and is still accepted where librdf allows it */
check(librdf_iterator_end(null) === 1, 'a null iterator is at its end');
check(librdf_stream_end(null) === 1, 'a null stream is at its end');
check(librdf_free_digest(null) === null, 'free of a null digest does nothing');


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

/* A null has no bytes so only a length of 0 is allowed */
check(digest_of(null, 0) === md5(''), 'digest of a null with length 0');
check_length_rejected('digest update of null', 'digest_of', null, 3);
check_length_rejected('parse null into model',
                      'librdf_parser_parse_counted_string_into_model',
                      $parser, null, $length, $uri, $counted_model);
check_length_rejected('parse null as stream',
                      'librdf_parser_parse_counted_string_as_stream',
                      $parser, null, $length, $uri);

librdf_free_model($counted_model);
librdf_free_storage($counted_storage);
librdf_free_parser($parser);
librdf_free_uri($uri);


/* An error is an exception with the message that librdf logged */
function check_redland_exception($what, $expected, $function, ...$args) {
  $exception=null;
  try {
    $function(...$args);
  } catch (Throwable $e) {
    $exception=$e;
  }
  check($exception instanceof RedlandException, "$what: throws RedlandException");
  check($exception !== null &&
        strpos($exception->getMessage(), $expected) !== false,
        "$what: exception message");
}

check_redland_exception('logged error', 'test error message number 1.',
                        'librdf_internal_test_error', $world);
check(librdf_php_last_log_message() === 'test error message number 1.',
      'last message is kept after an exception');
check(librdf_php_last_log_level() === 4, 'last level is kept after an exception');
check(librdf_parser_check_name($world,'rdfxml') !== 0,
      'the call after an exception does not throw');
check_redland_exception('unknown parser', "parser 'nosuchparser' not found",
                        'librdf_new_parser', $world, 'nosuchparser', null, null);
check_redland_exception('unknown storage', "storage 'nosuchstorage' not found",
                        'librdf_new_storage', $world, 'nosuchstorage', 'x', '');

$uri=librdf_new_uri($world,'http://example.org/');
$bad_storage=librdf_new_storage($world,'memory','bad','');
$bad_model=librdf_new_model($world,$bad_storage,'');
$parser=librdf_new_parser($world,'rdfxml',null,null);
check_redland_exception('malformed RDF/XML', 'XML parser error',
                        'librdf_parser_parse_string_into_model',
                        $parser, '<broken', $uri, $bad_model);
librdf_free_parser($parser);

/* The exception is for the first error and the last message is the last one */
$parser=librdf_new_parser($world,'ntriples',null,null);
check_redland_exception('two syntax errors', "'j'",
                        'librdf_parser_parse_string_into_model',
                        $parser, "junk\nKunk\n", $uri, $bad_model);
check(strpos(librdf_php_last_log_message(), "'K'") !== false,
      'last message is the second syntax error');
check_redland_exception('syntax error before a statement', "'j'",
                        'librdf_parser_parse_string_into_model',
                        $parser, "junk\n".$content, $uri, $bad_model);
check(librdf_model_size($bad_model) === 1,
      'statement after a syntax error is in the model');
check_redland_exception('stream with a syntax error', "'j'",
                        'librdf_parser_parse_string_as_stream', $parser,
                        $content."junk\n", $uri);

/* A warning is not an exception */
check(librdf_internal_test_warning($world) === null, 'warning does not throw');
check(librdf_php_last_log_message() === 'test warning message number 2.',
      'warning is the last message');
check(librdf_php_last_log_level() === 3, 'warning is the last level');
$bad_query=librdf_new_query($world,'sparql',null,'SELECT ?a WHERE { ?a ?b ?c }',null);
$results=librdf_model_query_execute($model,$bad_query);
check($results !== null,
      'query with an unused variable gives results');
check(strpos(librdf_php_last_log_message(), 'unused') !== false,
      'query with an unused variable logs a warning');
librdf_free_query_results($results);
librdf_free_query($bad_query);

/* The message of an exception is not leaked */
function max_memory_kbytes() {
  $kbytes=getrusage()['ru_maxrss'];
  return PHP_OS_FAMILY === 'Darwin' ? $kbytes / 1024 : $kbytes;
}

function check_no_leak($what, $function, ...$args) {
  $throws=0;
  $before=max_memory_kbytes();
  for ($i=0; $i < 200; $i++) {
    try {
      $function(...$args);
    } catch (RedlandException $e) {
      $throws++;
    }
    unset($e);
  }
  check($throws === 200, "$what: always throws");
  check(max_memory_kbytes() - $before < 20 * 1024, "$what: does not leak");
}

$long=str_repeat('x', 200000);
check_no_leak('long message', 'librdf_new_parser', $world, $long, null, null);

librdf_free_parser($parser);
librdf_free_model($bad_model);
librdf_free_storage($bad_storage);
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

/* Copying a query is an exception before librdf 1.0.18, which would end PHP,
 * and after that returns null unless librdf learns how to do it */
$message='';
$copy=null;
try {
  $copy=librdf_new_query_from_query($query);
} catch (Throwable $e) {
  $message=$e->getMessage();
}
if(librdf_version_decimal_get() < 10018)
  check(strpos($message, 'not supported by this version') !== false,
        'copying a query is rejected');
else
  check($copy === null || is_object($copy), 'copying a query returns');
$copy=null;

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


/* A message about a syntax error has a location with a URI.  Logging another
 * after the world of that URI is freed must not use it.  This ends the use of
 * $world so has to be last. */
$other_world=librdf_new_world();
librdf_world_open($other_world);
librdf_php_world_set_logger($other_world);

$parser=librdf_new_parser($world,'ntriples',null,null);
$uri=librdf_new_uri($world,'http://example.org/');
$storage=librdf_new_storage($world,'memory','bad','');
$model=librdf_new_model($world,$storage,'');
librdf_php_free_last_log();
check_redland_exception('syntax error with a location', "'j'",
                        'librdf_parser_parse_string_into_model',
                        $parser, "junk\n", $uri, $model);
librdf_free_model($model);
librdf_free_storage($storage);
librdf_free_uri($uri);
librdf_free_parser($parser);
librdf_php_world_finish();

check_redland_exception('error in another world',
                        'test error message number 1.',
                        'librdf_internal_test_error', $other_world);
librdf_free_world($other_world);


if ($failures) {
  print "$failures tests FAILED\n";
  exit(1);
}

print "Done\n";

?>
