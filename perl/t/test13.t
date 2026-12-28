# -*- Mode: Perl -*-
#
# test13.t - Redland perl test 13 - kinds of arguments given to methods
#
# Copyright (C) 2026 David Beckett - http://www.dajobe.org/
#
# This package is Free Software and part of Redland http://librdf.org/
#
# It is licensed under the following three licenses as alternatives:
#   1. GNU Lesser General Public License (LGPL) V2.1 or any newer version
#   2. GNU General Public License (GPL) V2 or any newer version
#   3. Apache License, V2.0 or any newer version
#
# You may not use this file except in compliance with at least one of
# the above three licenses.
#
# See LICENSE.html or LICENSE.txt at the top of this package for the
# full license terms.
#
#
#

use strict;

use File::Temp;
use RDF::Redland;

$|=1;

my $test=0;

sub result ($$) {
  my($ok,$message)=@_;
  warn "$message\n" if !$ok;
  $test++;
  print $ok ? "ok $test\n" : "not ok $test\n";
}

my $uri_string='http://example.org/a';
my $uri=RDF::Redland::URI->new($uri_string);
my $node=RDF::Redland::URINode->new($uri_string);
my $literal=RDF::Redland::LiteralNode->new('value');
my $turtle="<a> <a> <b> .\n";

my $file=File::Temp->new(SUFFIX => '.ttl');
print $file $turtle;
close($file);
my $file_uri='file:' . $file->filename;

sub new_model () {
  my $storage=RDF::Redland::Storage->new('hashes', 'test13',
    "new='yes',hash-type='memory',contexts='yes'");
  return RDF::Redland::Model->new($storage, '');
}

sub new_parser () {
  return RDF::Redland::Parser->new('turtle');
}

sub new_statement () {
  return RDF::Redland::Statement->new($node, $node, $literal);
}

my $model=new_model;
$model->add_statement(new_statement);
my $all=RDF::Redland::Statement->new(undef, undef, undef);
my $serializer=RDF::Redland::Serializer->new('ntriples');
my $query=RDF::Redland::Query->new('SELECT ?s WHERE { ?s <a> ?o }', $uri);

# Get the only statement in a model as a string
sub only_statement ($) {
  my(@statements)=shift->find_statements($all);
  return @statements == 1 ? $statements[0]->as_string : scalar(@statements);
}

# A string can be used for a URI.  Each has a name, the expected result and
# what to do.
my $parsed="<$uri_string> <$uri_string> <http://example.org/b>";
my @uri_cases=(
  ['URI equals', 1, sub { $uri->equals($uri_string) ? 1 : 0 }],
  ['Model load', $parsed, sub {
     my $new=new_model;
     $new->load($file_uri, 'turtle');
     # The file is the base URI so only check that this read it
     return $new->size == 1 ? $parsed : $new->size;
   }],
  ['Model to_string', 1,
   sub { $model->to_string($uri_string, 'ntriples') =~ /"value"/ }],
  ['Model add_typed_literal_statement', qq{"1"^^<$uri_string>}, sub {
     my $new=new_model;
     $new->add_typed_literal_statement($node, $node, '1', '', $uri_string);
     my($statement)=$new->find_statements($all);
     return $statement->object->as_string;
   }],
  ['Parser new', 'RDF::Redland::Parser', sub {
     ref(RDF::Redland::Parser->new(undef, undef,
                                   'http://www.w3.org/ns/formats/Turtle'));
   }],
  ['Parser parse_as_stream', $parsed, sub {
     new_parser->parse_as_stream($file_uri, $uri_string)->current->as_string;
   }],
  ['Parser parse_into_model', $parsed, sub {
     my $new=new_model;
     new_parser->parse_into_model($file_uri, $uri_string, $new);
     return only_statement($new);
   }],
  ['Parser parse_string_as_stream', $parsed, sub {
     new_parser->parse_string_as_stream($turtle, $uri_string)->
       current->as_string;
   }],
  ['Parser parse_string_into_model', $parsed, sub {
     my $new=new_model;
     new_parser->parse_string_into_model($turtle, $uri_string, $new);
     return only_statement($new);
   }],
  ['Query new', 'RDF::Redland::Query', sub {
     ref(RDF::Redland::Query->new('SELECT ?s WHERE { ?s ?p ?o }',
                                  $uri_string));
   }],
  ['Serializer new', 'RDF::Redland::Serializer', sub {
     ref(RDF::Redland::Serializer->new(undef, undef,
                                'http://www.w3.org/ns/formats/N-Triples'));
   }],
  ['Serializer serialize_model_to_string', 1, sub {
     $serializer->serialize_model_to_string($uri_string, $model) =~ /"value"/;
   }],
  ['Serializer serialize_model_to_file', 0, sub {
     my $out=File::Temp->new;
     $serializer->serialize_model_to_file($out->filename, $uri_string, $model);
   }],
);

for my $case (@uri_cases) {
  my($name,$expected,$sub)=@$case;
  my $value=eval { $sub->() };
  $value='undef' if !defined $value;
  result($value eq $expected,
         "$name with a URI string gave $value, not $expected $@");
}

# A RDF::Redland::URI can be used for a node
my $statement=new_statement;
$statement->object($uri);
result($statement->object && $statement->object->equals($node),
       "setting an object from a URI gave " . $statement->as_string);
my(@targets)=$model->targets($uri, $uri);
result(@targets == 1, "found " . scalar(@targets) . " targets using URIs");
result($node->equals($uri), "a node is not equal to its URI");

# A string that is not a URI argument is an error, which names the method
# and does not change anything
my $string='text';
my %error_cases=(
  'Statement::subject' => sub { $statement->subject($string) },
  'Statement::predicate' => sub { $statement->predicate($string) },
  'Statement::object' => sub { $statement->object($string) },
  'Statement::equals' => sub { $statement->equals($string) },
  'Node::equals' => sub { $node->equals($string) },
  'Model::new' => sub { RDF::Redland::Model->new($string, '') },
  'Model::new_with_options' =>
    sub { RDF::Redland::Model->new_with_options($string, {}) },
  'Model::new_from_model' =>
    sub { RDF::Redland::Model->new_from_model($string) },
  'Model::add_statement' => sub { $model->add_statement($string) },
  'Model::add_statements' => sub { $model->add_statements($string) },
  'Model::add_typed_literal_statement' =>
    sub { $model->add_typed_literal_statement($string, $node, '1') },
  'Model::remove_statement' => sub { $model->remove_statement($string) },
  'Model::remove_context_statements' =>
    sub { $model->remove_context_statements($string) },
  'Model::contains_statement' => sub { $model->contains_statement($string) },
  'Model::find_statements' => sub { $model->find_statements($string) },
  'Model::as_stream' => sub { $model->as_stream($string) },
  'Model::query_execute' => sub { $model->query_execute($string) },
  'Storage::new_from_storage' =>
    sub { RDF::Redland::Storage->new_from_storage($string) },
  'Parser::parse_into_model' =>
    sub { new_parser->parse_into_model($file_uri, $uri, $string) },
  'Parser::parse_string_into_model' =>
    sub { new_parser->parse_string_into_model($turtle, $uri, $string) },
  'Query::execute' => sub { $query->execute($string) },
  'Serializer::serialize_model_to_string' =>
    sub { $serializer->serialize_model_to_string($uri, $string) },
);
for my $method (qw(sources arcs targets source arc target
                   sources_iterator arcs_iterator targets_iterator)) {
  $error_cases{"Model::$method"}=sub { $model->$method($node, $string) };
}

my $before=$statement->as_string;
for my $name (sort keys %error_cases) {
  eval { $error_cases{$name}->() };
  my $error=$@;
  result($error =~ /^RDF::Redland::$name - .*'text'/,
         "$name with a string gave error '$error'");
}
result($statement->as_string eq $before,
       "errors changed the statement to " . $statement->as_string);
result($model->size == 1, "errors changed the size to " . $model->size);

eval { $model->add_statement(new_statement, $string) };
result($@ =~ /^RDF::Redland::Model::add_statement - .*'text'/,
       "using a string as a context gave error '$@'");
eval { $model->targets($node, []) };
result($@ =~ /^RDF::Redland::Model::targets - .*class ARRAY/,
       "using an array as a node gave error '$@'");
eval { $model->remove_context_statements(undef) };
result($@ =~ /Need a context/, "removing with no context gave error '$@'");
eval { $model->load([]) };
result($@ =~ /^RDF::Redland::Model::load - .*class ARRAY/,
       "using an array as a URI gave error '$@'");

print "1..$test\n";

exit 0;
