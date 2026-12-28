# -*- Mode: Perl -*-
#
# test16.t - Redland perl test 16 - encodings of strings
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

use RDF::Redland;

$|=1;

my $test=0;

sub result ($$) {
  my($ok,$message)=@_;
  warn "$message\n" if !$ok;
  $test++;
  print $ok ? "ok $test\n" : "not ok $test\n";
}

# Show a string using only ASCII
sub show ($) {
  my $string=shift;
  return 'undef' if !defined $string;
  $string =~ s/([^ -~])/sprintf("\\x{%x}", ord($1))/ge;
  return "'$string'";
}

my $base_uri='http://example.org/';
my $subject=RDF::Redland::URINode->new('http://example.org/s');
my $all=RDF::Redland::Statement->new(undef, undef, undef);

sub new_model () {
  my $storage=RDF::Redland::Storage->new('memory', '', '');
  return RDF::Redland::Model->new($storage, '');
}

# Get the only literal in a model
sub literal_in ($) {
  my(@statements)=shift->find_statements($all);
  return @statements == 1 ? $statements[0]->object->literal_value :
    scalar(@statements) . ' statements';
}

sub parse_string ($$) {
  my($name,$string)=@_;
  my $model=new_model;
  RDF::Redland::Parser->new($name)->
    parse_string_into_model($string, $base_uri, $model);
  return literal_in($model);
}

sub rdfxml ($) {
  return '<r:RDF xmlns:r="http://www.w3.org/1999/02/22-rdf-syntax-ns#">' .
    '<r:Description r:about="http://example.org/s">' .
    '<p xmlns="http://example.org/">' . shift . '</p></r:Description></r:RDF>';
}

# Decode the result of methods that return bytes
sub decoded ($) {
  my $string=shift;
  utf8::decode($string) if defined $string;
  return $string;
}

# Each way to give librdf some text and get it back as characters
my %methods=(
  'Node' => sub { RDF::Redland::Node->new(shift)->literal_value },
  'LiteralNode' => sub { RDF::Redland::LiteralNode->new(shift)->literal_value },
  'XMLLiteralNode' =>
    sub { RDF::Redland::XMLLiteralNode->new(shift)->literal_value },
  'language' => sub {
    decoded(RDF::Redland::LiteralNode->new('a', undef, shift)->
              literal_value_language);
  },
  'BlankNode' =>
    sub { decoded(RDF::Redland::BlankNode->new(shift)->blank_identifier) },
  'URI' => sub {
    my $string=RDF::Redland::URI->new($base_uri . shift)->as_string;
    return substr($string, length($base_uri));
  },
  'URINode' => sub {
    my $string=RDF::Redland::URINode->new($base_uri . shift)->uri->as_string;
    return substr($string, length($base_uri));
  },
  'Node::new_from_uri_string' => sub {
    my $string=RDF::Redland::Node->
      new_from_uri_string($base_uri . shift)->uri->as_string;
    return substr($string, length($base_uri));
  },
  'Statement' => sub {
    my $string=RDF::Redland::Statement->new($base_uri . shift, undef, undef)->
      subject->uri->as_string;
    return substr($string, length($base_uri));
  },
  'Model::add_typed_literal_statement' => sub {
    my $model=new_model;
    $model->add_typed_literal_statement($subject, $subject, shift);
    return literal_in($model);
  },
  'parsing turtle' =>
    sub { parse_string('turtle', '<s> <p> "' . shift . '" .') },
  'parsing RDF/XML' => sub { parse_string('rdfxml', rdfxml(shift)) },
  'parsing turtle as a stream' => sub {
    RDF::Redland::Parser->new('turtle')->
      parse_string_as_stream('<s> <p> "' . shift() . '" .', $base_uri)->
        current->object->literal_value;
  },
  'query' => sub {
    my $string=shift;
    my $model=new_model;
    # Only characters are certain to be right here
    my $characters=$string;
    utf8::decode($characters) if !utf8::is_utf8($string);
    utf8::upgrade($characters);
    $model->add($subject, $subject,
                RDF::Redland::LiteralNode->new($characters));
    my $results=RDF::Redland::Query->new(
      'SELECT ?o WHERE { ?s ?p ?o FILTER(?o = "' . $string . '") }')->
        execute($model);
    return $results->finished ? undef :
      $results->binding_value_by_name('o')->literal_value;
  },
);

my $flagged="caf\xe9";
utf8::upgrade($flagged);
# Each has a name, the string to use and the characters that it means
my @strings=(
  ['ASCII', 'cafe', 'cafe'],
  ['Latin-1 bytes', "caf\xe9", "caf\xe9"],
  ['longer Latin-1 bytes', "\xe9t\xe9 \xa0", "\xe9t\xe9 \xa0"],
  ['UTF-8 bytes', "caf\xc3\xa9", "caf\xe9"],
  ['UTF-8 bytes above Latin-1', "\xe2\x98\xba", "\x{263a}"],
  ['Latin-1 characters', $flagged, "caf\xe9"],
  ['characters above Latin-1', "caf\xe9 \x{263a}", "caf\xe9 \x{263a}"],
);

RDF::Redland::set_warning_handler(sub { 1 });
for my $case (@strings) {
  my($name,$string,$expected)=@$case;
  my $before=$string;
  for my $method (sort keys %methods) {
    my $value=eval { $methods{$method}->($string) };
    result(defined $value && $value eq $expected,
           "$method with $name gave " . show($value) . ", not " .
           show($expected) . " $@");
  }
  result($string eq $before && utf8::is_utf8($string) == utf8::is_utf8($before),
         "$name was changed to " . show($string));
}

# Characters that look like UTF-8 bytes are still characters
my $characters="\xc3\xa9";
utf8::upgrade($characters);
my $value=RDF::Redland::LiteralNode->new($characters)->literal_value;
result($value eq "\xc3\xa9", "characters like UTF-8 gave " . show($value));

# XML that names its encoding is parsed as bytes in that encoding
for my $case (['ISO-8859-1', "caf\xe9", "caf\xe9"],
              ['ISO-8859-1', "\xc3\xa9", "\xc3\xa9"],
              ['UTF-8', "caf\xc3\xa9", "caf\xe9"],
              ['UTF-8', "caf\x{263a}", "caf\x{263a}"]) {
  my($encoding,$string,$expected)=@$case;
  my $value=eval {
    parse_string('rdfxml', qq{<?xml version="1.0" encoding="$encoding"?>\n} .
                 rdfxml($string));
  };
  result(defined $value && $value eq $expected,
         "XML in $encoding gave " . show($value) . ", not " .
         show($expected) . " $@");
}

# What methods return can be given back
my $node=RDF::Redland::LiteralNode->new("caf\xe9");
my $latin1=$node->literal_value_as_latin1;
result(RDF::Redland::LiteralNode->new($latin1)->equals($node),
       "Latin-1 value " . show($latin1) . " did not make the same node");
my $model=new_model;
$model->add($subject, $subject, $node);
$value=parse_string('turtle', $model->to_string(undef, 'turtle'));
result($value eq "caf\xe9",
       "parsing the string form of a model gave " . show($value));

print "1..$test\n";

exit 0;
