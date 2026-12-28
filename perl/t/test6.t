# -*- Mode: Perl -*-
#
# test6.t - Redland perl test 6 - URIs used after the object they came from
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
print "1..3\n";

my $test=1;

sub result ($$) {
  my($ok,$message)=@_;
  warn "$message\n" if !$ok;
  print $ok ? "ok $test\n" : "not ok $test\n";
  $test++;
}

# Check a URI after making others, to use any memory that was freed
sub check_uri ($$$) {
  my($name,$uri,$expected)=@_;
  my @others=map { RDF::Redland::URI->new("http://example.org/other$_") } 1..20;
  my $string=$uri ? $uri->as_string : undef;
  $string='undef' if !defined $string;
  result($string eq $expected, "$name is $string, not $expected");
}

my $node=RDF::Redland::URINode->new('http://example.org/node');
my $uri=$node->uri;
undef $node;
check_uri('URI of a destroyed node', $uri, 'http://example.org/node');

# The node is still usable after its URI is destroyed
$node=RDF::Redland::URINode->new('http://example.org/node2');
$uri=$node->uri;
undef $uri;
check_uri('URI of a node after another URI object of it was destroyed',
          $node->uri, 'http://example.org/node2');

my $storage=RDF::Redland::Storage->new('memory', '', '');
my $model=RDF::Redland::Model->new($storage, '');
my $parser=RDF::Redland::Parser->new('turtle');
$parser->parse_string_into_model(
  "\@prefix ex: <http://example.org/ns#> .\nex:a ex:b ex:c .\n",
  RDF::Redland::URI->new('http://example.org/'), $model);
my %namespaces=$parser->namespaces_seen;
undef $parser;
undef $model;
undef $storage;
check_uri('namespace URI of a destroyed parser', $namespaces{ex},
          'http://example.org/ns#');

exit 0;
