# -*- Mode: Perl -*-
#
# test12.t - Redland perl test 12 - making and using nodes and URIs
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

# Check that running SUB returns the string EXPECTED or undef
sub returns ($$$) {
  my($name,$expected,$sub)=@_;
  my $value=eval { $sub->() };
  my $error=$@;
  my $ok=!$error && (defined $expected ?
                     defined $value && $value eq $expected : !defined $value);
  $_=defined $_ ? "'$_'" : 'undef' for $value, $expected;
  result($ok, "$name gave $value, not $expected $error");
}

# Strings that are false in perl are still literals
returns("node from '$_'", qq{"$_"},
        sub { RDF::Redland::Node->new($_)->as_string }) for '0', '', 'x';
returns('node from no argument', 1, sub { RDF::Redland::Node->new->is_blank });
returns('node from undef', 1,
        sub { RDF::Redland::Node->new(undef)->is_blank });
returns('node from URI string 0', '<0>',
        sub { RDF::Redland::Node->new_from_uri_string('0')->as_string });
returns('node from an empty URI string', 'died',
        sub { eval { RDF::Redland::Node->new_from_uri_string('') }; 'died' if $@ });

# Numbers can be used as strings
returns('node from 42', '"42"', sub { RDF::Redland::Node->new(42)->as_string });
returns('node from 0', '"0"', sub { RDF::Redland::Node->new(0)->as_string });
returns('literal node from -1.5', '"-1.5"',
        sub { RDF::Redland::LiteralNode->new(-1.5)->as_string });
returns('literal node from a number used as a string', '"7"', sub {
  my $number=7;
  my $string="$number";
  RDF::Redland::LiteralNode->new($number)->as_string;
});
returns('literal node from a reference', 'died', sub {
  eval { RDF::Redland::LiteralNode->new([]) };
  'died' if $@;
});

my $feature='http://feature.librdf.org/raptor-scanForRDF';
my $parser=RDF::Redland::Parser->new('rdfxml');
returns('setting a parser feature to 1', 0,
        sub { $parser->feature($feature, 1) });
returns('getting a parser feature', '1',
        sub { $parser->feature($feature)->literal_value });

{
  package TiedNumber;
  sub TIESCALAR { my $count=0; bless(\$count, shift) }
  sub FETCH { ++${$_[0]} }
}
tie(my $tied, 'TiedNumber');
returns('literal node from a tied number', '"1"',
        sub { RDF::Redland::LiteralNode->new($tied)->as_string });

my $uri_node=RDF::Redland::URINode->new('http://example.org/');
my $literal=RDF::Redland::LiteralNode->new('value');
my $blank=RDF::Redland::BlankNode->new('id');
returns('blank identifier of a blank node', 'id',
        sub { $blank->blank_identifier });
returns('blank identifier of a URI node', undef,
        sub { $uri_node->blank_identifier });
returns('blank identifier of a literal node', undef,
        sub { $literal->blank_identifier });

# Each node class makes nodes of that class, and so does copying them
my $xml=RDF::Redland::XMLLiteralNode->new('<a>b</a>');
for my $case (['URINode', $uri_node], ['LiteralNode', $literal],
              ['BlankNode', $blank], ['XMLLiteralNode', $xml],
              ['Node', RDF::Redland::Node->new('value')]) {
  my($name,$node)=@$case;
  my $class="RDF::Redland::$name";
  returns("class of a $name", $class, sub { ref($node) });
  returns("class of a cloned $name", $class, sub { ref($node->clone) });
  returns("class of a copied $name", $class,
          sub { ref(RDF::Redland::Node->new($node)) });
  returns("cloned $name", $node->as_string, sub { $node->clone->as_string });
}
returns('cloning a string as a node', 'died', sub {
  eval { RDF::Redland::Node::clone('string') };
  'died' if $@ =~ /Cannot copy a node/;
});

# The perl URI classes, which are not part of perl
my $string='http://example.org/perl';
for my $class ('URI', 'URI::URL') {
  my $perl_uri=eval "require $class; $class->new('$string')";
  my %cases=(
    'RDF::Redland::URI' =>
      [$string, sub { RDF::Redland::URI->new($perl_uri)->as_string }],
    'node' =>
      ["<$string>", sub { RDF::Redland::Node->new($perl_uri)->as_string }],
    'URI node' =>
      ["<$string>", sub { RDF::Redland::URINode->new($perl_uri)->as_string }],
    'datatype' =>
      [$string, sub {
         RDF::Redland::LiteralNode->new('1', $perl_uri)->
           literal_datatype->as_string }],
    'statement' =>
      ["<$string> <$string> <$string>", sub {
         RDF::Redland::Statement->new($perl_uri, $perl_uri, $perl_uri)->
           as_string }],
  );
  for my $name (sort keys %cases) {
    if($perl_uri) {
      returns("$name from a $class", $cases{$name}->[0], $cases{$name}->[1]);
    } else {
      $test++;
      print "ok $test # skip no $class module\n";
    }
  }
}

print "1..$test\n";

exit 0;
