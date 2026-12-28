# -*- Mode: Perl -*-
#
# test8.t - Redland perl test 8 - statement constructors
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
print "1..4\n";

my $test=1;

sub result ($$) {
  my($ok,$message)=@_;
  warn "$message\n" if !$ok;
  print $ok ? "ok $test\n" : "not ok $test\n";
  $test++;
}

my $statement=RDF::Redland::Statement->new(
  RDF::Redland::URINode->new('http://example.org/s'),
  RDF::Redland::URINode->new('http://example.org/p'),
  RDF::Redland::LiteralNode->new('value'));
my $string=$statement->as_string;

# This died
my $copy=eval { RDF::Redland::Statement->new($statement) };
result($copy && $copy->equals($statement),
       "copy of a statement failed or is not equal to it $@");

# The copy has its own nodes
if($copy) {
  $copy->object(RDF::Redland::LiteralNode->new('other'));
  result($statement->as_string eq $string,
         "changing a copy made the statement " . $statement->as_string);
  $copy=RDF::Redland::Statement->new($statement);
  undef $statement;
  result($copy->as_string eq $string,
         "copy of a destroyed statement is " . $copy->as_string);
} else {
  result(0, "no copy to change") for 1..2;
}

$copy=eval { RDF::Redland::Statement->new('not a statement') };
result(!defined $copy && $@ =~ /Cannot copy a statement/,
       "copying a string did not die as expected $@");

exit 0;
