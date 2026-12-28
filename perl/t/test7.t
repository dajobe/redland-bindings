# -*- Mode: Perl -*-
#
# test7.t - Redland perl test 7 - constructor arguments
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
print "1..5\n";

my $test=1;

sub result ($$) {
  my($ok,$message)=@_;
  warn "$message\n" if !$ok;
  print $ok ? "ok $test\n" : "not ok $test\n";
  $test++;
}

# These crashed perl
my $query=RDF::Redland::Query->new(undef);
result(!defined $query, "query with an undef query string was created");

$query=RDF::Redland::Query->new;
result(!defined $query, "query with no query string was created");

# Models made with a hash of options
for my $options ({ name => 'value', other => q{it's a \ value}, none => undef },
                 {}, undef) {
  my $storage=RDF::Redland::Storage->new('memory', '', '');
  my $model=eval { RDF::Redland::Model->new_with_options($storage, $options) };
  my $error=$@;
  $model->add(RDF::Redland::URINode->new('http://example.org/s'),
              RDF::Redland::URINode->new('http://example.org/p'),
              RDF::Redland::LiteralNode->new('value')) if $model;
  my $size=$model ? $model->size : "no model and no";
  result($size eq '1', "model with options has $size statements, not 1 $error");
}

exit 0;
