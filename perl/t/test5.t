# -*- Mode: Perl -*-
#
# test5.t - Redland perl test 5 - several models on one storage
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

# Storages that need no files
my @storages=(['memory', '', ''],
              ['hashes', 'test5', "new='yes',hash-type='memory'"],
              ['trees', '', '']);
my $tests_per_storage=5;

$|=1;
print "1..", $tests_per_storage * @storages + 1, "\n";

my $test=1;

sub result ($$) {
  my($ok,$message)=@_;
  warn "$message\n" if !$ok;
  print $ok ? "ok $test\n" : "not ok $test\n";
  $test++;
}

my $subject=RDF::Redland::URINode->new('http://example.org/s');
my $predicate=RDF::Redland::URINode->new('http://example.org/p');

sub add_value ($$) {
  my($model,$value)=@_;
  my $statement=RDF::Redland::Statement->new($subject, $predicate,
    RDF::Redland::LiteralNode->new($value));
  $model->add_statement($statement);
}

sub count_stream ($) {
  my $stream=shift;
  my $count=0;
  while($stream && !$stream->end) {
    $count++ if $stream->current;
    $stream->next;
  }
  return $count;
}

sub count_statements ($) {
  return count_stream(shift->as_stream);
}

for my $args (@storages) {
  my $name=$args->[0];
  my $storage=RDF::Redland::Storage->new(@$args);
  if(!$storage) {
    for (1..$tests_per_storage) {
      print "ok $test # skip no $name storage\n";
      $test++;
    }
    next;
  }

  # Statements added through one model are in the other
  my $first=RDF::Redland::Model->new($storage, '');
  add_value($first, 'first');
  my $second=RDF::Redland::Model->new($storage, '');
  add_value($second, 'second');
  my @counts=(count_statements($first), count_statements($second));
  result("@counts" eq '2 2',
         "two models on $name storage have @counts statements, not 2 2");

  # One model does not close the storage for the other
  undef $first;
  add_value($second, 'third');
  my $count=count_statements($second);
  result($count == 3, "$name storage has $count statements, not 3, " .
                      "after the first of two models was destroyed");

  # The storage keeps its statements while it has no model
  undef $second;
  my $third=RDF::Redland::Model->new($storage, '');
  $count=$third ? count_statements($third) : 'no model and no';
  result($count eq '3', "$name storage has $count statements, not 3, " .
                        "in a model made after the others were destroyed");

  # A stream keeps the storage open
  my $stream=$third->as_stream;
  undef $third;
  undef $storage;
  $count=count_stream($stream);
  result($count == 3, "stream of $name storage has $count statements, " .
                      "not 3, after the model and storage were given up");
  undef $stream;

  # As does an iterator made from the second model
  $storage=RDF::Redland::Storage->new(@$args);
  $first=RDF::Redland::Model->new($storage, '');
  add_value($first, 'value');
  $second=RDF::Redland::Model->new($storage, '');
  my $iterator=$second->targets_iterator($subject, $predicate);
  undef $second;
  undef $first;
  undef $storage;
  $count=0;
  while($iterator && !$iterator->end) {
    $count++ if $iterator->current;
    $iterator->next;
  }
  result($count == 1, "iterator of $name storage has $count nodes, " .
                      "not 1, after the models and storage were given up");
}

# A copy of a model has a storage of its own, which it keeps open
my $storage=RDF::Redland::Storage->new('hashes', 'test5',
                                       "new='yes',hash-type='memory'");
my $model=RDF::Redland::Model->new($storage, '');
my $copy=RDF::Redland::Model->new_from_model($model);
add_value($copy, 'copy');
my $count=count_statements($model);
undef $model;
undef $storage;
$count.=' '.count_statements($copy);
result($count eq '0 1', "a model and its copy have $count statements, not 0 1");

exit 0;
