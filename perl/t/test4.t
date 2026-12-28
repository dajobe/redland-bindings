# -*- Mode: Perl -*-
#
# test4.t - Redland perl test 4 - objects that still exist at perl exit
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

# What is tested happens when perl exits, so this program runs itself
# with the name of a test as the argument and checks the exit status.
my $child=shift;

if(defined $child) {
  require RDF::Redland;

  if($child eq 'world') {
    # A second world as well as $RDF::Redland::World
    $main::world=RDF::Redland::World->new;
  } else {
    &hold_objects(@ARGV);
  }
  exit 0;
}


$|=1;
print "1..3\n";

my $test=1;

# Run this program with the arguments and return the exit status
sub run_child (@) {
  return system($^X, (map { "-I$_" } @INC), $0, @_);
}

my $status=run_child('world');
warn "exit with a second world failed with status $status\n" if $status;
print $status ? "not ok $test\n" : "ok $test\n";
$test++;

# The order that perl destroys objects in depends on where they are in
# memory, so try several arrangements.
my $file='test4-store.rdf';
my(@failed, @lost);
for my $seed (1..40) {
  open(FILE, ">$file") or die "cannot write to $file - $!\n";
  print FILE qq{<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"/>\n};
  close(FILE);

  push(@failed, $seed) if run_child('hold', $seed, $file);

  open(FILE, "<$file") or die "cannot read $file - $!\n";
  push(@lost, $seed) unless grep(/saved value/, <FILE>);
  close(FILE);
}
unlink($file, "$file~");

warn "exit while holding objects failed for seeds @failed\n" if @failed;
print @failed ? "not ok $test\n" : "ok $test\n";
$test++;

warn "storage was not saved at exit for seeds @lost\n" if @lost;
print @lost ? "not ok $test\n" : "ok $test\n";
$test++;

exit 0;


# Leave objects of all classes in a package variable, using a storage that
# writes FILE when it is closed.  SEED chooses the arrangement in memory.
sub hold_objects ($$) {
  my($seed,$file)=@_;
  srand($seed);
  my @junk=map { [ $_ ] } 1..int(rand(600));
  @junk=grep { rand() < 0.5 } @junk;

  my $storage=RDF::Redland::Storage->new('file', $file, '');
  my $model=RDF::Redland::Model->new($storage, '');
  my $uri=RDF::Redland::URI->new('http://example.org/');
  my $node=RDF::Redland::URINode->new('http://example.org/a#b');
  my $literal=RDF::Redland::LiteralNode->new('saved value');
  my $statement=RDF::Redland::Statement->new($node, $node, $literal);
  $model->add_statement($statement);

  my $parser=RDF::Redland::Parser->new('ntriples');
  my $query=RDF::Redland::Query->new('SELECT ?s ?p ?o WHERE { ?s ?p ?o }');
  my $construct=RDF::Redland::Query->new('CONSTRUCT { ?s ?p ?o } WHERE { ?s ?p ?o }');
  my $graph=$construct->execute($model);

  # A second model on the storage, which is closed once for both of them
  my $other=RDF::Redland::Model->new($storage, '');

  my @objects=($storage, $model, $other, $other->as_stream,
    $uri, $node, $literal, $statement,
    $parser, $query, $construct, $graph, $graph->as_stream,
    $parser->parse_string_as_stream("<http://example.org/a> <http://example.org/b> \"c\" .\n", $uri),
    $model->as_stream, $model->targets_iterator($node, $node),
    $query->execute($model), RDF::Redland::Serializer->new('ntriples'));

  while(@objects) {
    push(@main::keep, splice(@objects, int(rand(@objects)), 1));
  }
}
