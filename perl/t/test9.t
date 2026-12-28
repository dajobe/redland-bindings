# -*- Mode: Perl -*-
#
# test9.t - Redland perl test 9 - growth of the process size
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

# Get the memory used by this process in kilobytes or undef if not known
sub process_size () {
  # valgrind does not give back freed memory straight away
  return undef if ($ENV{LD_PRELOAD} || '') =~ /vgpreload/;
  open(STATUS, '</proc/self/status') or return undef;
  my($size)=map { /^VmRSS:\s*(\d+) kB/ ? $1 : () } <STATUS>;
  close(STATUS);
  return $size;
}

my $uri=RDF::Redland::URI->new('http://example.org/');
my $node=RDF::Redland::URINode->new($uri);
my $statement=RDF::Redland::Statement->new($node, $node, $node);
my $storage=RDF::Redland::Storage->new('memory', '', '');
my $model=RDF::Redland::Model->new($storage, '');

# The default message handler dies with an error message that has this in
my $bad='bad' x 500;
my $missing=RDF::Redland::URI->new('file:/nonexistent/test9.rdf');

# Each has a name, how many times to do it and what to do.  The counts
# make the leaks that these had grow the process several times the limit.
my $limit=2048;
my @cases=(
  ['making nodes', 40000,
   sub { RDF::Redland::URINode->new('http://example.org/') }],
  ['making URIs', 40000,
   sub { RDF::Redland::URI->new('http://example.org/') }],
  ['making statements', 40000, sub { RDF::Redland::Statement->new }],
  ['getting the URI of a node', 40000, sub { $node->uri }],
  ['getting the object of a statement', 40000, sub { $statement->object }],
  ['dying while making statements', 4000,
   sub {
     my $long=RDF::Redland::LiteralNode->new('x' x 2000);
     eval { RDF::Redland::Statement->new($long, $node, []) };
   }],
  ['dying in a message handler while parsing', 4000,
   sub {
     my $parser=RDF::Redland::Parser->new('turtle');
     eval { $parser->parse_string_into_model("$bad:a $bad:b 1 .", $uri, $model) };
   }],
  ['dying in a message handler while making a stream', 4000,
   sub {
     my $parser=RDF::Redland::Parser->new('turtle');
     eval { $parser->parse_string_as_stream("$bad:a $bad:b 1 .", $uri) };
   }],
  ['dying in a message handler while querying', 4000,
   sub {
     my $query=RDF::Redland::Query->new("SELECT ?s WHERE { ?s $bad:p ?o }");
     eval { $query->execute($model) };
   }],
  ['dying in a message handler while loading', 1000,
   sub { eval { $model->load($missing) } }],
);

$|=1;
print "1..", scalar(@cases), "\n";

my $test=1;
for my $case (@cases) {
  my($name,$count,$sub)=@$case;

  # Allow for what is allocated once and then used again
  $sub->() for 1..$count/10;
  my $before=process_size();
  if(!$before) {
    print "ok $test # skip cannot find the process size\n";
    $test++;
    next;
  }
  $sub->() for 1..$count;
  my $growth=process_size() - $before;

  my $ok=($growth < $limit);
  warn "$name $count times used $growth KB more memory\n" if !$ok;
  print $ok ? "ok $test\n" : "not ok $test\n";
  $test++;
}

exit 0;
