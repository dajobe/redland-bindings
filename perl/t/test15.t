# -*- Mode: Perl -*-
#
# test15.t - Redland perl test 15 - serialize.pl example program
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
print "1..4\n";

my $test=1;

sub result ($$) {
  my($ok,$message)=@_;
  warn "$message\n" if !$ok;
  print $ok ? "ok $test\n" : "not ok $test\n";
  $test++;
}

my $program='serialize.pl';
if(!-r $program) {
  # It is not in the source distribution
  print "ok $_ # skip no $program\n" for 1..4;
  exit 0;
}

# A resource with a type, a blank node and a literal that is not ASCII
my $rdf=q{<?xml version="1.0"?>
<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
         xmlns="http://purl.org/rss/1.0/">
  <channel rdf:about="http://example.org/news.rss">
    <title xml:lang="fr">Caf&#xe9; &amp; th&#xe9;</title>
    <items><rdf:Seq><rdf:li rdf:resource="http://example.org/1"/></rdf:Seq></items>
  </channel>
</rdf:RDF>
};
my $file=File::Temp->new(SUFFIX => '.rdf');
print $file $rdf;
close($file);

open(OUTPUT, '-|', $^X, (map { "-I$_" } @INC), $program,
     'file:' . $file->filename) or die "Cannot run $program - $!\n";
my $output=join('', <OUTPUT>);
close(OUTPUT);
result($? == 0, "$program exited with status $?");

# The first line is a message
$output =~ s/^URI .*\n//;

sub parse ($) {
  my $storage=RDF::Redland::Storage->new('memory', '', '');
  my $model=RDF::Redland::Model->new($storage, '');
  eval {
    RDF::Redland::Parser->new('rdfxml')->
      parse_string_into_model(shift, 'http://example.org/', $model);
  };
  warn "Parsing gave error $@" if $@;
  return $model;
}

my $expected=parse($rdf);
my $model=parse($output);
result($model->size == $expected->size,
       "output has " . $model->size . " statements not " . $expected->size);

my $type=$model->target(
  RDF::Redland::URINode->new('http://example.org/news.rss'),
  RDF::Redland::URINode->new('http://www.w3.org/1999/02/22-rdf-syntax-ns#type'));
result($type && $type->uri->as_string eq 'http://purl.org/rss/1.0/channel',
       "type is not in the output");
my $title=$model->target(
  RDF::Redland::URINode->new('http://example.org/news.rss'),
  RDF::Redland::URINode->new('http://purl.org/rss/1.0/title'));
result($title && $title->literal_value eq "Caf\x{e9} & th\x{e9}",
       "title is not in the output");

exit 0;
