# -*- Mode: Perl -*-
#
# test14.t - Redland perl test 14 - RSS class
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
use RDF::Redland::RSS;

$|=1;

my $test=0;

sub result ($$) {
  my($ok,$message)=@_;
  warn "$message\n" if !$ok;
  $test++;
  print $ok ? "ok $test\n" : "not ok $test\n";
}

my $prefixes=q{
@prefix rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#> .
@prefix dc: <http://purl.org/dc/elements/1.1/> .
@prefix rss: <http://purl.org/rss/1.0/> .
};

my $feed=$prefixes . q{
<news.rss> a rss:channel ;
  rss:title "News & views" ;
  rss:link "http://example.org/?a=1&b=2" ;
  rss:description "Some news" ;
  dc:date "2003-01-01" ;
  rss:image <image.png> ;
  rss:items [ a rdf:Seq ; rdf:_1 <item1> ; rdf:_2 <item2> ] ;
  rss:textinput <search?type=1&lang=en> .
<image.png> a rss:image ;
  rss:title "An image" ;
  rss:url "http://example.org/image.png" ;
  rss:link "http://example.org/" .
<item1> a rss:item ;
  rss:title "First \"item\"" ;
  rss:link "http://example.org/item1?x=1&y=2" ;
  rss:description "First description" ;
  dc:source "A source" ;
  dc:subject <subject?x=1&y=2> .
<item2> a rss:item ;
  rss:title "No link" .
<search?type=1&lang=en> a rss:textinput ;
  rss:title "Search" ;
  rss:description "Search the news" ;
  rss:name "q" ;
  rss:link "http://example.org/search" .
};

sub new_rss ($) {
  my $string=shift;
  my $storage=RDF::Redland::Storage->new('memory', '', '');
  my $model=RDF::Redland::Model->new($storage, '');
  RDF::Redland::Parser->new('turtle')->
    parse_string_into_model($string,
                            RDF::Redland::URI->new('http://example.org/'),
                            $model);
  return RDF::Redland::RSS->new_from_model($model);
}

my $rss=new_rss($feed);

# The image and textinput in both contexts
my $empty=new_rss($prefixes);
for my $case (['image', 'http://example.org/image.png'],
              ['textinput', 'http://example.org/search?type=1&lang=en']) {
  my($method,$uri)=@$case;
  my $scalar=$rss->$method;
  my $found=ref($scalar) ? $scalar->uri->as_string : $scalar;
  result($found eq $uri, "$method in scalar context gave $found, not $uri");
  my(@list)=$rss->$method;
  result(@list == 1 && $list[0]->uri->as_string eq $uri,
         "$method in list context gave '@list'");
  $scalar=$empty->$method;
  result(!defined $scalar, "missing $method in scalar context is not undef");
  @list=$empty->$method;
  result(!@list, "missing $method in list context gave '@list'");
}

# Copying a node
my($original)=$rss->channels;
my $copy=eval { $original->clone };
result(ref($copy) eq 'RDF::Redland::RSS::Node' && $copy->equals($original),
       "copying a RSS node failed $@");
undef $original;
my $title=eval { $copy->title->literal_value };
result(defined $title && $title eq 'News & views',
       "title of a copied RSS node was not found $@");

print "1..$test\n";

exit 0;
