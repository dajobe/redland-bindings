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

# Return a description of the first problem found that makes the string not
# well formed or undef if it is.
sub find_problem ($) {
  my $string=shift;
  my @open=();
  my $attribute=qr/\s+[\w:]+=(?:"[^"<>]*"|'[^'<>]*')/;

  while($string =~ s/<!--(.*?)-->//s) {
    return "comment '$1'" if $1 =~ /--/;
  }
  return "'$1'" if $string =~ /(&(?!(?:amp|lt|gt|quot|#160);).{0,20})/s;
  while($string =~ s/^[^<>]*(<[^>]*>)//s) {
    my $tag=$1;
    if($tag =~ m%^</(\w+)>$%) {
      my $name=pop(@open);
      return "$tag closes " . ($name || 'nothing') if !$name || $name ne $1;
    } elsif($tag =~ m%^<(\w+)$attribute*\s*(/?)>$%s) {
      push(@open, $1) if !$2;
    } else {
      return "tag $tag";
    }
  }
  return "text '$1'" if $string =~ /([<>].*)/s;
  return @open ? "no end of @open" : undef;
}

# Check that this finds the problems which the output used to have
for my $bad ('<a "b="0"></a>', '<a href=""b""></a>', '<a><b></a></b>',
             '<-- text -->', '<a href="?b=1&c=2"></a>', '<a>') {
  result(find_problem($bad), "no problem found in $bad");
}

my $incomplete=$feed;
$incomplete =~ s/  rss:url [^;]*;\n//;
$incomplete =~ s/  rss:name [^;]*;\n//;
$incomplete =~ s/<news.rss>/<news--1.rss>/;
$incomplete=new_rss($incomplete);
for my $case (['fragment', $rss], ['full document', $rss, full => 1],
              ['aligned box', $rss, align => 'left', full => 1],
              ['no margins', $rss, align => 'left', vspace => -1, hspace => -1],
              ['incomplete feed', $incomplete]) {
  my($name,$object,@options)=@$case;
  my $xhtml=$object->as_xhtml(@options);
  my $problem=!length($xhtml) ? 'no output' : find_problem($xhtml);
  result(!defined $problem, "$name is not well formed: " . ($problem || ''));
}

my $xhtml=$rss->as_xhtml(full => 1);
for my $expected ('<a href="http://example.org/"><img src="http://example.org/image.png" alt="An image"',
                  '<a href="http://example.org/item1?x=1&amp;y=2">First &quot;item&quot;</a>',
                  '<a href="http://example.org/subject?x=1&amp;y=2">http://example.org/subject?x=1&amp;y=2</a>',
                  '<form method="get" action="http://example.org/search?type=1&amp;lang=en">',
                  "\n</body>\n</html>\n") {
  result(index($xhtml, $expected) >= 0, "XHTML does not have $expected");
}

print "1..$test\n";

exit 0;
