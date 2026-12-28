# -*- Mode: Perl -*-
#
# test10.t - Redland perl test 10 - message handlers that die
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
print "1..10\n";

my $test=1;

sub result ($$) {
  my($ok,$message)=@_;
  warn "$message\n" if !$ok;
  print $ok ? "ok $test\n" : "not ok $test\n";
  $test++;
}

my $uri=RDF::Redland::URI->new('http://example.org/');
my $storage=RDF::Redland::Storage->new('memory', '', '');
my $model=RDF::Redland::Model->new($storage, '');

sub parse ($;$) {
  my($string,$handler)=@_;
  return RDF::Redland::Parser->new('turtle')->
    parse_string_into_model($string, $uri, $model, $handler);
}

# This gives several error messages, of which this is in the first
my $broken="<s> <p> 1 .\n<s> bad:p 2 .\n";
my $first=qr/prefix in "bad:p" was not declared/;

# The default handler
eval { parse($broken) };
result($@ =~ /^Redland error: .*$first/, "default handler gave error '$@'");

# An error object is given to the caller as it is
my $error={ name => 'value' };
my $calls=0;
eval {
  parse($broken, sub { $calls++; die $error });
};
RDF::Redland::reset_log_handler();
result(ref $@ && $@ == $error, "handler died with a reference but gave '$@'");
result($calls == 1, "handler that died was called $calls times, not once");

# $SIG{__DIE__} sees the error once
my @died=();
{
  local $SIG{__DIE__}=sub { push(@died, @_) };
  eval { parse($broken) };
}
result(@died == 1 && $died[0] =~ $first, "die handler was called with '@died'");

# A warning can be an error too
RDF::Redland::set_log_handler(sub { die "level $_[1]\n" });
eval { RDF::Redland::Query->new('SELECT ?s WHERE { ?s ?p ?o }')->execute($model) };
result($@ eq "level 3\n", "handler that dies for a warning gave '$@'");
RDF::Redland::reset_log_handler();

# XML that is not well formed is a fatal error for the parser
RDF::Redland::set_warning_handler(sub { 1 });
my $parser=RDF::Redland::Parser->new('rdfxml');
eval { $parser->parse_string_into_model('<a><b></a>', $uri, $model) };
RDF::Redland::set_warning_handler(undef);
result($@ =~ /^Redland error: /, "fatal parser error gave '$@'");

# The parser can be used again
my $size=$model->size;
eval {
  $parser->parse_string_into_model(
    '<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#">' .
    '<rdf:Seq rdf:about="http://example.org/seq"/></rdf:RDF>', $uri, $model);
};
$size=$model->size - $size;
result(!$@ && $size == 1,
       "parsing after an error added $size statements and gave error '$@'");

# As a stream
my $stream=eval {
  RDF::Redland::Parser->new('turtle')->parse_string_as_stream($broken, $uri);
};
result(!$stream && $@ =~ $first, "parsing as a stream gave error '$@'");
undef $stream;

# Handlers that do not die are called for each message and leave $@ alone
$calls=0;
eval { die "before\n" };
parse($broken, sub { $calls++; eval { die "inside\n" }; 1 });
$error=$@;
result($calls > 1, "handler that returned was called $calls times");
result($error eq "before\n", "error after parsing is '$error', not before");

exit 0;
