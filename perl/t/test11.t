# -*- Mode: Perl -*-
#
# test11.t - Redland perl test 11 - message handlers given to one call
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

my $test=0;

sub result ($$) {
  my($ok,$message)=@_;
  warn "$message\n" if !$ok;
  $test++;
  print $ok ? "ok $test\n" : "not ok $test\n";
}

my $base_uri=RDF::Redland::URI->new('http://example.org/');
my $storage=RDF::Redland::Storage->new('memory', '', '');
my $model=RDF::Redland::Model->new($storage, '');

# An undeclared prefix is an error
my $broken="<s> bad:p 1 .\n";

my $file=File::Temp->new(SUFFIX => '.ttl');
print $file $broken;
close($file);
my $file_uri=RDF::Redland::URI->new('file:' . $file->filename);

# Each method that takes a handler
my %methods=(
  parse_into_model => sub {
    RDF::Redland::Parser->new('turtle')->
      parse_into_model($file_uri, $base_uri, $model, shift);
  },
  parse_string_into_model => sub {
    RDF::Redland::Parser->new('turtle')->
      parse_string_into_model($broken, $base_uri, $model, shift);
  },
  load => sub { $model->load($file_uri, 'turtle', undef, undef, shift) },
);

for my $name (sort keys %methods) {
  my $method=$methods{$name};

  for my $dies (0, 1) {
    my $calls=0;
    my $handler=sub { $calls++; die "handler died\n" if $dies; 1 };
    my $what="$name with a handler that " . ($dies ? 'dies' : 'returns');

    # with no other handler
    RDF::Redland::reset_log_handler();
    eval { $method->($handler) };
    result($calls && $@ eq ($dies ? "handler died\n" : ''),
           "$what called it $calls times and gave error '$@'");
    $calls=0;
    eval { $method->() };
    result(!$calls && $@ =~ /^Redland error: /,
           "after $what, the next call used it $calls times and gave '$@'");

    # with a handler for all calls
    my $global_calls=0;
    RDF::Redland::set_log_handler(sub { $global_calls++; 1 });
    $calls=0;
    eval { $method->($handler) };
    result($calls && !$global_calls,
           "$what called it $calls times and the other $global_calls times");
    $calls=0;
    eval { $method->() };
    result(!$calls && $global_calls,
           "after $what, the next call used it $calls times " .
           "and the other $global_calls times");
  }
}

# A handler for all calls can still replace itself
my $replacement_calls=0;
RDF::Redland::set_log_handler(sub {
  RDF::Redland::set_log_handler(sub { $replacement_calls++; 1 });
  1;
});
eval { $methods{parse_string_into_model}->() for 1..2 };
result($replacement_calls, "a handler could not set another handler");

print "1..$test\n";

exit 0;
