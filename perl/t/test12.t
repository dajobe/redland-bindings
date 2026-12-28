# -*- Mode: Perl -*-
#
# test12.t - Redland perl test 12 - making and using nodes and URIs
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

$|=1;

my $test=0;

sub result ($$) {
  my($ok,$message)=@_;
  warn "$message\n" if !$ok;
  $test++;
  print $ok ? "ok $test\n" : "not ok $test\n";
}

# Check that running SUB returns the string EXPECTED or undef
sub returns ($$$) {
  my($name,$expected,$sub)=@_;
  my $value=eval { $sub->() };
  my $error=$@;
  my $ok=!$error && (defined $expected ?
                     defined $value && $value eq $expected : !defined $value);
  $_=defined $_ ? "'$_'" : 'undef' for $value, $expected;
  result($ok, "$name gave $value, not $expected $error");
}

# Strings that are false in perl are still literals
returns("node from '$_'", qq{"$_"},
        sub { RDF::Redland::Node->new($_)->as_string }) for '0', '', 'x';
returns('node from no argument', 1, sub { RDF::Redland::Node->new->is_blank });
returns('node from undef', 1,
        sub { RDF::Redland::Node->new(undef)->is_blank });
returns('node from URI string 0', '<0>',
        sub { RDF::Redland::Node->new_from_uri_string('0')->as_string });
returns('node from an empty URI string', 'died',
        sub { eval { RDF::Redland::Node->new_from_uri_string('') }; 'died' if $@ });

print "1..$test\n";

exit 0;
