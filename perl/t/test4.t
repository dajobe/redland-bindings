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
  }
  exit 0;
}


$|=1;
print "1..1\n";

my $test=1;

# Run this program with the arguments and return the exit status
sub run_child (@) {
  return system($^X, (map { "-I$_" } @INC), $0, @_);
}

my $status=run_child('world');
warn "exit with a second world failed with status $status\n" if $status;
print $status ? "not ok $test\n" : "ok $test\n";
$test++;

exit 0;
