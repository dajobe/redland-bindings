# -*- Mode: Perl -*-
#
# test17.t - Redland perl test 17 - module version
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

use strict;

use RDF::Redland;

print "1..2\n";

my $version=$RDF::Redland::VERSION;
print "not " unless defined $version && $version =~ /^\d+\.\d{6}$/;
print "ok 1\n";

# Tools such as those of CPAN and RPM read the version from the file
my $file=$INC{'RDF/Redland.pm'};
my $found;
open(my $fh, '<', $file) or die "Cannot open $file - $!\n";
while(<$fh>) {
  $found=$1, last if /^\$VERSION\s*=\s*'([\d.]+)';/;
}
close($fh);
print "not " unless defined $found && $found eq $version;
print "ok 2\n";

exit 0;
