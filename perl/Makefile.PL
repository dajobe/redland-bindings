#!/usr/local/bin/perl
#
# Makefile.PL - Makefile for Perl 5 interface to Redland
#
# Copyright (C) 2000-2011 David Beckett - http://www.dajobe.org/
# Copyright (C) 2000-2005 University of Bristol - http://www.bristol.ac.uk/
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
use ExtUtils::MakeMaker;

# This is used in two ways:
#
# 1. By the Makefile in this directory, when building all of the Redland
#    language bindings.  That sets the REDLAND_PERL_ variables below.
#
# 2. By itself, in the package for CPAN that 'make cpan-dist' makes.

# The oldest version of the Redland library that the generated C code can
# be compiled with.  'make cpan-dist' sets this in the package.
my $min_redland_version='1.0.15';

my $pkg_config=$ENV{PKG_CONFIG} || 'pkg-config';

my $redland_config = "$pkg_config redland";

# CPAN testers need this to exit with success and no Makefile when
# something other than a perl module is missing
if(system("$redland_config --atleast-version=$min_redland_version") != 0) {
  warn <<"EOT";
The Redland RDF library version $min_redland_version or newer was not found with '$redland_config'.
Install it with its development files, such as the package librdf0-dev or
redland-devel, or from https://librdf.org/
If it is installed, set PKG_CONFIG_PATH to the directory with redland.pc
EOT
  exit 0;
}

our $CORE_PACKAGE="CORE";

my $redland_cflags=$ENV{REDLAND_PERL_CFLAGS};
if(!defined $redland_cflags) {
  $redland_cflags = `$redland_config --cflags`;
  chomp $redland_cflags;
  # The generated C code includes these files
  $redland_cflags .= " -I. -DREDLAND_PRE_I -DREDLAND_POST_I -DREDLAND_DECL_I -DREDLAND_TYPES_I";
}

my $redland_ldflags=$ENV{REDLAND_PERL_LDFLAGS};
if(!defined $redland_ldflags) {
  $redland_ldflags = `$redland_config --libs`;
  chomp $redland_ldflags;
}

my @version=defined $ENV{REDLAND_PERL_VERSION} ?
  ('VERSION'      => $ENV{REDLAND_PERL_VERSION}) :
  ('VERSION_FROM' => 'lib/RDF/Redland.pm');

# Only set when the C code has to be generated again for a newer library
my $swig=$ENV{REDLAND_PERL_SWIG};

sub MY::postamble {
  return '' if !$swig;
  return <<"EOT";
${CORE_PACKAGE}_wrap.c: $swig
	\$(MAKE) ${CORE_PACKAGE}_wrap.c
EOT
}

# I'm forced to do this since BASEEXT is defined in a non-overridable method.
push(@ExtUtils::MakeMaker::Overridable, "init_main");

# Ensure that the dynamic module gets compiled as CORE not Redland
sub MY::init_main {
  my($self)=@_;
  package MY; # so that "SUPER" works right
  $self->SUPER::init_main();

  # Perl 5.8 just made this harder
  if ($] < 5.008) {
    # OSX too
    if ($^O eq 'darwin') {
      $self->{FULLEXT}.="/".$::CORE_PACKAGE;
    }
  } else {
    $self->{FULLEXT}.="/".$::CORE_PACKAGE;
  }
  $self->{BASEEXT}=$::CORE_PACKAGE;

  # Stop perl linking with anything in the destination dir, it might
  # be entirely the wrong library such as a previous version.
  $self->{LDFLAGS} =~ s/-L\S+//;
  $self->{LDDLFLAGS} =~ s/-L\S+//;
}


WriteMakefile(
    'DISTNAME'	=> "Redland",
    'NAME'	=> "RDF::Redland",
    'AUTHOR'    => 'Dave Beckett <dave@dajobe.org>',
    'ABSTRACT'  => "Redland RDF library",
    @version,
    'MIN_PERL_VERSION' => '5.007003',
    'LICENSE'   => 'lgpl_2_1',
    'CONFIGURE_REQUIRES' => { 'ExtUtils::MakeMaker' => '6.64' },
    'TEST_REQUIRES' => { 'File::Temp' => 0 },
    'PREREQ_PM' => { 'Encode' => 0 },

    'DEFINE'    => "-DHAVE_CONFIG_H $redland_cflags",
    'OBJECT'    => "${CORE_PACKAGE}_wrap.o",
    'dynamic_lib' => {'OTHERLDFLAGS' => "$redland_ldflags"},

    'PM' => { map { ("lib/RDF/$_", "\$(INST_LIBDIR)/$_") }
 qw(Redland.pm
Redland/Model.pm
Redland/RSS.pm
Redland/URI.pm
Redland/Iterator.pm
Redland/Storage.pm
Redland/Statement.pm
Redland/Stream.pm
Redland/Parser.pm
Redland/Query.pm
Redland/QueryResults.pm
Redland/Serializer.pm
Redland/CORE.pm
Redland/Node.pm
Redland/BlankNode.pm
Redland/URINode.pm
Redland/LiteralNode.pm
Redland/XMLLiteralNode.pm
)
      },


    'clean'     => { FILES => "test*.db" },
    # Only the full build can generate these files again
    (defined $ENV{REDLAND_PERL_VERSION} ?
      ('realclean' => { FILES => "${CORE_PACKAGE}_wrap.c lib/RDF/Redland/CORE.pm" }) : ()),

    # The other licenses in the comment at the top are added to LICENSE
    'META_MERGE' => {
      'meta-spec' => { version => 2 },
      'license' => [ qw(gpl_2 apache_2_0) ],
      'resources' => {
        'homepage' => 'https://librdf.org/',
        'bugtracker' => {
          'web' => 'https://github.com/dajobe/redland-bindings/issues',
        },
        'repository' => {
          'type' => 'git',
          'url' => 'https://github.com/dajobe/redland-bindings.git',
          'web' => 'https://github.com/dajobe/redland-bindings',
        },
      },
    },
);
