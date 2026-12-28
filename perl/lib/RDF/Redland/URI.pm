# -*- Mode: Perl -*-
#
# URI.pm - Redland Perl RDF URI module
#
# Copyright (C) 2000-2005 David Beckett - http://www.dajobe.org/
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
#

package RDF::Redland::URI;

use strict;
use Encode;

=pod

=head1 NAME

RDF::Redland::URI - Redland RDF URI Class

=head1 SYNOPSIS

  use RDF::Redland;

  my $uri=new RDF::Redland::URI("http://example.com/");

  my $uri2=RDF::Redland::URI->new_from_uri($uri);

  print $uri2->as_string,"\n";

=head1 DESCRIPTION

Represents a URI as a mostly-opaque object for identifying things
in the RDF world.  The URIs are also used for identifying features
for the RDF::Redland::Parser and RDF::Redland::Serializer classes.

=cut

######################################################################

=pod

=head1 CONSTRUCTORS

=over

=item new STRING | URI

Create a new RDF::Redland::URI object from a URI string or a perl URI
object, or copy an existing RDF::Redland::URI.

=cut

sub new ($$) {
  my($proto,$arg)=@_;
  my $class = ref($proto) || $proto;
  my $self  = {};

  if(my $arg_class=ref($arg)) {
    if(UNIVERSAL::isa($arg, 'RDF::Redland::URI')) {
      return $arg->clone;
    } elsif (&_is_perl_uri($arg)) {
      $arg=$arg->as_string;
    } else {
      die "RDF::Redland::URI::new - Cannot make a URI from an object of class $arg_class\n";
    }
  }
  
  $self->{URI}=&RDF::Redland::CORE::librdf_new_uri($RDF::Redland::World->{WORLD},&RDF::Redland::_utf8_string($arg));
  return undef if !$self->{URI};

  bless ($self, $class);
  return $self;
}

=item clone URI

Copy a RDF::Redland::URI

=cut

sub clone ($) {
  my($uri)=@_;
  my $class = ref($uri);
  my $self  = {};

  if(!$class || $class ne 'RDF::Redland::URI') {
    die "RDF::Redland::URI::clone - Cannot copy a URI object not of class RDF::Redland::URI\n";
  }

  $self->{URI}=&RDF::Redland::CORE::librdf_new_uri_from_uri($uri->{URI});
  return undef if !$self->{URI};

  bless ($self, $class);
  return $self;
}


sub new_from_uri ($$) {
  my($proto,$uri)=@_;
  return $uri->clone;
}


# Return true if the argument is an object of one of the perl URI classes.
# URI::URL and URI::WithBase objects hold a URI object but are not one.
sub _is_perl_uri ($) {
  my $arg=shift;
  return UNIVERSAL::isa($arg, 'URI') || UNIVERSAL::isa($arg, 'URI::WithBase') ||
         UNIVERSAL::isa($arg, 'URI::URL');
}


# Get a RDF::Redland::URI for an argument of a method, which can also be a
# string or a perl URI object.  Returns undef if there is none.
sub _argument ($) {
  my $arg=shift;
  return undef if !$arg;
  return $arg if UNIVERSAL::isa($arg, 'RDF::Redland::URI');

  my $method=(caller(1))[3];
  die "$method - Cannot make a URI from an object of class ".ref($arg)."\n"
    if ref($arg) && !&_is_perl_uri($arg);
  my $uri=RDF::Redland::URI->new($arg);
  die "$method - Cannot make a URI from the string '$arg'\n" if !$uri;
  return $uri;
}


# internal constructor to build an object from a URI owned by another
# librdf object, such as a node or a parser, that may be freed first.
# It always makes a new Redland URI
sub _new_from_object ($$) {
  my($proto,$object)=@_;
  my $class = ref($proto) || $proto;
  my $self  = {};

  warn "RDF::Redland::URI->_new_from_object from object $object\n" if $RDF::Redland::Debug;

  $self->{URI}=&RDF::Redland::CORE::librdf_new_uri_from_uri($object);
  return undef if !$self->{URI};

  bless ($self, $class);
  return $self;
}

=pod

=back

=cut

sub DESTROY ($) {
  my $self=shift;
  warn "RDF::Redland::URI DESTROY\n" if $RDF::Redland::Debug;
  if(&RDF::Redland::_pointer_address($self->{URI})) {
    &RDF::Redland::CORE::librdf_free_uri($self->{URI});
  }
}

=head1 METHODS

=over

=item as_string

Return the URI as a string of perl characters.

=cut

sub as_string ($) {
  return decode_utf8(&RDF::Redland::CORE::librdf_uri_to_string(shift->{URI}));
}

=item equals URI

Return non zero if this uri is equal to URI

=cut

sub equals ($$) {
  my($self,$uri)=@_;
  $uri=&RDF::Redland::URI::_argument($uri);
  &RDF::Redland::CORE::librdf_uri_equals($self->{URI}, $uri->{URI});
}

=pod

=back

=head1 OLD METHODS

=over

=item new_from_uri URI

Create a new RDF::Redland::URI object from RDF::Redland::URI I<URI>
(copy constructor).  Instead use:

  $u=$uri->clone

=back

=head1 SEE ALSO

L<RDF::Redland::Parser>

=head1 AUTHOR

Dave Beckett - http://www.dajobe.org/

=cut

1;
