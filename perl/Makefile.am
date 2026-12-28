# -*- Mode: Makefile -*-
#
# Makefile.am - automake file for Perl 5 interface to Redland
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

AM_CPPFLAGS=@CPPFLAGS@ @LIBRDF_CPPFLAGS@
AM_CFLAGS=@CFLAGS@ @LIBRDF_CPPFLAGS@ $(MEM)
AM_STANDARD_CFLAGS=@STANDARD_CFLAGS@ @LIBRDF_CPPFLAGS@ $(MEM)

AM_LDFLAGS=@LIBRDF_LDFLAGS@ $(MEM_LIBS)

REDLAND_SWIG=@REDLAND_SWIG@

PERL=@PERL@

PERL_REDLAND_PACKAGE=RDF::Redland
PERL_CORE_PACKAGE=CORE
PERL_FULL_CORE_PACKAGE="$(PERL_REDLAND_PACKAGE)::$(PERL_CORE_PACKAGE)"

PERL_MAKEFILE=Makefile.perl

SWIG_OUTPUTS=$(PERL_CORE_PACKAGE)_wrap.c \
	lib/RDF/Redland/$(PERL_CORE_PACKAGE).pm
PERL_CRUFT=pm_to_blib \
$(PERL_CORE_PACKAGE).bs $(PERL_CORE_PACKAGE)_wrap.o \
$(PERL_MAKEFILE).old


fakedir=$(prefix)
fake_DATA=build-perl-stamp

EXTRA_DIST= \
MANIFEST MANIFEST.SKIP Makefile.PL README example.pl \
rss-dump.pl \
redland-pre.i redland-post.i redland-decl.i redland-types.i $(SWIG_OUTPUTS)

SUBDIRS=lib t

CLEANFILES=*.db test-out.rdf core* $(PERL_CRUFT)
MAINTAINERCLEANFILES=$(SWIG_OUTPUTS)

MEM_LIBS=@MEM_LIBS@

$(perlshareRDFdir)/Redland.pm: build-perl


RUN=@REDLAND_RUN@

SWIG_OPTS=-I$(srcdir) -DREDLAND_PRE_I -DREDLAND_POST_I -DREDLAND_DECL_I -DREDLAND_TYPES_I

$(PERL_CORE_PACKAGE)_wrap.c: @REDLAND_SWIG_DEPS@ redland-pre.i redland-post.i redland-decl.i redland-types.i
	$(SWIG) -v -perl5 $(SWIG_OPTS) -module $(PERL_FULL_CORE_PACKAGE) -o $(PERL_CORE_PACKAGE)_wrap.c $(REDLAND_SWIG) && mv $(PERL_CORE_PACKAGE).pm lib/RDF/Redland/$(PERL_CORE_PACKAGE).pm

# swig writes both files, so run it again if only the module is missing.
# One rule for both files would run swig twice in a parallel make.
lib/RDF/Redland/$(PERL_CORE_PACKAGE).pm: $(PERL_CORE_PACKAGE)_wrap.c
	@if test ! -f $@ && test ! -f $(srcdir)/$@; then \
	  rm -f $(PERL_CORE_PACKAGE)_wrap.c; \
	  $(MAKE) $(PERL_CORE_PACKAGE)_wrap.c; \
	fi

# MakeMaker needs the sources in the current directory so when building
# elsewhere, link to those that were not generated here.
PERL_LINK_FILES=cd $(srcdir) && \
ls Makefile.PL MANIFEST README *.i *_wrap.c lib/RDF/Redland/*.pm t/*.t 2>/dev/null

$(PERL_MAKEFILE): $(srcdir)/Makefile.PL lib/RDF/Redland/$(PERL_CORE_PACKAGE).pm
	@if test "$(srcdir)" != .; then \
	  for file in `$(PERL_LINK_FILES)`; do \
	    test -r $$file || $(LN_S) $(abs_srcdir)/$$file $$file; \
	  done; \
	fi
	REDLAND_PERL_VERSION=$(VERSION) REDLAND_PERL_LDFLAGS="$(AM_LDFLAGS)" REDLAND_PERL_CFLAGS="$(AM_CPPFLAGS) $(SWIG_OPTS) $(CPPFLAGS) $(AM_STANDARD_CFLAGS)" REDLAND_PERL_SWIG="@REDLAND_SWIG_DEPS@" $(PERL) Makefile.PL MAKEFILE=$(PERL_MAKEFILE) $(PERL_MAKEMAKER_ARGS)

# MakeMaker adds the files listed in the .packlist under SITEARCHEXP to
# the one it installs.  Use the .packlist in the install directory so
# that it never lists files outside DESTDIR.
PERL_PACKLIST_ARGS=SITEARCHEXP='$$(DESTINSTALLSITEARCH)'

-perl install-perl: $(PERL_MAKEFILE)
	@target=`echo $@ | sed -e 's/-perl//'`; \
	echo $(MAKE) -f $(PERL_MAKEFILE) $(PERL_PACKLIST_ARGS) $$target; \
	$(MAKE) -f $(PERL_MAKEFILE) $(PERL_PACKLIST_ARGS) $$target

test-perl: $(PERL_MAKEFILE)
	$(RUN)$(MAKE) -f $(PERL_MAKEFILE) test

clean-perl realclean-perl:
	@target=`echo $@ | sed -e 's/-perl//'`; \
	if test -r $(PERL_MAKEFILE); then \
	  echo $(MAKE) -f $(PERL_MAKEFILE) $$target; \
	  $(MAKE) -f $(PERL_MAKEFILE) $$target; \
	fi

build-perl: -perl

build-perl-stamp: @REDLAND_SWIG_DEPS@ $(SWIG_OUTPUTS)
	$(MAKE) build-perl && touch build-perl-stamp

check-local: build-perl-stamp test-perl

# Make the package of only the Perl interface that is for CPAN, from the
# files in MANIFEST and these.  Like a release it has the generated C code,
# which needs a Redland library that is as new as the one it was made with.
CPAN_DIR=cpan-dist
CPAN_TOP_FILES=COPYING COPYING.LIB LICENSE-2.0.txt LICENSE.txt NEWS NOTICE

cpan-dist: $(SWIG_OUTPUTS) lib/RDF/Redland.pm
	cd $(top_builddir) && $(MAKE) $(AM_MAKEFLAGS) LICENSE.txt NEWS
	rm -rf $(CPAN_DIR)
	mkdir $(CPAN_DIR)
	set -e; \
	for file in `sed -e 's/[ 	].*//' $(srcdir)/MANIFEST` $(CPAN_TOP_FILES); do \
	  for dir in . $(srcdir) $(top_builddir) $(top_srcdir) none; do \
	    if test -f $$dir/$$file; then break; fi; \
	  done; \
	  if test $$dir = none; then \
	    echo "Cannot find $$file for the CPAN package" 1>&2; exit 1; \
	  fi; \
	  $(MKDIR_P) $(CPAN_DIR)/`dirname $$file`; \
	  cp $$dir/$$file $(CPAN_DIR)/$$file; \
	  chmod u+w $(CPAN_DIR)/$$file; \
	done; \
	for file in $(CPAN_TOP_FILES); do \
	  echo $$file >> $(CPAN_DIR)/MANIFEST; \
	done
	sed -e "s/^my .min_redland_version=.*/my \$$min_redland_version='@REDLAND_VERSION@';/" \
	  $(srcdir)/Makefile.PL > $(CPAN_DIR)/Makefile.PL
	cd $(CPAN_DIR) && $(PERL) Makefile.PL && $(MAKE) disttest && $(MAKE) dist
	mv $(CPAN_DIR)/Redland-*.tar.gz .
	rm -rf $(CPAN_DIR)
	@echo "Made the CPAN package `ls Redland-*.tar.gz`"

.PHONY: cpan-dist

# Perl make clean leaves the old makefile around
clean-local:
	rm -rf blib $(PERL_MAKEFILE) $(PERL_MAKEFILE).old build-perl-stamp \
	  MYMETA.json MYMETA.yml $(CPAN_DIR) Redland-*.tar.gz
	@if test "$(srcdir)" != .; then \
	  for file in `$(PERL_LINK_FILES)`; do \
	    if test -h $$file; then rm -f $$file; fi; \
	  done; \
	fi

# See this is the fake bit
install-fakeDATA: install-perl

# The MakeMaker uninstall target only prints a warning, so replace the
# command it runs to remove the files listed in the .packlist
uninstall-local:
	if test -r $(PERL_MAKEFILE); then \
	  $(MAKE) -f $(PERL_MAKEFILE) $(PERL_PACKLIST_ARGS) \
	    UNINSTALL="$(PERL) -MExtUtils::Install -e 'uninstall(shift,1) for grep { -f } @ARGV'" \
	    uninstall; \
	fi
