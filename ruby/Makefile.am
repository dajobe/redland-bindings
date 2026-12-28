# -*- Mode: Makefile -*-
#
# Makefile.am - automake file for Ruby interface to Redland
#
# Copyright (C) 2000-2012 David Beckett - http://www.dajobe.org/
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

RELEASE=@VERSION_RELEASE@

AM_CPPFLAGS=@CPPFLAGS@ @LIBRDF_CPPFLAGS@ @RUBY_INCLUDES@
AM_CFLAGS=@CFLAGS@ @LIBRDF_CPPFLAGS@ $(MEM)

AM_LDFLAGS=@LIBRDF_LDFLAGS@ $(MEM_LIBS)

RUBY=@RUBY@

RUBY_PACKAGE=@RUBY_PACKAGE@
RUBY_CFLAGS=@RUBY_CFLAGS@
RUBY_LDFLAGS=@RUBY_LDFLAGS@
RUBY_SO_SUFFIX=@RUBY_SO_SUFFIX@

SWIG_OUTPUTS=$(RUBY_PACKAGE)_wrap.c
SWIG_CRUFT=

RDOC_DIR=rdoc
RDOC_STAMP=rdoc-stamp

rubyarchinstalldir=@RUBY_ARCH_INSTALLDIR@
rubyarchinstall_DATA=$(RUBY_PACKAGE).$(RUBY_SO_SUFFIX)

EXTRA_DIST=\
example.rb test.rb \
redland-pre.i redland-types.i \
$(SWIG_OUTPUTS)

SUBDIRS=lib test

CLEANFILES=\
*.db test-out.rdf \
$(RUBY_PACKAGE)_wrap.o $(RUBY_PACKAGE)-stamp \
$(RUBY_PACKAGE).$(RUBY_SO_SUFFIX) $(RUBY_PACKAGE).bundle

MAINTAINERCLEANFILES=$(SWIG_OUTPUTS) $(SWIG_CRUFT) $(RDOC_DIR) $(RDOC_STAMP)

RUN=@REDLAND_RUN@

SWIG_OPTS=-I$(srcdir) -DREDLAND_PRE_I -DREDLAND_TYPES_I

$(RUBY_PACKAGE)_wrap.c: @REDLAND_SWIG_DEPS@ redland-pre.i redland-types.i
	$(SWIG) -v -ruby $(SWIG_OPTS) -module $(RUBY_PACKAGE) -o $@ @REDLAND_SWIG@

# -UHAVE_CONFIG_H to stop ruby trying to include config.h which won't exist
$(RUBY_PACKAGE)_wrap.o: $(RUBY_PACKAGE)_wrap.c
	$(CC) $(DEFS) $(SWIG_OPTS) -UHAVE_CONFIG_H $(DEFAULT_INCLUDES) $(INCLUDES) $(AM_CPPFLAGS) $(CPPFLAGS) $(AM_CFLAGS) $(STANDARD_CFLAGS) $(RUBY_CFLAGS) -fPIC -DPIC `test -f $(RUBY_PACKAGE)_wrap.c || echo '$(srcdir)/'`$(RUBY_PACKAGE)_wrap.c -c -o $@


$(RUBY_PACKAGE).$(RUBY_SO_SUFFIX): $(RUBY_PACKAGE)-stamp
$(RUBY_PACKAGE)-stamp: $(RUBY_PACKAGE)_wrap.o
	$(CC) $(STANDARD_CFLAGS) $(RUBY_PACKAGE)_wrap.o $(AM_LDFLAGS) $(LDFLAGS) $(RUBY_LDFLAGS) -o $(RUBY_PACKAGE).$(RUBY_SO_SUFFIX)
	touch $(RUBY_PACKAGE)-stamp

check-local: test-ruby

test-ruby: test-simple test-example

test-simple: $(RUBY_PACKAGE).$(RUBY_SO_SUFFIX) $(srcdir)/example.rb
	$(RUN)$(RUBY) -I. -I$(srcdir)/lib \
	  $(srcdir)/test.rb file:$(srcdir)/../data/dc.rdf raptor

test-example: $(RUBY_PACKAGE).$(RUBY_SO_SUFFIX) $(srcdir)/example.rb
	$(RUN)$(RUBY) -I. -I$(srcdir)/lib \
	  $(srcdir)/example.rb file:$(srcdir)/../data/dc.rdf raptor
	rm -f test-out.rdf

# The sources are UTF-8 whatever the locale is
# Some packaged versions of RDoc add js/jquery.js to the output, as a copy
# of or a link to a system file that may not be installed, although their
# pages do not load it.  It is removed so that it is not shipped.
docs: $(RDOC_STAMP)
$(RDOC_STAMP):
	mkdir -p $(RDOC_DIR); \
	outdir=`cd $(RDOC_DIR); pwd`; \
	rm -rf $$outdir; \
	cd $(srcdir)/lib; \
	RUBYOPT=-EUTF-8 $(RDOC) --quiet --fmt html --charset 'utf-8' --inline-source --op $$outdir --title "Redland Ruby API RDoc" --exclude convert_owl.rb --exclude constants.rb --exclude convertfoaf.rb --exclude Makefile
	@jquery=$(RDOC_DIR)/js/jquery.js; \
	if test -f $$jquery || test -h $$jquery; then \
	  if test -z "`find $(RDOC_DIR) -name '*.html' -exec grep -l 'jquery\.js' {} +`"; then \
	    echo "Removing jquery.js that no RDoc page uses"; \
	    rm -f $$jquery; \
	  fi; \
	fi
	touch $@

clean-local:
	rm -rf $(RDOC_DIR) $(RDOC_STAMP)
