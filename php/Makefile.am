# -*- Mode: Makefile -*-
#
# Makefile.am - automake file for PHP interface to Redland
#
# Copyright (C) 2002-2012 David Beckett - http://www.dajobe.org/
# Copyright (C) 2002-2005 University of Bristol - http://www.bristol.ac.uk/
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

AM_CPPFLAGS=@CPPFLAGS@ @LIBRDF_CPPFLAGS@ @PHP_INCLUDES@ -DREDLAND_BINDINGS_VERSION=\"@VERSION@\"
AM_CFLAGS=@STANDARD_CFLAGS@ @LIBRDF_CPPFLAGS@ $(MEM)

AM_LDFLAGS=@LIBRDF_LDFLAGS@ $(MEM_LIBS)

PHP=@PHP@

PHP_PACKAGE=redland

PHP_CFLAGS=@PHP_CFLAGS@
PHP_LDFLAGS=@PHP_LDFLAGS@
PHP_SO_SUFFIX=@PHP_SO_SUFFIX@
PHP_SWIG=@PHP_SWIG@

SWIG_OUTPUTS=$(PHP_PACKAGE)_wrap.c php_$(PHP_PACKAGE).h
SWIG_CRUFT=$(PHP_PACKAGE).php

phpdir=@PHP_EXTENSION_DIR@
php_DATA=$(PHP_PACKAGE).$(PHP_SO_SUFFIX)

EXTRA_DIST=\
test.php example.php php.ini \
redland-decl.i redland-init.i redland-post.i redland-typemap.i \
$(SWIG_OUTPUTS)

CLEANFILES=\
*.db test-out.rdf \
$(PHP_PACKAGE)_wrap.o $(PHP_PACKAGE)-stamp \
$(PHP_PACKAGE).$(PHP_SO_SUFFIX) $(PHP_PACKAGE).bundle

MAINTAINERCLEANFILES=$(SWIG_OUTPUTS) $(SWIG_CRUFT)

RUN=@REDLAND_RUN@

SWIG_OPTS=-I$(srcdir) -DREDLAND_POST_I -DREDLAND_INIT_I -DREDLAND_DECL_I -DREDLAND_TYPEMAP_I

$(PHP_PACKAGE)_wrap.c: @REDLAND_SWIG_DEPS@ redland-decl.i redland-init.i redland-post.i redland-typemap.i
	$(SWIG) -v $(PHP_SWIG) $(SWIG_OPTS) -module $(PHP_PACKAGE) -o $@ @REDLAND_SWIG@
	rm -f $(PHP_PACKAGE).php

# swig writes both files, so run it again if only the header is missing
php_$(PHP_PACKAGE).h: $(PHP_PACKAGE)_wrap.c
	@if test ! -f $@ && test ! -f $(srcdir)/$@; then \
	  rm -f $(PHP_PACKAGE)_wrap.c; \
	  $(MAKE) $(PHP_PACKAGE)_wrap.c; \
	fi

# -UHAVE_CONFIG_H to stop PHP trying to include config.h which
# quite often just doesn't exist
#
# When building outside the source directory the wrapper may be in either
# place: generated here or, from a release, already in $(srcdir)
$(PHP_PACKAGE)_wrap.o: $(PHP_PACKAGE)_wrap.c
	$(CC) $(DEFS) $(PHP_CFLAGS) $(SWIG_OPTS) -UHAVE_CONFIG_H $(DEFAULT_INCLUDES) $(INCLUDES) $(AM_CPPFLAGS) $(CPPFLAGS) $(AM_CFLAGS) $(STANDARD_CFLAGS) -fPIC -DPIC `test -f $(PHP_PACKAGE)_wrap.c || echo '$(srcdir)/'`$(PHP_PACKAGE)_wrap.c -c -o $@

$(PHP_PACKAGE).$(PHP_SO_SUFFIX): $(PHP_PACKAGE)-stamp
$(PHP_PACKAGE)-stamp: $(PHP_PACKAGE)_wrap.o
	$(CC) $(STANDARD_CFLAGS) $(PHP_PACKAGE)_wrap.o $(AM_LDFLAGS) $(LDFLAGS) $(PHP_LDFLAGS) -o $(PHP_PACKAGE).$(PHP_SO_SUFFIX)
	touch $(PHP_PACKAGE)-stamp

check-local: test-php

# Make PHP run using the build directory (.) as the PHP extension dir
# to find redland.so (see php.ini for the configuration there)
# -c $(srcdir) is the only portable way to make it read php.ini
# from here rather than (also) reading some global php.ini.
# PHP_INI_SCAN_DIR= stops it reading the system directory of .ini files
# which load extensions that are not in the build directory.
#
# See the manual for the php command:
#  http://www.php.net/manual/en/features.commandline.php
#
# GLIBC_TUNABLES makes the GNU C library overwrite memory when it is freed
# so that using it afterwards fails.  It does not do that for memory in the
# tcache so that is turned off.  Other C libraries ignore this.
#
# 1.0.11.1: Added -d enable_dl=On because sometimes this test gives a warning"
test-php: $(PHP_PACKAGE).$(PHP_SO_SUFFIX) $(srcdir)/test.php
	PHP_INI_SCAN_DIR= \
	GLIBC_TUNABLES=glibc.malloc.perturb=165:glibc.malloc.tcache_count=0 \
	  $(RUN)$(PHP) -d enable_dl=On -c $(srcdir) $(srcdir)/test.php
