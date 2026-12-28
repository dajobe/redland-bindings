dnl -*- Mode: autoconf -*-
dnl
dnl configure.ac - top level autoconf file for Redland API bindings
dnl (Process this file with autoconf to produce a configure script.)
dnl
dnl Copyright (C) 2000-2011, David Beckett http://www.dajobe.org/
dnl Copyright (C) 2000-2005 Copyright (C) 2000-2005, University of Bristol, UK http://www.bristol.ac.uk/
dnl 
dnl This package is Free Software and part of Redland http://librdf.org/
dnl 
dnl It is licensed under the following three licenses as alternatives:
dnl   1. GNU Lesser General Public License (LGPL) V2.1 or any newer version
dnl   2. GNU General Public License (GPL) V2 or any newer version
dnl   3. Apache License, V2.0 or any newer version
dnl 
dnl You may not use this file except in compliance with at least one of
dnl the above three licenses.
dnl 
dnl See LICENSE.html or LICENSE.txt at the top of this package for the
dnl complete terms and further detail along with the license texts for
dnl the licenses in COPYING.LIB, COPYING and LICENSE-2.0.txt respectively.
dnl 
dnl 


AC_INIT([Redland librdf Language bindings],[1.0.17.2],[https://github.com/dajobe/redland-bindings/issues],[redland-bindings])
AC_PREREQ([2.62])
AC_CONFIG_SRCDIR(perl/example.pl)
AC_REVISION($Revision$)dnl
AC_CONFIG_HEADERS([bindings_config.h])
AC_CONFIG_AUX_DIR(build)
AC_CONFIG_MACRO_DIR(build)
AM_INIT_AUTOMAKE([1.11 check-news std-options -Wobsolete -Wportability -Wsyntax -Wunsupported])
AM_MAINTAINER_MODE

dnl 1.0.14 probably also works (Raptor and Rasqal dependencies the same)
MIN_REDLAND_VERSION=1.0.15

AC_CANONICAL_HOST

dnl Checks for programs.
AM_SANITY_CHECK
AC_PROG_CC
AM_PROG_CC_C_O
AC_PROG_INSTALL
AC_PROG_LN_S
AC_PROG_MAKE_SET

m4_undefine([AC_PROG_CXX])
m4_defun([AC_PROG_CXX],[])
m4_undefine([AC_PROG_F77])
m4_defun([AC_PROG_F77],[])
LT_INIT

# Find a tar command for 'make dist'
AC_CHECK_PROGS(TAR, gnutar gtar tar)

AC_CHECK_PROGS(LUA, lua)
AC_CHECK_PROGS(PYTHON, python python3)
AC_CHECK_PROGS(PERL, perl)
AC_CHECK_PROGS(PHP, php)
AC_CHECK_PROGS(RUBY, ruby)
AC_CHECK_PROGS(SWIG, swig)
AC_CHECK_PROGS(PKG_CONFIG, pkg-config)
if test "X$PKG_CONFIG" = X; then
  AC_MSG_ERROR(pkg-config was not found - it is needed to find Redland)
fi

dnl Programs that make the API pages and text files of a release.  The
dnl rules that run a missing one fail with its name.
AC_ARG_VAR(PANDOC, [pandoc command for making the text files of a release])
AC_ARG_VAR(POD2HTML, [pod2html command for making the Perl API pages of a release])
AC_ARG_VAR(RDOC, [rdoc command for making the Ruby API pages of a release])
AC_CHECK_PROGS(PANDOC, pandoc)
AC_CHECK_PROGS(POD2HTML, pod2html)
AC_CHECK_PROGS(RDOC, rdoc)
release_tools_missing=
if test "X$PANDOC" = X; then
  release_tools_missing="$release_tools_missing pandoc"
  PANDOC=pandoc
fi
if test "X$POD2HTML" = X; then
  release_tools_missing="$release_tools_missing pod2html"
  POD2HTML=pod2html
fi
if test "X$RDOC" = X; then
  release_tools_missing="$release_tools_missing rdoc"
  RDOC=rdoc
fi

dnl FIXME - require SWIG 2+ from next release
SWIG_MIN_VERSION=1.3.26
SWIG_RECOMMENDED_VERSION=2.0.0

swig_usable=no
AC_MSG_CHECKING(SWIG support)
if test "X$SWIG" != "X"; then
  SWIG_VERSION=`$SWIG -version 2>&1 |sed -ne 's/^SWIG Version //p'`
  SWIG_VERSION_DEC=`echo $SWIG_VERSION | $AWK -F. '{printf("%d\n", 10000*$1 + 100*$2 + $3)};'`

  SWIG_MIN_VERSION_DEC=`echo $SWIG_MIN_VERSION | $AWK -F. '{printf("%d\n", 10000*$1 + 100*$2 + $3)};'`
  SWIG_REC_VERSION_DEC=`echo $SWIG_RECOMMENDED_VERSION | $AWK -F. '{printf("%d\n", 10000*$1 + 100*$2 + $3)};'`

  if test $SWIG_VERSION_DEC -ge $SWIG_MIN_VERSION_DEC; then
    swig_usable=yes
    if test $SWIG_VERSION_DEC -ge $SWIG_REC_VERSION_DEC; then
      AC_MSG_RESULT($SWIG_VERSION - OK)
    else
      AC_MSG_RESULT($SWIG_VERSION - OK but $SWIG_RECOMMENDED_VERSION recommended)
      dnl FIXME
      AC_MSG_WARN(SWIG $SWIG_RECOMMENDED_VERSION will be REQUIRED from the next release)
    fi
  else
    AC_MSG_RESULT('$SWIG_VERSION' - too old to generate language interfaces)
    AC_MSG_WARN(Only pre-generated language interface files can be used)
    AC_MSG_WARN(If you want to change the interfaces you will need)
    AC_MSG_WARN(SWIG version $SWIG_MIN_VERSION from http://www.swig.org/)
  fi
else
  AC_MSG_RESULT(not present - using pre-generated interface files)
fi

AC_SUBST(SWIG_PYTHON_ARGS)


languages=
languages_available=


dnl Checks for languages

AC_ARG_WITH(lua, [  --with-lua(=LUA)      Enable the Lua interface], with_lua="$withval", with_lua="no")
AC_MSG_CHECKING(Enable LUA API)
if test "X$with_lua" != Xno ; then
  if test "X$with_lua" != Xyes; then
    LUA=$with_lua
  fi
  with_lua=yes
fi
AC_MSG_RESULT($with_lua)

AC_ARG_WITH(lua-install-dir, [  --with-lua-install-dir=DIR Set Lua module install directory (default 'auto')], lua_install_dir="$withval", lua_install_dir="auto")

LUA_VERSION=
LUA_CFLAGS=
LUA_LDFLAGS=
LUA_INSTALLDIR=
if test "X$with_lua" = Xyes; then
  AC_MSG_CHECKING(LUA Version)

  # The Lua command decides the version, such as 5.4.  A module only works
  # with the version of Lua that it was compiled for.
  lua_api_version=`$LUA -e "print(string.sub(_VERSION, 5))" 2>/dev/null`
  if test "X$lua_api_version" = X; then
    AC_MSG_RESULT(not found)
    AC_MSG_ERROR(Lua API enabled but no working Lua found - use --with-lua=LUA to set the command)
  fi

  # The pkg-config name differs between systems.  Prefer the name of the
  # command but the plain name lua can be a different version.
  LUA_PKGCONFIG=
  lua_api_version_nodot=`echo $lua_api_version | tr -d .`
  for lua_name in `basename $LUA` lua$lua_api_version lua-$lua_api_version lua$lua_api_version_nodot lua; do
    case `$PKG_CONFIG $lua_name --modversion 2>/dev/null` in
      $lua_api_version|$lua_api_version.*)
        LUA_PKGCONFIG=$lua_name
        break
        ;;
    esac
  done
  if test "X$LUA_PKGCONFIG" = X; then
    AC_MSG_RESULT(no development files for $LUA)
    AC_MSG_ERROR(Lua API enabled but pkg-config found no Lua $lua_api_version to match $LUA - install the development files or use --with-lua=LUA to set another command)
  fi

  LUA_VERSION=`$PKG_CONFIG $LUA_PKGCONFIG --modversion`
  LUA_CFLAGS=`$PKG_CONFIG $LUA_PKGCONFIG --cflags`
  LUA_LDFLAGS=`$PKG_CONFIG $LUA_PKGCONFIG --libs`
  AC_MSG_RESULT($LUA_VERSION from pkg-config $LUA_PKGCONFIG for $LUA)

  AC_MSG_CHECKING(Lua installation dir)
  if test "X$lua_install_dir" != "Xauto"; then
    LUA_INSTALLDIR=$lua_install_dir
    AC_MSG_RESULT($LUA_INSTALLDIR from user)
  else
    LUA_INSTALLDIR=`$PKG_CONFIG $LUA_PKGCONFIG --variable=INSTALL_CMOD`
    if test "X$LUA_INSTALLDIR" = X; then
      # Fedora does not set INSTALL_CMOD
      lua_libdir=`$PKG_CONFIG $LUA_PKGCONFIG --variable=libdir`
      if test "X$lua_libdir" = X; then
        AC_MSG_RESULT(unknown)
        AC_MSG_ERROR(pkg-config $LUA_PKGCONFIG does not say where Lua modules are installed - use --with-lua-install-dir=DIR to set the directory)
      fi
      LUA_INSTALLDIR=$lua_libdir/lua/$lua_api_version
    fi
    AC_MSG_RESULT($LUA_INSTALLDIR from pkg-config $LUA_PKGCONFIG)
  fi
fi
AC_SUBST(LUA_CFLAGS)
AC_SUBST(LUA_LDFLAGS)
AC_SUBST(LUA_INSTALLDIR)

if test "X$LUA_VERSION" != X; then
  languages_available="$languages_available lua($LUA_VERSION)"
  if test $with_lua = yes; then
    languages="$languages lua"
  fi
fi


# SWIG 4.1+ generates code for PHP 8 or newer with this option.  It is
# set without PHP too, since SWIG does not need PHP to generate the
# files that go in a release.
PHP_SWIG="-php7"

AC_ARG_WITH(php, [  --with-php(=PHP)        Enable the PHP interface], with_php="$withval", with_php="no")
AC_ARG_VAR(PHP_CONFIG, [php-config command of the PHP to build for])
AC_ARG_WITH(php-install-dir, [  --with-php-install-dir=DIR Set PHP extension install directory (default 'auto')], php_install_dir="$withval", php_install_dir="auto")

AC_MSG_CHECKING(Enable PHP API)
php_command=
if test "X$with_php" != Xno ; then
  if test "X$with_php" != Xyes; then
    PHP=$with_php
    php_command=$with_php
  fi
  with_php=yes
fi
AC_MSG_RESULT($with_php)

dnl The PHP settings come from php-config.  For --with-php=PHP look for
dnl the one that belongs to that command: beside it when it has a
dnl directory, and with its version suffix, as in php8.4 and php-config8.4
if test "X$PHP_CONFIG" = X; then
  php_config_names=php-config
  php_config_path=$PATH
  if test "X$php_command" != X; then
    php_suffix=`basename "$php_command" | sed -e 's/^php//'`
    if test "X$php_suffix" != X; then
      php_config_names="php-config$php_suffix php-config"
    fi
    case $php_command in
      */*)
        php_config_path=`AS_DIRNAME(["$php_command"])`$PATH_SEPARATOR$PATH
        ;;
    esac
  fi
  AC_PATH_PROGS(PHP_CONFIG, [$php_config_names], [], [$php_config_path])
fi

PHP_VERSION=
if test "X$PHP_CONFIG" != X; then
  PHP_VERSION=`$PHP_CONFIG --version 2>/dev/null`
fi
if test $with_php = yes && test "X$PHP_VERSION" = X; then
  AC_MSG_ERROR(PHP API enabled but no working php-config found - install the PHP development files or set PHP_CONFIG to the command)
fi

if test "X$PHP_VERSION" != X ; then
  languages_available="$languages_available php($PHP_VERSION)"
  if test $with_php = yes; then
    languages="$languages php"
  fi

  PHP_INCLUDES=`$PHP_CONFIG --includes`
  AC_MSG_CHECKING(PHP installation dir)
  if test "X$php_install_dir" != Xauto; then
    PHP_EXTENSION_DIR=$php_install_dir
    AC_MSG_RESULT($PHP_EXTENSION_DIR from user)
  else
    PHP_EXTENSION_DIR=`$PHP_CONFIG --extension-dir`
    AC_MSG_RESULT($PHP_EXTENSION_DIR from $PHP_CONFIG)
  fi

  # Configure these if PHP_SO_SUFFIX is missing
  if test "X$PHP_SO_SUFFIX" = "X"; then 
    # OSX/Darwin default is bundle
    if test `uname` = Darwin; then
      # FIXME - how to decide between bundle and dylib?
      php_linking=bundle
    else
      php_linking=so
    fi
    AC_ARG_WITH(php-linking, [  --with-php-linking=TYPE Set PHP module linking type (so, dylib, bundle)], php_linking="$withval")
    case $php_linking in
      so)
	PHP_LDFLAGS="-shared"
	PHP_CFLAGS=
	;;
      dylib)
	PHP_LDFLAGS="-flat_namespace -undefined suppress"
	PHP_CFLAGS="-fno-common"
	;;
      bundle)
	PHP_LDFLAGS="-bundle -flat_namespace -undefined suppress"
	PHP_CFLAGS="-fno-common"
	;;
      *)
	AC_MSG_ERROR(No such PHP linking type $php_linking)
	;;
    esac
    PHP_SO_SUFFIX=$php_linking
  fi
  AC_MSG_CHECKING(PHP Linking)
  AC_MSG_RESULT(compile '$PHP_CFLAGS' link '$PHP_LDFLAGS' suffix $PHP_SO_SUFFIX)

else
  # This allows 'make clean' in the php directory to work when
  # php isn't available
  PHP=:
  PHP_INCLUDES=
  PHP_EXTENSION_DIR=
  PHP_CFLAGS=
  PHP_LDFLAGS=
  PHP_SO_SUFFIX=
fi
AC_SUBST(PHP_INCLUDES)
AC_SUBST(PHP_EXTENSION_DIR)
AC_SUBST(PHP_CFLAGS)
AC_SUBST(PHP_LDFLAGS)
AC_SUBST(PHP_SO_SUFFIX)
AC_SUBST(PHP_SWIG)
AC_SUBST(PHP_VERSION)

if test $with_php = yes; then
  PHP_VERSION_MAJOR=`echo $PHP_VERSION | $AWK -F. '{printf("%d\n", $1)};'`
  if test $PHP_VERSION_MAJOR -lt 8; then
    AC_MSG_ERROR(PHP version $PHP_VERSION found. The PHP interface requires PHP 8.0.0 or newer)
  fi
  if test "X$SWIG" != X && test $SWIG_VERSION_DEC -lt 40100; then
    AC_MSG_WARN(SWIG $SWIG_VERSION found. Generating the PHP interface requires SWIG 4.1.0 or newer)
  fi

  dnl The module only loads into the PHP it was compiled for
  php_command_version=
  if test "X$PHP" = X; then
    AC_MSG_WARN(No php command was found so the PHP tests cannot run - use --with-php=PHP to set the command)
    PHP=php
  else
    php_command_version=`$PHP -r 'echo PHP_VERSION;' 2>/dev/null`
    if test "X$php_command_version" = X && test "X$php_command" != X; then
      AC_MSG_ERROR(PHP API enabled but $PHP does not run - use --with-php=PHP to set the command)
    fi
    if test "X$php_command_version" != "X$PHP_VERSION"; then
      AC_MSG_WARN($PHP_CONFIG is for PHP $PHP_VERSION but $PHP is PHP '$php_command_version' - set PHP_CONFIG to the php-config of $PHP)
    fi
  fi
fi


AC_ARG_WITH(perl, [  --with-perl(=PERL)      Enable the Perl interface], with_perl="$withval", with_perl="no")
AC_MSG_CHECKING(Enable Perl API)
if test "X$with_perl" != Xno ; then
  if test "X$with_perl" != Xyes; then
    PERL=$with_perl
  fi
  with_perl=yes
fi

dnl The Perl settings come from the command that --with-perl named
PERL_VERSION=
PERLINSTALLSITEARCH=none
PERLMAN3DIR=none
if test "X$PERL" != X; then
  PERL_VERSION=`$PERL -MConfig -e 'print $Config{version}' 2>/dev/null`
fi
if test "X$PERL_VERSION" != X; then
  PERLINSTALLSITEARCH=`$PERL -MConfig -e 'print $Config{installsitearch};'`
  PERLMAN3DIR=`$PERL -MConfig -e 'print $Config{man3dir};'`

  languages_available="$languages_available perl($PERL_VERSION)"
  if test $with_perl = yes; then
    languages="$languages perl"
  fi
fi
AC_MSG_RESULT($with_perl $PERL_VERSION)
if test $with_perl = yes && test "X$PERL_VERSION" = X; then
  AC_MSG_ERROR(Perl API enabled but no working Perl found - use --with-perl=PERL to set the command)
fi
dnl Version of the Perl modules as a number: 1.0.17.2 is 1.001702
PERL_MODULE_VERSION=`echo "$PACKAGE_VERSION" | $AWK -F. '{printf("%d.%02d%02d%02d\n", $1, $2, $3, $4)};'`
AC_SUBST(PERL_MODULE_VERSION)
AC_SUBST(PERL_VERSION)
AC_SUBST(PERLINSTALLSITEARCH)
AC_SUBST(PERLMAN3DIR)

AC_ARG_WITH(perl-makemaker-args, [  --with-perl-makemaker-args=ARGS Set args for Perl Makefile.PL invocation (default '')], perl_makemaker_args="$withval", perl_makemaker_args="")
PERL_MAKEMAKER_ARGS="$perl_makemaker_args"
AC_SUBST(PERL_MAKEMAKER_ARGS)


AC_ARG_WITH(python, [  --with-python(=PYTHON)  Enable the Python interface], with_python="$withval", with_python="no")

# envariable override --with-python-ldflags and --with-libext
AC_ARG_VAR(PYTHON_LDFLAGS, [Python shared library link lines])
AC_ARG_VAR(PYTHON_LIBEXT, [Python shared library file extension])
AC_ARG_VAR(PYTHON_INCLUDES, [Install location of python includes])
AC_ARG_VAR(PYTHON_LIB, [Install location of python libraries])

# Current versions of SWIG generate code that needs at least this version
PYTHON_MIN_VERSION=3.5

AC_MSG_CHECKING(Enable Python API)
if test "X$with_python" != Xno; then
  if test "X$with_python" != Xyes; then
    PYTHON=$with_python
  fi
  with_python=yes
fi

dnl need to change quotes to allow square brackets
changequote(<<, >>)dnl
PYTHON_VERSION=`$PYTHON -c 'import sys; print("%d.%d" % sys.version_info[:2])' 2>/dev/null`
changequote([, ])dnl
python_too_old=no
if test "X$PYTHON_VERSION" != X; then
  AS_VERSION_COMPARE([$PYTHON_VERSION], [$PYTHON_MIN_VERSION], [python_too_old=yes])
fi
if test "X$PYTHON_VERSION" != X && test $python_too_old = no; then
  languages_available="$languages_available python($PYTHON_VERSION)"
  if test $with_python = yes; then
    languages="$languages python"
  fi
fi
AC_MSG_RESULT($with_python $PYTHON_VERSION)
if test $with_python = yes && test "X$PYTHON_VERSION" = X; then
  AC_MSG_ERROR(Python API enabled but no working Python found - use --with-python=PYTHON to set the command)
fi
if test $with_python = yes && test $python_too_old = yes; then
  AC_MSG_ERROR(Python API needs Python $PYTHON_MIN_VERSION or newer but $PYTHON is version $PYTHON_VERSION - use --with-python=PYTHON to set the command)
fi
AC_SUBST(PYTHON_VERSION)

if test "X$PYTHON" != X; then

  if test "X$PYTHON_LDFLAGS" = X; then
    AC_ARG_WITH(python_ldflags, [  --with-python-ldflags(=FLAGS)  Set the Python linker flags], with_python_ldflags="$withval", with_python_ldflags="")
    if test "X$with_python_ldflags" != X; then
      PYTHON_LDFLAGS=$with_python_ldflags
    fi
  fi

  if test "X$PYTHON_LIBEXT" = X; then
    python_default_libext=`$PYTHON -c 'import sysconfig; print(sysconfig.get_config_var("EXT_SUFFIX") or ".so")'`
    AC_ARG_WITH(python-libext, [  --with-python-libext(=EXT) Python shared library file extension (default from Python)], with_python_libext="$withval", with_python_libext=$python_default_libext)
    if test "X$with_python_libext" != X; then
      PYTHON_LIBEXT=$with_python_libext
    fi
  fi

  AC_MSG_CHECKING(Python includes)
  python_prefix=`$PYTHON -c 'import sys; print(sys.prefix)' 2>/dev/null`
  python_exec_prefix=`$PYTHON -c "import sys; print(sys.exec_prefix)"`

  if test "X$PYTHON_INCLUDES" != X; then
    AC_MSG_RESULT(using user includes: $PYTHON_INCLUDES)
  else
    python_includes=`$PYTHON -c 'import sysconfig; print(sysconfig.get_config_var("INCLUDEPY"))'`
    PYTHON_INCLUDES="-I$python_includes"
    AC_MSG_RESULT($PYTHON_INCLUDES)
  fi

  AC_ARG_WITH(python-get-python-lib-args, [  --with-python-get-python-lib-args=ARGS Set args PLAT_SPECIFIC,STANDARD_LIB,PREFIX for finding the Python library directory (default '')], get_python_lib_args="$withval", get_python_lib_args="")

  AC_MSG_CHECKING(Python libs)
  if test "X$PYTHON_LIB" != X; then
    AC_MSG_RESULT(using user lib: $PYTHON_LIB)
  else
    # This takes the same arguments as the distutils.sysconfig function
    # that was removed in Python 3.12.  The default sysconfig scheme of
    # Debian and Fedora is for /usr/local so use the scheme for system
    # packages if there is one, unless in a virtual environment.
    python_lib_script='
import sys, sysconfig

def get_python_lib(plat_specific=0, standard_lib=0, prefix=None):
  name = (plat_specific and "plat" or "pure") + "lib"
  if standard_lib:
    name = (plat_specific and "plat" or "") + "stdlib"

  schemes = ()
  args = dict()
  if prefix and prefix != sys.prefix:
    schemes = ("posix_venv", "posix_prefix")
    bases = ("base", "platbase", "installed_base", "installed_platbase")
    args = dict(vars=dict((base, prefix) for base in bases))
  elif sys.prefix == getattr(sys, "base_prefix", sys.prefix):
    schemes = ("deb_system", "rpm_prefix")

  for scheme in schemes:
    if scheme in sysconfig.get_scheme_names():
      args.update(scheme=scheme)
      break
  return sysconfig.get_path(name, **args)
'
    PYTHON_LIB=`$PYTHON -c "$python_lib_script
print(get_python_lib($get_python_lib_args))"`
    AC_MSG_RESULT($PYTHON_LIB)
  fi

  AC_MSG_CHECKING(Python LDFLAGS)
  if test "X$PYTHON_LDFLAGS" != X; then
    AC_MSG_RESULT(using user ldflags: $PYTHON_LDFLAGS)
  else
    # Guess PYTHON_LDFLAGS if not passed in
    if test `uname` = Darwin; then
      # The Python that loads the module has the Python symbols, whether
      # it is a framework, whatever that is called, or not
      PYTHON_LDFLAGS="-bundle -undefined dynamic_lookup"
    else
      PYTHON_LDFLAGS="-shared"
    fi
    AC_MSG_RESULT(guessed flags: $PYTHON_LDFLAGS)
  fi

  AC_MSG_CHECKING(Python shared library file extension)
  AC_MSG_RESULT($PYTHON_LIBEXT)
else
  # This allows 'make clean' in the python directory to work when
  # python isn't available
  PYTHON=:
fi


AC_ARG_WITH(ruby, [  --with-ruby(=RUBY)      Enable the Ruby interface], with_ruby="$withval", with_ruby="no")
AC_MSG_CHECKING(Enable Ruby API)
if test "X$with_ruby" != Xno ; then
  if test "X$with_ruby" != Xyes; then
    RUBY=$with_ruby
  fi
  with_ruby=yes
fi

dnl The Ruby settings below come from the command that --with-ruby named
RUBY_VERSION=
if test "X$RUBY" != X; then
  RUBY_VERSION=`$RUBY -e 'print RUBY_VERSION' 2>/dev/null`
fi
AC_MSG_RESULT($with_ruby $RUBY_VERSION)
if test $with_ruby = yes && test "X$RUBY_VERSION" = X; then
  AC_MSG_ERROR(Ruby API enabled but no working Ruby found - use --with-ruby=RUBY to set the command)
fi
AC_SUBST(RUBY_VERSION)

AC_ARG_WITH(ruby-arch-install-dir-variable, [  --with-ruby-arch-install-dir-variable=NAME Set Ruby arch install directory config variable (default 'archdir', or 'sitearchdir' for the macOS system Ruby)], ruby_arch_install_dir_variable="$withval", ruby_arch_install_dir_variable="auto")

dnl Setting this overrides ruby-arch-install-dir-variable above
AC_ARG_WITH(ruby-arch-install-dir, [  --with-ruby-arch-install-dir=NAME Set Ruby install directory (default 'auto')], ruby_arch_install_dir="$withval", ruby_arch_install_dir="auto")

AC_ARG_WITH(ruby-install-dir-variable, [  --with-ruby-install-dir-variable=NAME Set Ruby install directory config variable (default 'rubylibdir', or 'sitelibdir' for the macOS system Ruby)], ruby_install_dir_variable="$withval", ruby_install_dir_variable="auto")

dnl Setting this overrides ruby-install-dir-variable above
AC_ARG_WITH(ruby-install-dir, [  --with-ruby-install-dir=NAME Set Ruby install directory (default 'auto')], ruby_install_dir="$withval", ruby_install_dir="auto")

RUBY_PACKAGE=redland
RUBY_CFLAGS=
RUBY_LDFLAGS=
RUBY_INCLUDES=
RUBY_SO_SUFFIX=
RUBY_INSTALLDIR=
RUBY_ARCH_INSTALLDIR=
if test "X$RUBY_VERSION" != X; then
  dnl need to change quotes to allow square brackets
  changequote(<<, >>)dnl
  # The directories of the Ruby that comes with macOS are protected, so
  # the default for it is the site directories
  if test "X$ruby_install_dir_variable" = Xauto; then
    ruby_install_dir_variable=rubylibdir
    case `$RUBY -rrbconfig -e "puts RbConfig::CONFIG['rubylibdir']"` in
      /System/*)
        ruby_install_dir_variable=sitelibdir
        ;;
    esac
  fi
  if test "X$ruby_arch_install_dir_variable" = Xauto; then
    ruby_arch_install_dir_variable=archdir
    case `$RUBY -rrbconfig -e "puts RbConfig::CONFIG['archdir']"` in
      /System/*)
        ruby_arch_install_dir_variable=sitearchdir
        ;;
    esac
  fi
  RUBY_ARCHDIR=`$RUBY -rrbconfig -e "print RbConfig::CONFIG['archdir']"`
  ruby_install_dir_config=`$RUBY -rrbconfig -e "puts RbConfig::CONFIG['$ruby_install_dir_variable']"`
  ruby_header_dir_config=`$RUBY -rrbconfig -e "puts RbConfig::CONFIG['rubyhdrdir']"`
  ruby_arch_config=`$RUBY -rrbconfig -e "puts RbConfig::CONFIG['arch']"`
  ruby_arch_header_dir_config=`$RUBY -rrbconfig -e "puts RbConfig::CONFIG['rubyarchhdrdir']"`
  ruby_arch_install_dir_config=`$RUBY -rrbconfig -e "puts RbConfig::CONFIG['$ruby_arch_install_dir_variable']"`
  librubyarg_shared=`$RUBY -rrbconfig -e "puts RbConfig::CONFIG['LIBRUBYARG_SHARED']"`
  changequote([, ])dnl

  AC_MSG_CHECKING(Ruby installation dir)
  if test "X$ruby_install_dir" != "Xauto"; then
    RUBY_INSTALLDIR=$ruby_install_dir
    AC_MSG_RESULT($RUBY_INSTALLDIR from user)
  else
    RUBY_INSTALLDIR=$ruby_install_dir_config
    AC_MSG_RESULT($RUBY_INSTALLDIR from RbConfig::CONFIG $ruby_install_dir_variable)
  fi

  AC_MSG_CHECKING(Ruby arch installation dir)
  if test "X$ruby_arch_install_dir" != "Xauto"; then
    RUBY_ARCH_INSTALLDIR=$ruby_arch_install_dir
    AC_MSG_RESULT($RUBY_ARCH_INSTALLDIR from user)
  else
    RUBY_ARCH_INSTALLDIR=$ruby_arch_install_dir_config
    AC_MSG_RESULT($RUBY_ARCH_INSTALLDIR from RbConfig::CONFIG $ruby_arch_install_dir_variable)
  fi

  AC_MSG_CHECKING(Ruby headers dir)
  if test "X$ruby_header_dir_config" != "Xnil" -a "X$ruby_header_dir_config" != "X"; then
    if test -r "$ruby_header_dir_config/ruby.h"; then
      if test -d "$ruby_arch_header_dir_config"; then
        RUBY_INCLUDES="$RUBY_INCLUDES -I$ruby_header_dir_config -I$ruby_arch_header_dir_config"
        AC_MSG_RESULT($RUBY_INCLUDES from RbConfig::CONFIG rubyhdrdir and rubyarchhdrdir)
      elif test -d "$ruby_header_dir_config/$ruby_arch_config"; then
        RUBY_INCLUDES="$RUBY_INCLUDES -I$ruby_header_dir_config -I$ruby_header_dir_config/$ruby_arch_config"
        AC_MSG_RESULT($RUBY_INCLUDES from RbConfig::CONFIG rubyhdrdir and arch)
      fi
    fi
  else
    if test -r "$RUBY_ARCHDIR/ruby.h"; then
      RUBY_INCLUDES="$RUBY_INCLUDES -I$RUBY_ARCHDIR"
      AC_MSG_RESULT($RUBY_INCLUDES from arch dir)
    fi
  fi
  if test "X$RUBY_INCLUDES" = X; then
    AC_MSG_RESULT(ruby.h not found)
    if test $with_ruby = yes; then
      AC_MSG_ERROR(Ruby API enabled but ruby.h was not found for $RUBY - install the Ruby development files)
    fi
  fi

  # The headers of Ruby 2.6 and older declare functions that take any
  # arguments with an empty list, which from C23 means no arguments.
  if test "X$RUBY_INCLUDES" != X; then
    m4_define([REDLAND_RUBY_METHOD_PROGRAM],
      [AC_LANG_PROGRAM([[#include <ruby.h>
static VALUE f(VALUE self) { return self; }]],
        [[rb_define_method(rb_cObject, "f", f, 0);]])])
    AC_MSG_CHECKING(whether the Ruby headers compile with the default C standard)
    save_CPPFLAGS="$CPPFLAGS"
    save_CFLAGS="$CFLAGS"
    CPPFLAGS="$CPPFLAGS $RUBY_INCLUDES"
    AC_COMPILE_IFELSE([REDLAND_RUBY_METHOD_PROGRAM],
      [AC_MSG_RESULT(yes)],
      [CFLAGS="$CFLAGS -std=gnu17"
       AC_COMPILE_IFELSE([REDLAND_RUBY_METHOD_PROGRAM],
         [AC_MSG_RESULT(no - using -std=gnu17)
          RUBY_CFLAGS="$RUBY_CFLAGS -std=gnu17"],
         [AC_MSG_RESULT(no)])])
    CPPFLAGS="$save_CPPFLAGS"
    CFLAGS="$save_CFLAGS"
  fi

  # OSX/Darwin default is bundle
  if test `uname` = Darwin; then
    # FIXME - how to decide between bundle and dylib?
    ruby_linking=bundle
  else
    ruby_linking=so
  fi
  AC_ARG_WITH(ruby-linking, [  --with-ruby-linking=TYPE Set Ruby module linking type (so, dylib, bundle)], ruby_linking="$withval")
  case $ruby_linking in
    so)
	RUBY_LDFLAGS="$RUBY_LDFLAGS -shared $librubyarg_shared"
	;;
    dylib)
	RUBY_LDFLAGS="$RUBY_LDFLAGS -flat_namespace -undefined suppress $librubyarg_shared"
	RUBY_CFLAGS="$RUBY_CFLAGS -fno-common"
	;;
    bundle)
	RUBY_LDFLAGS="$RUBY_LDFLAGS -bundle -undefined dynamic_lookup $librubyarg_shared"
	RUBY_CFLAGS="$RUBY_CFLAGS -fno-common"
	;;
    *)
	AC_MSG_ERROR(No such RUBY linking type $ruby_linking)
	;;
  esac
  RUBY_SO_SUFFIX=$ruby_linking
  AC_MSG_CHECKING(Ruby Linking)
  AC_MSG_RESULT(compile '$RUBY_CFLAGS' link '$RUBY_LDFLAGS' suffix $RUBY_SO_SUFFIX)

  languages_available="$languages_available ruby($RUBY_VERSION)"
  if test $with_ruby = yes; then
    languages="$languages ruby"
  fi
else
  # This allows 'make clean' in the ruby directory to work when
  # ruby isn't available
  RUBY=:
fi
AC_SUBST(RUBY_PACKAGE)
AC_SUBST(RUBY_CFLAGS)
AC_SUBST(RUBY_LDFLAGS)
AC_SUBST(RUBY_INCLUDES)
AC_SUBST(RUBY_SO_SUFFIX)
AC_SUBST(RUBY_INSTALLDIR)
AC_SUBST(RUBY_ARCH_INSTALLDIR)





AM_MISSING_PROG(ACLOCAL, aclocal, $missing_dir)
AM_MISSING_PROG(AUTOCONF, autoconf, $missing_dir)
AM_MISSING_PROG(AUTOMAKE, automake, $missing_dir)
AM_MISSING_PROG(AUTOHEADER, autoheader, $missing_dir)


release_version=no
AC_ARG_ENABLE(release, [  --enable-release        Turn on optimizations (for maintainer).  ], \
 if test "$enableval" = "yes"; then \
	  release_version=yes
fi;)	

if test "$USE_MAINTAINER_MODE" = yes -a $release_version = no; then 
  CFLAGS=`echo $CFLAGS | sed s/-O2//`
  CXXFLAGS=`echo $CXXFLAGS | sed s/-O2//`
  CPPFLAGS=`echo $CPPFLAGS | sed s/-O2//`
fi



dnl compiler checks
# if using gcc...
if test "$ac_cv_c_compiler_gnu" = yes; then
  STANDARD_CFLAGS=
  MAINTAINER_CFLAGS="-Wall -Wshadow -Wstrict-prototypes -Wmissing-prototypes -Wmissing-declarations -Wredundant-decls"
else
  STANDARD_CFLAGS=
  MAINTAINER_CFLAGS=
fi


# Externally linked libraries - appear in redland-config
# -Dfoo -Idir
LIBRDF_CPPFLAGS=$CPPFLAGS
# -Ldir -llib
LIBRDF_LDFLAGS="$LDFLAGS $LIBS"




# redland is REQUIRED
REDLAND_VERSION=

AC_MSG_CHECKING(for redland)
if $PKG_CONFIG --exists redland; then
  REDLAND_CONFIG="$PKG_CONFIG redland"
  REDLAND_VERSION=`$PKG_CONFIG redland --modversion`
  REDLAND_VERSION_DEC=`echo $REDLAND_VERSION | $AWK -F. '{printf("%d\n", 10000*$1 + 100*$2 + $3)};'`

  AC_MSG_RESULT($REDLAND_VERSION)
else
  AC_MSG_RESULT(not found)

  AC_MSG_ERROR(Redland is not installed - see http://librdf.org/ to get a version $MIN_REDLAND_VERSION or newer)
fi


if $PKG_CONFIG --atleast-version=$MIN_REDLAND_VERSION redland; then
  :
else
  AC_MSG_ERROR(Redland version $REDLAND_VERSION found. $MIN_REDLAND_VERSION or newer is required - see http://librdf.org/)
fi


REDLAND_RUN=

AC_SUBST(REDLAND_CONFIG)
AC_SUBST(REDLAND_VERSION)
AC_SUBST(REDLAND_RUN)

REDLAND_SWIG=`$PKG_CONFIG redland --variable=swig`
AC_SUBST(REDLAND_SWIG)

dnl Only remake existing SWIG outputs for a newer redland in maintainer
dnl mode, so that building a release does not need SWIG.
REDLAND_SWIG_DEPS=
if test "$USE_MAINTAINER_MODE" = yes; then
  REDLAND_SWIG_DEPS=$REDLAND_SWIG
fi
AC_SUBST(REDLAND_SWIG_DEPS)

LIBRDF_CPPFLAGS="$LIBRDF_CPPFLAGS `$PKG_CONFIG redland --cflags`"
LIBRDF_LDFLAGS="$LIBRDF_LDFLAGS `$PKG_CONFIG redland --libs`"

dnl needed for some bindings such as python to link raptor locator functions
RAPTOR_LDFLAGS=`$PKG_CONFIG raptor2 --libs`
RASQAL_LDFLAGS=`$PKG_CONFIG rasqal --libs`



dnl 'make distcheck' builds and tests the languages of this build, with
dnl the commands that were found or given for them
DISTCHECK_LANGUAGE_FLAGS=
for language in $languages; do
  case $language in
    lua)
      DISTCHECK_LANGUAGE_FLAGS="$DISTCHECK_LANGUAGE_FLAGS --with-lua=$LUA"
      ;;
    perl)
      DISTCHECK_LANGUAGE_FLAGS="$DISTCHECK_LANGUAGE_FLAGS --with-perl=$PERL"
      ;;
    php)
      # Name the php command only if it was found and runs
      if test "X$php_command_version" = X; then
        DISTCHECK_LANGUAGE_FLAGS="$DISTCHECK_LANGUAGE_FLAGS --with-php"
      else
        DISTCHECK_LANGUAGE_FLAGS="$DISTCHECK_LANGUAGE_FLAGS --with-php=$PHP"
      fi
      DISTCHECK_LANGUAGE_FLAGS="$DISTCHECK_LANGUAGE_FLAGS PHP_CONFIG=$PHP_CONFIG"
      ;;
    python)
      DISTCHECK_LANGUAGE_FLAGS="$DISTCHECK_LANGUAGE_FLAGS --with-python=$PYTHON"
      ;;
    ruby)
      DISTCHECK_LANGUAGE_FLAGS="$DISTCHECK_LANGUAGE_FLAGS --with-ruby=$RUBY"
      ;;
  esac
done
AC_SUBST(DISTCHECK_LANGUAGE_FLAGS)

dnl Checks for building sub-packages in sub directories
SD="$languages"

AC_SUBST(SD)

dnl Without SWIG the languages need the generated files of a release
if test $swig_usable = no; then
  for language in $languages; do
    case $language in
      perl)
        swig_output=perl/CORE_wrap.c
        ;;
      python)
        swig_output=python/Redland_wrap.c
        ;;
      *)
        swig_output=$language/redland_wrap.c
        ;;
    esac
    if test ! -r $srcdir/$swig_output && test ! -r $swig_output; then
      AC_MSG_ERROR(No usable SWIG was found and there is no generated $swig_output - install SWIG $SWIG_MIN_VERSION or newer or build from a release)
    fi
  done
fi
if test "X$SWIG" = X; then
  # The rules that run SWIG then fail with the name of the missing command
  SWIG=swig
fi


# Make final changes to cflags
MEM=
MEM_LIBS=

STANDARD_CFLAGS="$STANDARD_CFLAGS $CFLAGS"
if test "$USE_MAINTAINER_MODE" = yes; then
  CFLAGS="$MAINTAINER_CFLAGS $CFLAGS"
fi

LIBS=
CPPFLAGS=
LDFLAGS=

AC_SUBST(LIBRDF_CPPFLAGS)
AC_SUBST(LIBRDF_LDFLAGS)

AC_SUBST(RAPTOR_LDFLAGS)
AC_SUBST(RASQAL_LDFLAGS)

AC_SUBST(MEM)
AC_SUBST(MEM_LIBS)

AC_SUBST(ECHO)

AC_SUBST(STANDARD_CFLAGS)

abs_top_srcdir=`cd $srcdir; pwd`
AC_SUBST(abs_top_srcdir)
abs_top_builddir=`pwd`
AC_SUBST(abs_top_builddir)

AC_CONFIG_FILES([Makefile
bindings.rdf
docs/Makefile
perl/Makefile
perl/t/Makefile
perl/lib/Makefile
perl/lib/RDF/Makefile
perl/lib/RDF/Redland/Makefile
lua/Makefile
php/Makefile
python/Makefile
python/test/Makefile
ruby/Makefile
ruby/test/Makefile
ruby/lib/Makefile
ruby/lib/rdf/Makefile
ruby/lib/rdf/redland/Makefile
ruby/lib/rdf/redland/schemas/Makefile
data/Makefile
])
dnl The tests read these by paths relative to the build directory
AC_CONFIG_LINKS([data/dc.nt:data/dc.nt
data/dc.rdf:data/dc.rdf
data/dc.ttl:data/dc.ttl
ruby/test/ical.rdf:ruby/test/ical.rdf
ruby/test/one.nt:ruby/test/one.nt
ruby/test/triples.rdf:ruby/test/triples.rdf
])
AC_CONFIG_FILES([redland-bindings.spec])
AC_CONFIG_FILES([perl/lib/RDF/Redland.pm])

AC_OUTPUT

AC_MSG_RESULT([
Redland build summary:
  Redland:              $REDLAND_VERSION
  Language APIs built:   $languages
])

dnl A release has the generated files of every language, whichever
dnl languages this build has
if test "$USE_MAINTAINER_MODE" = yes; then
  if test $swig_usable = no; then
    release_tools_missing="$release_tools_missing swig"
  elif test $SWIG_VERSION_DEC -lt 40100; then
    release_tools_missing="$release_tools_missing swig-4.1.0-or-newer"
  fi
  if test "X$PERL_VERSION" = X; then
    release_tools_missing="$release_tools_missing perl"
  fi
  if test "X$PYTHON_VERSION" = X || test $python_too_old = yes; then
    release_tools_missing="$release_tools_missing python-$PYTHON_MIN_VERSION-or-newer"
  fi
  if test "X$release_tools_missing" != X; then
    AC_MSG_WARN(['make dist' will fail because these were not found:$release_tools_missing])
  fi
fi
