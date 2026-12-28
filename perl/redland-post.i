/* -*- Mode: c; c-basic-offset: 2 -*-
 *
 * redland-post.i - Perl SWIG helper routines
 *
 * Copyright (C) 2000-2006, David Beckett http://www.dajobe.org/
 * Copyright (C) 2000-2005, University of Bristol, UK http://www.bristol.ac.uk/
 * 
 * This package is Free Software and part of Redland http://librdf.org/
 * 
 * It is licensed under the following three licenses as alternatives:
 *   1. GNU Lesser General Public License (LGPL) V2.1 or any newer version
 *   2. GNU General Public License (GPL) V2 or any newer version
 *   3. Apache License, V2.0 or any newer version
 * 
 * You may not use this file except in compliance with at least one of
 * the above three licenses.
 * 
 * See LICENSE.html or LICENSE.txt at the top of this package for the
 * full license terms.
 * 
 */

void librdf_perl_world_init(librdf_world *world);
void librdf_perl_world_finish(void);


/* Error from a perl message handler that died inside a C function, to
 * be raised when that function has returned.
 */
static SV* librdf_perl_error=NULL;

/* Called by the SWIG wrappers after each C function has returned */
static void
librdf_perl_raise_error(void)
{
  SV* error=librdf_perl_error;

  if(error) {
    librdf_perl_error=NULL;
    /* croak without a message raises what is in $@ */
    sv_setsv(ERRSV, sv_2mortal(error));
    croak(NULL);
  }
}


/* Called by the SWIG wrappers to get the perl value to use for a C string.
 * SWIG only accepts strings, so return a new temporary string for a number.
 */
static SV*
librdf_perl_string_value(SV* sv)
{
  /* Get the value of a tied variable once */
  if(SvMAGICAL(sv))
    sv=sv_mortalcopy(sv);

  if(SvOK(sv) && !SvPOK(sv) && !SvROK(sv) && SvTYPE(sv) != SVt_PVGV) {
    STRLEN len;
    const char* string=SvPV(sv, len);
    SV* copy=sv_2mortal(newSVpvn(string, len));
    if(SvUTF8(sv))
      SvUTF8_on(copy);
    sv=copy;
  }

  return sv;
}


/*
 * calls a perl subroutine defined as:
 *   RDF::Redland::World::message($$)
 * where first argument is an integer, second is a (scalar) string
 *
 * If the subroutine dies, the error is kept in librdf_perl_error since
 * leaving the C functions that called this without returning to them leaks
 * all that they have allocated, such as a parser.
 */
static int
librdf_call_perl_message(int code, int level, int facility,
                         const char *message,
                         int line, int column, int byte,
                         const char *file, const char *uri)
{
  dSP;
  int count;
  int rc=0;

  ENTER;
  SAVETMPS;

  /* Do not change the $@ of the program when nothing dies */
  save_scalar(PL_errgv);

  /* $SIG{__DIE__} is called when the error is raised, not here as well */
  SAVEGENERICSV(PL_diehook);
  PL_diehook=NULL;

  PUSHMARK(SP) ;
  XPUSHs(sv_2mortal(newSViv(code)));
  XPUSHs(sv_2mortal(newSViv(level)));
  XPUSHs(sv_2mortal(newSViv(facility)));
  if(message != NULL)
    XPUSHs(sv_2mortal(newSVpv(message, 0)));
  else
    XPUSHs((void*)0);
  XPUSHs(sv_2mortal(newSViv(line)));
  XPUSHs(sv_2mortal(newSViv(column)));
  XPUSHs(sv_2mortal(newSViv(byte)));
  if(file != NULL)
    XPUSHs(sv_2mortal(newSVpv(file, 0)));
  else
    XPUSHs((void*)0);
  if(uri != NULL)
    XPUSHs(sv_2mortal(newSVpv(uri, 0)));
  else
    XPUSHs((void*)0);
  PUTBACK;
  
  count=call_pv("RDF::Redland::World::message", G_SCALAR | G_EVAL);

  SPAGAIN;
  if(SvROK(ERRSV) || SvTRUE(ERRSV)) {
    if(count == 1)
      (void)POPs;
    librdf_perl_error=newSVsv(ERRSV);
    /* the message was handled */
    rc=1;
  } else if(count == 1)
    rc=POPi;
  PUTBACK;

  FREETMPS;
  LEAVE;
  
  return rc;
}

static int
librdf_perl_logger_handler(void *user_data, librdf_log_message *log)
{
  raptor_locator* locator = log->locator;
  int line= -1;
  int column= -1;
  int byte= -1;
  const char *uri=NULL;
  const char *file=NULL;
  int rc=1;

  if(locator) {
    line=raptor_locator_line(locator);
    column=raptor_locator_column(locator);
    byte=raptor_locator_byte(locator);
    file=raptor_locator_file(locator);
    uri=raptor_locator_uri(locator);
  }
  
  /* After the handler dies, it is not called again by this C function */
  if(!librdf_perl_error)
    rc=librdf_call_perl_message(log->code, log->level, log->facility,
                                log->message,
                                line, column, byte, file, uri);

  /* librdf calls abort() if this returns after a fatal error, so the error
   * must be raised now.  Fatal errors from raptor, such as those for XML
   * that is not well formed, only end the parsing.
   */
  if(log->level == LIBRDF_LOG_FATAL && log->facility != LIBRDF_FROM_RAPTOR)
    librdf_perl_raise_error();

  return rc;
}


static librdf_world* librdf_perl_world=NULL;

void
librdf_perl_world_init(librdf_world *world)
{
  librdf_world_set_logger(world, NULL, librdf_perl_logger_handler);

  librdf_perl_world=world;
}

void
librdf_perl_world_finish(void)
{
  librdf_free_world(librdf_perl_world);
}
