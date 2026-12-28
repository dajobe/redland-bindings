/* returns a new string that must be freed, which Redland.i does not declare */
%newobject librdf_node_get_literal_value_as_latin1;

/* SWIG 4 keeps an entry in a perl hash for each pointer it marks as owned
 * and only removes it when the ownership is given up, so the hash grows
 * with every object made.  The perl classes free the librdf objects and
 * do not use the mark, so make the same kind of perl value without it.
 */
%typemap(out,noblock=1) SWIGTYPE * {
  %set_output(SWIG_NewPointerObj(SWIG_as_voidptr($1), $1_descriptor,
                                 $owner ? SWIG_SHADOW : 0));
}

/* The typemap that SWIG has for these does not accept numbers */
%typemap(in,noblock=1,fragment="SWIG_AsCharPtrAndSize")
    char * (int res, char *buf = 0, int alloc = 0),
    char const * (int res, char *buf = 0, int alloc = 0) {
  res = SWIG_AsCharPtrAndSize(librdf_perl_string_value($input), &buf, NULL, &alloc);
  if(!SWIG_IsOK(res)) {
    %argument_fail(res, "$type", $symname, $argnum);
  }
  $1 = %reinterpret_cast(buf, $1_ltype);
}

/* A message handler that died is raised as an error in perl after the C
 * function has returned.  A new object that the function returned is freed
 * first, since perl will not see it.
 */
%typemap(ret,noblock=1) SWIGTYPE, SWIGTYPE *, void {
  librdf_perl_raise_error();
}

%define REDLAND_PERL_FREE_ON_ERROR(type)
%typemap(newfree,noblock=1) librdf_##type * {
  if(librdf_perl_error)
    librdf_free_##type($1);
}
%enddef

REDLAND_PERL_FREE_ON_ERROR(digest)
REDLAND_PERL_FREE_ON_ERROR(hash)
REDLAND_PERL_FREE_ON_ERROR(iterator)
REDLAND_PERL_FREE_ON_ERROR(model)
REDLAND_PERL_FREE_ON_ERROR(node)
REDLAND_PERL_FREE_ON_ERROR(parser)
REDLAND_PERL_FREE_ON_ERROR(query)
REDLAND_PERL_FREE_ON_ERROR(query_results)
REDLAND_PERL_FREE_ON_ERROR(serializer)
REDLAND_PERL_FREE_ON_ERROR(statement)
REDLAND_PERL_FREE_ON_ERROR(storage)
REDLAND_PERL_FREE_ON_ERROR(stream)
REDLAND_PERL_FREE_ON_ERROR(uri)
