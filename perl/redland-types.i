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
