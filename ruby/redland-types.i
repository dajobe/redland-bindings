/* optional input strings - can be NULL, need special conversions */
%typemap(in) const char *inStrOrNull {
  $1 = ($input == Qnil) ? NULL : STR2CSTR($input);
}
/* returning char* or NULL, need special conversions.  The strings are UTF-8 */
%typemap(out) char *, const char * {
 $result = ($1 == NULL) ? Qnil : rb_utf8_str_new_cstr($1);
}
/* except for this one.  It returns a new string that must be freed, which
 * Redland.i does not declare */
%newobject librdf_node_get_literal_value_as_latin1;
%typemap(out) char *librdf_node_get_literal_value_as_latin1 {
 $result = ($1 == NULL) ? Qnil : rb_enc_str_new_cstr($1, rb_enc_find("ISO-8859-1"));
}

