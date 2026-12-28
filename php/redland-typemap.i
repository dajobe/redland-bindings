%typemap(in) librdf_uri* %{
  if(SWIG_ConvertPtr(&$input, (void **) &$1, SWIGTYPE_p_librdf_uri_s, 0) < 0) {
    /* Allow NULL from php for librdf_uri* */
    if (Z_TYPE($input)==IS_NULL)
      $1=NULL;
   else
      SWIG_PHP_Error(E_ERROR, "Type error in argument $argnum of $symname. Expected $1_descriptor");
  }
%}

%typemap(in) librdf_node* %{
  if(SWIG_ConvertPtr(&$input, (void **) &$1, SWIGTYPE_p_librdf_node_s, 0) < 0) {
    /* Allow NULL from php for librdf_node* */
    if (Z_TYPE($input)==IS_NULL)
      $1=NULL;
   else
      SWIG_PHP_Error(E_ERROR, "Type error in argument $argnum of $symname. Expected $1_descriptor");
  }
%}

%typemap(out) librdf_node*, librdf_iterator* %{
  if(!$1) {
    ZVAL_NULL(return_value);
  } else {
    SWIG_SetPointerZval(return_value, (void *)$1, $1_descriptor, $owner);
  }
%}

/* Parsing can log an error and also return a stream.  The script does not get
 * the result of a function that throws an exception, so could not free it. */
%typemap(out) librdf_stream* %{
  if($1 && $owner && EG(exception)) {
    librdf_free_stream($1);
    $1=NULL;
  }
  if(!$1) {
    ZVAL_NULL(return_value);
  } else {
    SWIG_SetPointerZval(return_value, (void *)$1, $1_descriptor, $owner);
  }
%}

%pragma(php) phpinfo="
   php_info_print_table_start();
   php_info_print_table_header(2, \"Redland RDF Support\", \"enabled\");
   php_info_print_table_row(2, \"redland librdf version\", librdf_version_string);
   php_info_print_table_row(2, \"redland php bindings version\", REDLAND_BINDINGS_VERSION);
   php_info_print_table_end();
"

%mshutdown {
  librdf_php_world_finish();
  librdf_php_free_last_log();
}

/* Throw an exception after any function that logs an error.  This must not be
 * inside an #if that tests the PHP version, since SWIG does not know it.  The
 * error is cleared first in case one was logged outside of a function called
 * from PHP. */
%exception {
  librdf_php_clear_error();
  $action
  librdf_php_check_exception();
}

/* The length of a counted string is given separately from the string so
 * check that it does not go past the end of the string.  A PHP null has
 * no bytes to read. */
%typemap(check) (const char* buf, size_t length), (const char* string, size_t length) %{
  if($2 > (Z_TYPE(args[$argnum-1]) == IS_STRING ? Z_STRLEN(args[$argnum-1]) : 0))
    SWIG_PHP_Error(E_ERROR, "Length in $symname is larger than the string");
%}

/* Reject a PHP null where librdf would crash.  The arguments are listed in
 * redland-post.i */
%typemap(check) SWIGTYPE*, char* %{
  if(!$1 && librdf_php_argument_is_not_null("$symname", $argnum))
    SWIG_PHP_Error(E_ERROR, "NULL value in argument $argnum of $symname");
%}

/* No query language in librdf can copy a query.  Before 1.0.18
 * librdf_new_query_from_query, the only function with an argument of this
 * name, ended the program when asked to.  Later versions return NULL. */
%typemap(check) librdf_query* old_query %{
  if(librdf_version_decimal < 10018)
    SWIG_PHP_Error(E_ERROR, "$symname is not supported by this version of librdf");
%}

/* Most librdf functions crash or fail when given a NULL world but these
 * two allow it */
%typemap(check) librdf_world* %{
  if(!$1 && strcmp("$symname", "librdf_free_world") &&
     strcmp("$symname", "librdf_parser_guess_name2"))
    SWIG_PHP_Error(E_ERROR, "NULL librdf_world in argument $argnum of $symname");
%}
