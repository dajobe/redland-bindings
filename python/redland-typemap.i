%exception {
  $action
  if(PyErr_Occurred()) {
    /* raised by a message handler, a warning filter or a URI filter */
    free(librdf_python_error_message);
    librdf_python_error_message=NULL;
    SWIG_fail;
  }
  if(librdf_python_error_message) {
    /* the message may not be valid UTF-8, which this replaces */
    PyErr_Format(PyRedland_Error, "%s", librdf_python_error_message);
    free(librdf_python_error_message);
    librdf_python_error_message=NULL;
    SWIG_fail;
  }
}
