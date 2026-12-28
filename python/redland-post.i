/* -*- Mode: c; c-basic-offset: 2 -*-
 *
 * redland-post.i - Python SWIG helper routines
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
 * 
 */

#include <errno.h>
#include <string.h>

void librdf_python_world_init(librdf_world *world);

PyObject*
SWIG_init(void);

static PyObject *librdf_python_callback = NULL;

static PyObject * librdf_python_set_callback(PyObject *dummy, PyObject *args);
static PyObject * librdf_python_reset_callback(PyObject *dummy, PyObject *args);
static PyObject * librdf_python_set_parser_uri_filter(PyObject *dummy, PyObject *args);
static PyObject * librdf_python_reset_parser_uri_filter(PyObject *dummy, PyObject *args);


/*
 * set the Python function object callback
 */
static PyObject *
librdf_python_set_callback(PyObject *dummy, PyObject *args)
{
  PyObject *result = NULL;
  PyObject *temp;
  
  if (PyArg_ParseTuple(args, "O:set_callback", &temp)) {
    if (!PyCallable_Check(temp)) {
      PyErr_SetString(PyExc_TypeError, "parameter must be callable");
      return NULL;
    }
    Py_XINCREF(temp);         /* Add a reference to new callback */
    Py_XDECREF(librdf_python_callback);  /* Dispose of previous callback */
    librdf_python_callback = temp;       /* Remember new callback */

    /* Boilerplate to return "None" */
    Py_INCREF(Py_None);
    result = Py_None;
  }
  return result;
}


/*
 * set the Python function object callback
 */
static PyObject *
librdf_python_reset_callback(PyObject *dummy, PyObject *args)
{
  if(librdf_python_callback) {
    Py_XDECREF(librdf_python_callback);  /* Dispose of previous callback */
    librdf_python_callback = NULL;
  }

  /* Boilerplate to return "None" */
  Py_INCREF(Py_None);
  return Py_None;
}


/*
 * helper function for turning a string from Redland into a python string,
 * or None if it is NULL.  The string may not be valid UTF-8, for example an
 * error message can quote one byte of a character, so errors is the name of
 * the python error handler to use for that:
 *   "replace" for text for people, that always can be printed
 *   "surrogateescape" for names, as SWIG does for the strings it returns
 */
static PyObject *
librdf_python_new_string(const char *string, const char *errors)
{
  if(!string)
    return Py_BuildValue("");

  return PyUnicode_DecodeUTF8(string, strlen(string), errors);
}


/*
 * calls a python function defined as:
 *   RDF.message(level, message, line, file, uri)
 * where first argument is the log leve, second is a (scalar) string
 * message, line number, file (or None), uri (or None)
 *
 * The message is handled whatever the function returns.  If it raises an
 * exception, that is left set for the %exception code to raise.
 */
static int
librdf_call_python_message(int code, int level, int facility,
                           const char *message,
                           int line, int column, int byte,
                           const char *file, const char *uri)
{
  PyObject *callback=librdf_python_callback;
  PyObject *arglist;
  PyObject *result;

  if(!callback)
     return 0;
 
  /* call the callback */
  arglist = Py_BuildValue("(iiiNiiiNN)", code, level, facility,
                          librdf_python_new_string(message, "replace"),
                          line, column, byte,
                          librdf_python_new_string(file, "surrogateescape"),
                          librdf_python_new_string(uri, "surrogateescape"));
  if(!arglist)
    return 0;

  /* The callback may set another one, which must not free this one yet */
  Py_INCREF(callback);
  result = PyObject_CallObject(callback, arglist);
  Py_DECREF(callback);
  Py_DECREF(arglist);
  Py_XDECREF(result);
    
  return 1;
}


static char* librdf_python_error_message = NULL;

static PyObject *PyRedland_Warning;
static PyObject *PyRedland_Error;

/*
 * helper function for turning a python Unicode string into the UTF-8
 * set of bytes suitable for calling Redland string functions
 */
static PyObject *
librdf_python_unicode_to_bytes(PyObject *dummy, PyObject *args) 
{
  PyObject *result = NULL;
  PyObject *unicod;

  if (PyArg_ParseTuple(args, "U:unicode_to_bytes", &unicod)) {
    Py_ssize_t output_len;
    const char *output = PyUnicode_AsUTF8AndSize(unicod, &output_len);

    /* include the terminating NUL */
    if(output)
      result = PyBytes_FromStringAndSize(output, output_len + 1);
  }

  return result;
}


/*
 * calls a python function to filter a URI.  Returns non-0 to reject it.
 *
 * If the function raises an exception, the URI is rejected and the
 * exception is left set for the %exception code to raise.
 */
static int
librdf_call_python_uri_filter(void* user_data, librdf_uri* uri) 
{
  PyObject *arglist;
  PyObject *result;
  int rc=0;
  PyObject *callback=(PyObject*)user_data;
  
  /* The filter was reset */
  if(!callback)
    return 0;

  /* Python code cannot be called with an exception waiting to be raised */
  if(PyErr_Occurred())
    return 1;

  /* call the callback */
  arglist = Py_BuildValue("(N)",
                          librdf_python_new_string((const char*)librdf_uri_as_string(uri),
                                                   "surrogateescape"));
  if(!arglist)
    return 1;

  /* The callback may set another one, which must not free this one yet */
  Py_INCREF(callback);
  result = PyObject_CallObject(callback, arglist);
  Py_DECREF(callback);
  Py_DECREF(arglist);
  if(result) {
    /* Any true value rejects, and so does one that raises an exception */
    rc=(PyObject_IsTrue(result) != 0);
    Py_DECREF(result);
  } else
    rc=1;

  return rc;
}


/*
 * helper function to get the librdf_parser from its SWIG object.  Returns
 * NULL with an exception set if it is not one.
 */
static librdf_parser*
librdf_python_get_parser(PyObject *object)
{
  void *parser = NULL;

  /* SWIG turns None into NULL */
  if(!SWIG_IsOK(SWIG_ConvertPtr(object, &parser, SWIGTYPE_p_librdf_parser_s,
                                0)) || !parser) {
    PyErr_SetString(PyExc_TypeError, "parameter must be a 'librdf_parser *'");
    return NULL;
  }

  return (librdf_parser*)parser;
}


/*
 * set the parser URI filter callback
 *
 * The parser has a reference to the callback, which is not dropped when the
 * parser is freed, so librdf_python_reset_parser_uri_filter must be called
 * before that.
 */
static PyObject *
librdf_python_set_parser_uri_filter(PyObject *dummy, PyObject *args)
{
  PyObject *object;
  PyObject *callback;
  librdf_parser *parser;
  librdf_uri_filter_func current_filter;
  void *current_callback = NULL;

  if(!PyArg_ParseTuple(args, "OO:set_parser_uri_filter", &object, &callback))
    return NULL;

  parser = librdf_python_get_parser(object);
  if(!parser)
    return NULL;

  if(!PyCallable_Check(callback)) {
    PyErr_SetString(PyExc_TypeError, "parameter must be callable");
    return NULL;
  }

  /* Check for any existing callback to discard */
  current_filter = librdf_parser_get_uri_filter(parser, &current_callback);

  /* Set new callback and add a reference to it */
  Py_INCREF(callback);
  librdf_parser_set_uri_filter(parser, librdf_call_python_uri_filter,
                               callback);

  /* This can call Python code so is done last */
  if(current_filter == librdf_call_python_uri_filter)
    Py_XDECREF((PyObject*)current_callback);

  /* Boilerplate to return "None" */
  Py_INCREF(Py_None);
  return Py_None;
}


/*
 * drop the reference to the parser URI filter callback, if there is one
 */
static PyObject *
librdf_python_reset_parser_uri_filter(PyObject *dummy, PyObject *args)
{
  PyObject *object;
  librdf_parser *parser;
  void *current_callback = NULL;

  if(!PyArg_ParseTuple(args, "O:reset_parser_uri_filter", &object))
    return NULL;

  parser = librdf_python_get_parser(object);
  if(!parser)
    return NULL;

  if(librdf_parser_get_uri_filter(parser, &current_callback) ==
     librdf_call_python_uri_filter) {
    /* librdf calls the filter without a check if it was set when the
     * parsing started, so leave one that accepts all URIs
     */
    librdf_parser_set_uri_filter(parser, librdf_call_python_uri_filter, NULL);
    Py_XDECREF((PyObject*)current_callback);
  }

  /* Boilerplate to return "None" */
  Py_INCREF(Py_None);
  return Py_None;
}


/* Declare a table of methods that python can call */
static PyMethodDef librdf_python_methods [] = {
  {"set_callback",  librdf_python_set_callback, METH_VARARGS, 
   "Set python message callback."},
  {"reset_callback",  librdf_python_reset_callback, METH_VARARGS, 
   "Set python message callback."},
  {"unicode_to_bytes",  librdf_python_unicode_to_bytes, METH_VARARGS,
   "Turn a python Unicode string into the UTF-8 bytes."},
  {"set_parser_uri_filter",  librdf_python_set_parser_uri_filter, METH_VARARGS, 
   "Set a parser's URI filter function"},
  {"reset_parser_uri_filter",  librdf_python_reset_parser_uri_filter, METH_VARARGS,
   "Remove a parser's URI filter function, needed before the parser is freed"},
  {NULL, NULL, 0, NULL}        /* Sentinel */
};

static struct PyModuleDef librdf_python_moduledef = {
  PyModuleDef_HEAD_INIT,
  "Redland_python",
  NULL, /* doc string */
  -1, /* per module memory */
  librdf_python_methods,
  NULL, /* Unused, reload */
  NULL, /* GC traverse */
  NULL, /* GC clearing*/
  NULL  /* free during deallocation */
};

/*
 * emits a redland warning message or stores an error message for later
 */
static int
librdf_python_message_handler(int is_warning, const char *message)
{
  int len;

  if(is_warning) {
    /* Emit warnings right away.  This can call Python code that uses
     * Redland, so the message must not be stored where the %exception code
     * of another function would find it.
     */
    PyErr_WarnFormat(PyRedland_Warning, 1, "%s", message);
    return 1;
  }

  if(librdf_python_error_message) {
    /* There is already a pending error, return not handled */
    return 0;
    /* alternative: discard the older one with free() */
  }

  len=strlen(message);
  librdf_python_error_message=(char*)malloc(len+1);
  if(!librdf_python_error_message) {
    fprintf(stderr, "librdf_python_message_handler: Out of memory\n");
    return 0;
  }
  
  strncpy(librdf_python_error_message, message, len+1);
  
  return 1;
}


static int
librdf_python_logger_handler(void *user_data, librdf_log_message *log_msg)
{
  raptor_locator* locator = log_msg->locator;
  int line= -1;
  int column= -1;
  int byte= -1;
  const char *uri=NULL;
  const char *file=NULL;
  
  /* Python code called for an earlier message or a URI filter, during the
   * same call of librdf, raised an exception that is waiting to be raised.
   * No more Python code can be called until then and that exception is the
   * one to report, so discard this message.
   */
  if(PyErr_Occurred())
    return 1;

  if(locator) {
    line = raptor_locator_line(locator);
    column = raptor_locator_column(locator);
    byte = raptor_locator_byte(locator);
    file = raptor_locator_file(locator);
    uri = raptor_locator_uri(locator);
  }
  
  if(librdf_python_callback)
    return librdf_call_python_message(log_msg->code, log_msg->level, 
                                      log_msg->facility, log_msg->message,
                                      line, column, byte, file, uri);
  

  if(log_msg->level < LIBRDF_LOG_WARN)
    return 1;
  
  return librdf_python_message_handler((log_msg->level < LIBRDF_LOG_ERROR),
                                       log_msg->message);
}


/*
 * parses the content of a python bytes object, which can have any encoding
 * and so may include NULs.  librdf refuses a counted string that is empty.
 */
static int
librdf_python_parser_parse_bytes_into_model(librdf_parser *parser,
                                            PyObject *bytes,
                                            librdf_uri *base_uri,
                                            librdf_model *model)
{
  char *string;
  Py_ssize_t length;

  if(PyBytes_AsStringAndSize(bytes, &string, &length) < 0)
    return 1;

  if(!length)
    return librdf_parser_parse_string_into_model(parser,
                                                 (const unsigned char*)"",
                                                 base_uri, model);

  return librdf_parser_parse_counted_string_into_model(parser,
                                                       (const unsigned char*)string,
                                                       (size_t)length,
                                                       base_uri, model);
}


static librdf_stream*
librdf_python_parser_parse_bytes_as_stream(librdf_parser *parser,
                                           PyObject *bytes,
                                           librdf_uri *base_uri)
{
  char *string;
  Py_ssize_t length;

  if(PyBytes_AsStringAndSize(bytes, &string, &length) < 0)
    return NULL;

  if(!length)
    return librdf_parser_parse_string_as_stream(parser,
                                                (const unsigned char*)"",
                                                base_uri);

  return librdf_parser_parse_counted_string_as_stream(parser,
                                                      (const unsigned char*)string,
                                                      (size_t)length,
                                                      base_uri);
}


/*
 * writes query results to a file.  This is librdf_query_results_to_file2
 * except that it does not use the name of the file as the name of the format
 */
static int
librdf_python_query_results_to_file(librdf_world *world,
                                    librdf_query_results *query_results,
                                    const char *filename,
                                    const char *format_name,
                                    librdf_uri *format_uri,
                                    librdf_uri *base_uri)
{
  FILE *fh;
  int status;

  fh=fopen(filename, "w+");
  if(!fh) {
    librdf_log(world, 0, LIBRDF_LOG_ERROR, LIBRDF_FROM_QUERY, NULL,
               "failed to open file '%s' for writing - %s",
               filename, strerror(errno));
    return 1;
  }

  status=librdf_query_results_to_file_handle2(query_results, fh, format_name,
                                              NULL, format_uri, base_uri);
  if(fclose(fh) && !status) {
    librdf_log(world, 0, LIBRDF_LOG_ERROR, LIBRDF_FROM_QUERY, NULL,
               "failed to write file '%s' - %s", filename, strerror(errno));
    status=1;
  }

  return status;
}


void
librdf_python_world_init(librdf_world *world)
{
  PyObject *module;
  PyObject *dict;
  PyObject *tuple;
  PyObject* rdf_module;
  const char *module_name="RDF";

  module = PyModule_Create(&librdf_python_moduledef);
  dict = PyImport_GetModuleDict();
  PyDict_SetItemString(dict, "Redland_python", module);
  dict = PyModule_GetDict(module); /* borrowed reference */

  tuple = Py_BuildValue ("(iii)", librdf_version_major, librdf_version_minor,
                         librdf_version_release);
  PyDict_SetItemString(dict, "version", tuple);
  Py_DECREF(tuple);

  rdf_module=PyImport_ImportModule((char*)module_name);
  if(rdf_module != NULL) {
    PyObject* rdf_module_dict;
    
    rdf_module_dict = PyModule_GetDict(rdf_module); /* borrowed reference */

    PyRedland_Warning = PyDict_GetItemString(rdf_module_dict,
                                             "RedlandWarning");
    
    PyRedland_Error = PyDict_GetItemString(rdf_module_dict,
                                           "RedlandError");

    Py_DECREF(rdf_module);
  } else {
    PyErr_Print();
    fprintf(stderr, "Failed to import module \"%s\"\n", module_name);
  }
  
  librdf_world_set_logger(world, NULL, librdf_python_logger_handler);
}
