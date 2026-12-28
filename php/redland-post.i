/* -*- Mode: c; c-basic-offset: 2 -*-
 *
 * redland-post.i - PHP SWIG helper routines
 *
 */


#if PHP_MAJOR_VERSION >= 5
/* This file seems to have been added in PHP5 */
#include "zend_exceptions.h"
#endif


static librdf_world* librdf_php_get_world(void);

/* When in PHP when being compiled by C */
static librdf_world* librdf_php_world;


static librdf_world*
librdf_php_get_world(void)
{
  return librdf_php_world;
}


static librdf_node*
librdf_php_get_null_node(void)
{
  return NULL;
}

static librdf_uri*
librdf_php_get_null_uri(void)
{
  return NULL;
}

/* Arguments that librdf reads without checking for NULL, which would crash.
 * Other functions return a failure for a NULL or have a use for it. */
static const struct {
  const char* function;
  int argnum;
} librdf_php_not_null_arguments[] = {
  { "librdf_digest_final", 1 },
  { "librdf_digest_init", 1 },
  { "librdf_digest_to_string", 1 },
  { "librdf_digest_update", 1 },
  { "librdf_digest_update_string", 1 },
  { "librdf_digest_update_string", 2 },
  { "librdf_iterator_get_context", 1 },
  { "librdf_iterator_get_object", 1 },
  { "librdf_log_message_code", 1 },
  { "librdf_log_message_facility", 1 },
  { "librdf_log_message_level", 1 },
  { "librdf_log_message_locator", 1 },
  { "librdf_log_message_message", 1 },
  { "librdf_model_load", 1 },
  { "librdf_model_to_string", 1 },
  { "librdf_model_transaction_commit", 1 },
  { "librdf_model_transaction_rollback", 1 },
  { "librdf_model_transaction_start", 1 },
  { "librdf_new_hash_from_array_of_strings", 3 },
  { "librdf_new_query", 4 },
  { "librdf_node_get_blank_identifier", 1 },
  { "librdf_node_get_literal_value_datatype_uri", 1 },
  { "librdf_node_is_blank", 1 },
  { "librdf_node_is_literal", 1 },
  { "librdf_node_is_resource", 1 },
  { "librdf_parser_get_accept_header", 1 },
  { "librdf_parser_get_namespaces_seen_count", 1 },
  { "librdf_parser_get_namespaces_seen_prefix", 1 },
  { "librdf_parser_get_namespaces_seen_uri", 1 },
  { "librdf_query_get_limit", 1 },
  { "librdf_query_get_offset", 1 },
  { "librdf_query_set_limit", 1 },
  { "librdf_query_set_offset", 1 },
  { "librdf_stream_get_context", 1 },
  { "librdf_stream_get_object", 1 },
  { NULL, 0 }
};

static int
librdf_php_argument_is_not_null(const char* function, int argnum)
{
  int i;

  for(i=0; librdf_php_not_null_arguments[i].function; i++) {
    if(librdf_php_not_null_arguments[i].argnum == argnum &&
       !strcmp(librdf_php_not_null_arguments[i].function, function))
      return 1;
  }
  return 0;
}

static int librdf_php_log_level=0;
static int librdf_php_log_code=0;
static char* librdf_php_log_message=NULL;

/* The first error logged by the function being called, which is thrown as an
 * exception when it returns.  This is separate from the last message above,
 * which stays available after the exception. */
static int librdf_php_error_code=0;
static char* librdf_php_error_message=NULL;

static zend_class_entry* redland_exception_ptr=NULL;

static int
librdf_php_last_log_level(void)
{
  return librdf_php_log_level;
}

static int
librdf_php_last_log_code(void)
{
  return librdf_php_log_code;
}

static char*
librdf_php_last_log_message(void)
{
  return librdf_php_log_message;
}

void
librdf_php_free_last_log(void)
{
  librdf_php_log_level=0;
  librdf_php_log_code=0;
  if(librdf_php_log_message)
    free(librdf_php_log_message);
  librdf_php_log_message=NULL;
}

static void
librdf_php_clear_error(void)
{
  librdf_php_error_code=0;
  if(librdf_php_error_message)
    free(librdf_php_error_message);
  librdf_php_error_message=NULL;
}

static int
librdf_php_logger_handler(void *user_data, librdf_log_message *log_msg)
{
  if(librdf_php_log_message)
    free(librdf_php_log_message);

  librdf_php_log_level=log_msg->level;
  librdf_php_log_code=log_msg->code;
  librdf_php_log_message=strdup(log_msg->message);

  /* Warnings are not thrown since functions that log them can succeed, such
   * as running a query with a variable that is not used */
  if(log_msg->level >= LIBRDF_LOG_ERROR && !librdf_php_error_message) {
    librdf_php_error_code=log_msg->code;
    librdf_php_error_message=strdup(log_msg->message);
  }
  
  return 1;
}


static void
librdf_php_check_exception(void)
{
  if(!librdf_php_error_message)
    return;

  /* This copies the message */
  zend_throw_exception(redland_exception_ptr,
                       librdf_php_error_message,
                       librdf_php_error_code);
  librdf_php_clear_error();
}


void
librdf_php_world_init(void)
{
  if(!librdf_php_world) {
    zend_class_entry ee_ce;
    zend_class_entry *exception_ce;

    librdf_php_world=librdf_new_world();
    librdf_world_open(librdf_php_world);

#if PHP_MAJOR_VERSION >= 5
    exception_ce = zend_ce_exception;
    INIT_CLASS_ENTRY(ee_ce, "RedlandException", NULL);
    redland_exception_ptr = zend_register_internal_class_ex(&ee_ce, 
                                                            exception_ce);
#endif

    librdf_php_log_code=0;
    librdf_php_log_message=NULL;
    
    librdf_world_set_logger(librdf_php_world, NULL, librdf_php_logger_handler);
  }
}

void
librdf_php_world_set_logger(librdf_world *world)
{
  librdf_world_set_logger(world, NULL, librdf_php_logger_handler);
}

void
librdf_php_world_finish(void)
{
  if(librdf_php_world) {
    librdf_free_world(librdf_php_world);
    librdf_php_world=NULL;
  }
}
