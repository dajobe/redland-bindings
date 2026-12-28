void librdf_python_world_init(librdf_world *world);
int librdf_python_query_results_to_file(librdf_world *world, librdf_query_results *query_results, const char *filename, const char *format_name, librdf_uri *format_uri, librdf_uri *base_uri);
int librdf_python_parser_parse_bytes_into_model(librdf_parser *parser, PyObject *bytes, librdf_uri *base_uri, librdf_model *model);
librdf_stream* librdf_python_parser_parse_bytes_as_stream(librdf_parser *parser, PyObject *bytes, librdf_uri *base_uri);
