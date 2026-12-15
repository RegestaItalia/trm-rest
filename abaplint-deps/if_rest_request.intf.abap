INTERFACE if_rest_request PUBLIC.
  INTERFACES if_rest_message.
  ALIASES gc_method_delete FOR if_rest_message~gc_method_delete.
  ALIASES gc_method_get FOR if_rest_message~gc_method_get.
  ALIASES gc_method_post FOR if_rest_message~gc_method_post.
  ALIASES gc_method_put FOR if_rest_message~gc_method_put.
  ALIASES get_entity FOR if_rest_message~get_entity.
  ALIASES get_header_field FOR if_rest_message~get_header_field.
  ALIASES get_header_fields FOR if_rest_message~get_header_fields.
  CONSTANTS gc_header_csrf_token TYPE string VALUE 'X-CSRF-Token'.
  METHODS get_uri_attribute IMPORTING iv_name TYPE string iv_encoded TYPE abap_bool DEFAULT abap_true
                            RETURNING VALUE(rv_value) TYPE string.
  METHODS get_uri IMPORTING iv_encoded TYPE abap_bool DEFAULT abap_true
                  RETURNING VALUE(rv_request_uri) TYPE string.
  METHODS get_method RETURNING VALUE(rv_method) TYPE string.
  METHODS get_uri_attributes IMPORTING iv_encoded TYPE abap_bool DEFAULT abap_true
                             RETURNING VALUE(rt_attributes) TYPE tihttpnvp.
  METHODS get_uri_path IMPORTING iv_encoded TYPE abap_bool DEFAULT abap_true
                       RETURNING VALUE(rv_rest_path) TYPE string.
  METHODS get_uri_query_parameter IMPORTING iv_name TYPE string iv_encoded TYPE abap_bool DEFAULT abap_true
                                  RETURNING VALUE(rv_value) TYPE string.
  METHODS get_uri_query_parameters IMPORTING iv_name TYPE string OPTIONAL iv_encoded TYPE abap_bool DEFAULT abap_true
                                   RETURNING VALUE(rt_parameters) TYPE tihttpnvp.
  METHODS has_uri_query_parameter IMPORTING iv_name TYPE string
                                  RETURNING VALUE(rv_contains_parameter) TYPE abap_bool.
  METHODS get_uri_segments RETURNING VALUE(rt_segments) TYPE string_table.
ENDINTERFACE.
