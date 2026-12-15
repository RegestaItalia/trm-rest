INTERFACE if_rest_entity PUBLIC.
  METHODS get_content_type EXPORTING ev_media_type TYPE string et_parameter TYPE tihttpnvp.
  METHODS set_content_type IMPORTING iv_media_type TYPE string it_parameter TYPE tihttpnvp OPTIONAL.
  METHODS get_content_language RETURNING VALUE(rv_language) TYPE langu.
  METHODS set_content_language IMPORTING iv_language TYPE langu.
  METHODS get_content_compression RETURNING VALUE(rv_compression) TYPE abap_bool.
  METHODS set_content_compression IMPORTING iv_compression TYPE abap_bool.
  METHODS set_content_location IMPORTING iv_location TYPE string.
  METHODS get_content_location RETURNING VALUE(rv_location) TYPE string.
  METHODS get_binary_data IMPORTING iv_disable_virus_scan TYPE abap_bool DEFAULT abap_false
                          RETURNING VALUE(rv_data) TYPE xstring.
  METHODS get_string_data RETURNING VALUE(rv_data) TYPE string.
  METHODS set_binary_data IMPORTING iv_data TYPE xstring iv_disable_virus_scan TYPE abap_bool DEFAULT abap_false.
  METHODS set_string_data IMPORTING iv_data TYPE string.
  METHODS set_header_field IMPORTING iv_name TYPE string iv_value TYPE string.
  METHODS get_header_field IMPORTING iv_name TYPE string RETURNING VALUE(rv_value) TYPE string.
  METHODS set_header_fields IMPORTING it_header_fields TYPE tihttpnvp.
  METHODS get_header_fields RETURNING VALUE(rt_header_fields) TYPE tihttpnvp.
  METHODS get_content_length RETURNING VALUE(rv_content_length) TYPE i.
ENDINTERFACE.
