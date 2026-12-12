INTERFACE if_rest_message PUBLIC.
  CONSTANTS gc_method_get TYPE string VALUE 'GET'.
  CONSTANTS gc_method_post TYPE string VALUE 'POST'.
  CONSTANTS gc_method_put TYPE string VALUE 'PUT'.
  CONSTANTS gc_method_delete TYPE string VALUE 'DELETE'.
  CONSTANTS gc_method_head TYPE string VALUE 'HEAD'.
  CONSTANTS gc_method_options TYPE string VALUE 'OPTIONS'.
  CONSTANTS gc_method_patch TYPE string VALUE 'PATCH'.
  CONSTANTS gc_method_merge TYPE string VALUE 'MERGE'.
  METHODS get_entity RETURNING VALUE(ro_entity) TYPE REF TO if_rest_entity.
  METHODS get_header_field IMPORTING iv_name TYPE string RETURNING VALUE(rv_value) TYPE string.
  METHODS get_header_fields RETURNING VALUE(rt_header_fields) TYPE tihttpnvp.
ENDINTERFACE.
