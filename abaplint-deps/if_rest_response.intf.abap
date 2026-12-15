INTERFACE if_rest_response PUBLIC.
  INTERFACES if_rest_message.
  ALIASES get_entity FOR if_rest_message~get_entity.
  ALIASES get_header_field FOR if_rest_message~get_header_field.
  ALIASES get_header_fields FOR if_rest_message~get_header_fields.
  METHODS get_status RETURNING VALUE(rv_status) TYPE i.
  METHODS set_status IMPORTING iv_status TYPE i iv_reason_phrase TYPE string OPTIONAL.
  METHODS set_header_field IMPORTING iv_name TYPE string iv_value TYPE string.
  METHODS set_header_fields IMPORTING it_header_fields TYPE tihttpnvp.
  METHODS create_entity IMPORTING iv_multipart TYPE abap_bool DEFAULT abap_false
                        RETURNING VALUE(ro_entity) TYPE REF TO if_rest_entity.
  METHODS set_reason IMPORTING iv_reason TYPE string.
  METHODS get_reason RETURNING VALUE(rv_reason) TYPE string.
ENDINTERFACE.
