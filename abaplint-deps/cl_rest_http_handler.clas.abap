CLASS cl_rest_http_handler DEFINITION PUBLIC ABSTRACT CREATE PUBLIC.
  PUBLIC SECTION.
    INTERFACES if_http_extension.
    INTERFACES if_rest_application ABSTRACT METHODS get_root_handler.
  PROTECTED SECTION.
    METHODS handle_csrf_token
      IMPORTING io_csrf_handler TYPE REF TO if_rest_csrf_handler
                io_request      TYPE REF TO if_rest_request
                io_response     TYPE REF TO if_rest_response.
ENDCLASS.

CLASS cl_rest_http_handler IMPLEMENTATION.
  METHOD if_http_extension~handle_request.
    RETURN.
  ENDMETHOD.
  METHOD handle_csrf_token.
    RETURN.
  ENDMETHOD.
ENDCLASS.
