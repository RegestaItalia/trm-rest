CLASS cl_rest_resource DEFINITION PUBLIC ABSTRACT CREATE PUBLIC.
  PUBLIC SECTION.
    INTERFACES if_rest_resource.
    INTERFACES if_rest_handler.
  PROTECTED SECTION.
    DATA mo_request TYPE REF TO if_rest_request.
    DATA mo_response TYPE REF TO if_rest_response.
ENDCLASS.

CLASS cl_rest_resource IMPLEMENTATION.
  METHOD if_rest_resource~head.
    RETURN.
  ENDMETHOD.
  METHOD if_rest_resource~get.
    RETURN.
  ENDMETHOD.
  METHOD if_rest_resource~delete.
    RETURN.
  ENDMETHOD.
  METHOD if_rest_resource~options.
    RETURN.
  ENDMETHOD.
  METHOD if_rest_resource~post.
    RETURN.
  ENDMETHOD.
  METHOD if_rest_resource~put.
    RETURN.
  ENDMETHOD.
ENDCLASS.
