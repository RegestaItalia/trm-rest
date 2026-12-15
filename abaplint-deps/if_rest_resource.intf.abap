INTERFACE if_rest_resource PUBLIC.
  METHODS head.
  METHODS get.
  METHODS delete.
  METHODS options.
  METHODS post IMPORTING io_entity TYPE REF TO if_rest_entity.
  METHODS put IMPORTING io_entity TYPE REF TO if_rest_entity.
ENDINTERFACE.
