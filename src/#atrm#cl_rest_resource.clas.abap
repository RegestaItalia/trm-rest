CLASS /atrm/cl_rest_resource DEFINITION
  PUBLIC
  INHERITING FROM cl_rest_resource
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.
    METHODS constructor.
    METHODS if_rest_resource~get    REDEFINITION.
    METHODS if_rest_resource~post   REDEFINITION.
    METHODS if_rest_resource~put    REDEFINITION.
    METHODS if_rest_resource~delete REDEFINITION.

  PROTECTED SECTION.

  PRIVATE SECTION.
    TYPES: BEGIN OF ty_message_response,
             message TYPE symsg,
             log     TYPE /atrm/cx_exception=>tyt_log,
           END OF ty_message_response.
    TYPES: tyt_et071 TYPE STANDARD TABLE OF e071 WITH DEFAULT KEY,
           tyt_senvi TYPE STANDARD TABLE OF senvi WITH DEFAULT KEY.

    METHODS handle_request.

    METHODS get_request_json
      RETURNING VALUE(rv_json) TYPE string.

    METHODS get_request_rfcdest
      RETURNING VALUE(rv_rfcdest) TYPE rfcdest.

    METHODS read_table
      EXPORTING ev_status TYPE i
                ev_reason TYPE string.

    METHODS repository_environment
      EXPORTING ev_status TYPE i
                ev_reason TYPE string.

    METHODS get_dest
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS check_auth
      EXPORTING ev_status TYPE i
                ev_reason TYPE string.

    METHODS add_lang_tr
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS add_objs_tr
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS create_import_tr
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS create_cust_tr
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS create_package
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS delete_tmp_package
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS create_toc
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS delete_transport
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS dequeue_tr
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS forward_tr
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS get_binary_file
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS get_devclass_objs
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS get_dir_trans
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS get_file_sys
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS get_transport_layer
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS import_tr
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS import_tr_multiple
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS list_object_types
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS ping
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS read_tms_queue
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS release_tr
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS rename_transport_request
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS set_install_devc
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS set_transport_doc
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS tadir_interface
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS tdevc_interface
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS tr_copy
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS version
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS write_binary_file
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS add_namespace
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS remove_tr_comments
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS lock_tr_objects
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS delete_tms_transport
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS refresh_tms_transport_txt
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS get_dot_abapgit
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS get_abapgit_source
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS execute_post_activity
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS get_installed_packages
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS change_tr_owner
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS get_package_dependencies
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS get_object_dependencies
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS create_log_polling
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS delete_log_polling
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS read_log_polling
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS get_transport_import_status
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS get_objects_lock
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS update_trm_package_data
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS get_tr_targets
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS get_transport_entries
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS get_transport_objs_bulk
      EXPORTING ev_status TYPE i
                ev_reason TYPE string.

    METHODS get_existing_objs_bulk
      EXPORTING ev_status TYPE i
                ev_reason TYPE string.

    METHODS acquire_act_locks
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS release_act_locks
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS set_install_tr
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS delete_install_devc
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS get_transport_layers
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS get_system_info
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS log_action_start
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS log_action_end
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS log_tr_events
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS log_action_output
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS reset_table_buffer
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.

    METHODS get_client
      EXPORTING ev_status TYPE i
                ev_reason TYPE string
      RAISING   /atrm/cx_exception.
ENDCLASS.


CLASS /atrm/cl_rest_resource IMPLEMENTATION.
  METHOD add_lang_tr.
    TYPES: BEGIN OF ty_request,
             trkorr   TYPE trkorr,
             devclass TYPE lxe_tt_packg,
           END OF ty_request.
    DATA: lo_transport    TYPE REF TO /atrm/cl_transport,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_put.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    CREATE OBJECT lo_transport
      EXPORTING trkorr = ls_request-trkorr.
    lo_transport->add_translations( EXPORTING devclass = ls_request-devclass ).
  ENDMETHOD.

  METHOD add_namespace.
    TYPES: BEGIN OF ty_request,
             namespace  TYPE namespace,
             replicense TYPE trnlicense,
             texts      TYPE /atrm/cl_utilities=>tyt_trnspacett,
           END OF ty_request.
    DATA: lv_request_json TYPE string,
          ls_request      TYPE ty_request.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_put.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    /atrm/cl_utilities=>add_namespace( EXPORTING namespace  = ls_request-namespace
                                                 replicense = ls_request-replicense
                                                 texts      = ls_request-texts ).
  ENDMETHOD.

  METHOD add_objs_tr.
    TYPES: BEGIN OF ty_request,
             trkorr TYPE trkorr,
             lock   TYPE flag,
             e071   TYPE tyt_et071,
           END OF ty_request,
           BEGIN OF ty_response,
             log TYPE sprot_u_tab,
           END OF ty_response.
    DATA: lo_transport    TYPE REF TO /atrm/cl_transport,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request,
          ls_response     TYPE ty_response,
          lo_response     TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_put.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    CREATE OBJECT lo_transport
      EXPORTING trkorr = ls_request-trkorr.
    lo_transport->add_objects( EXPORTING lock = ls_request-lock
                                         e071 = ls_request-e071
                               IMPORTING log  = ls_response-log ).

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD change_tr_owner.
    TYPES: BEGIN OF ty_request,
             trkorr    TYPE trkorr,
             new_owner TYPE tr_as4user,
           END OF ty_request.
    DATA: lo_transport    TYPE REF TO /atrm/cl_transport,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_post.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    CREATE OBJECT lo_transport
      EXPORTING trkorr = ls_request-trkorr.
    lo_transport->set_owner( user = ls_request-new_owner ).
  ENDMETHOD.

  METHOD check_auth.
    " dummy method
    ev_status = cl_rest_status_code=>gc_success_ok.
  ENDMETHOD.

  METHOD constructor.
    super->constructor( ).
  ENDMETHOD.

  METHOD create_cust_tr.
    TYPES: BEGIN OF ty_request,
             text   TYPE as4text,
             target TYPE tr_target,
           END OF ty_request,
           BEGIN OF ty_response,
             trkorr TYPE trkorr,
           END OF ty_response.
    DATA: lo_transport    TYPE REF TO /atrm/cl_transport,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request,
          ls_response     TYPE ty_response,
          lo_response     TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_post.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    /atrm/cl_transport=>create_customizing( EXPORTING text      = ls_request-text
                                                      target    = ls_request-target
                                            RECEIVING transport = lo_transport ).
    ls_response-trkorr = lo_transport->get_trkorr( ).

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD create_import_tr.
    TYPES: BEGIN OF ty_request,
             text   TYPE as4text,
             target TYPE tr_target,
           END OF ty_request,
           BEGIN OF ty_response,
             trkorr TYPE trkorr,
           END OF ty_response.
    DATA: lo_transport    TYPE REF TO /atrm/cl_transport,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request,
          ls_response     TYPE ty_response,
          lo_response     TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_post.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    /atrm/cl_transport=>create_workbench( EXPORTING text      = ls_request-text
                                                    target    = ls_request-target
                                          RECEIVING transport = lo_transport ).
    ls_response-trkorr = lo_transport->get_trkorr( ).

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD create_log_polling.
    TYPES: BEGIN OF ty_request,
             event TYPE /atrm/polling_event,
           END OF ty_request,
           BEGIN OF ty_response,
             id TYPE /atrm/polling_id,
           END OF ty_response.
    DATA: lv_request_json TYPE string,
          ls_request      TYPE ty_request,
          ls_response     TYPE ty_response,
          lo_response     TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_post.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    ls_response-id = /atrm/cl_log_polling=>create( ls_request-event )->id.

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD create_package.
    DATA: lv_request_json TYPE string,
          ls_request      TYPE scompkdtln.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_post.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    /atrm/cl_package=>create( EXPORTING data = ls_request ).
  ENDMETHOD.

  METHOD delete_tmp_package.
    TYPES: BEGIN OF ty_request,
             devclass TYPE devclass,
           END OF ty_request.
    DATA: lo_package      TYPE REF TO /atrm/cl_package,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_delete.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    CREATE OBJECT lo_package
      EXPORTING devclass = ls_request-devclass.
    lo_package->delete_tmp( ).
  ENDMETHOD.

  METHOD create_toc.
    TYPES: BEGIN OF ty_request,
             text   TYPE as4text,
             target TYPE tr_target,
           END OF ty_request,
           BEGIN OF ty_response,
             trkorr TYPE trkorr,
           END OF ty_response.
    DATA: lo_transport    TYPE REF TO /atrm/cl_transport,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request,
          ls_response     TYPE ty_response,
          lo_response     TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_post.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    /atrm/cl_transport=>create_transport_of_copies( EXPORTING text      = ls_request-text
                                                              target    = ls_request-target
                                                    RECEIVING transport = lo_transport ).
    ls_response-trkorr = lo_transport->get_trkorr( ).

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD delete_log_polling.
    TYPES: BEGIN OF ty_request,
             id TYPE /atrm/polling_id,
           END OF ty_request.
    DATA: lo_log          TYPE REF TO /atrm/cl_log_polling,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_delete.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    CREATE OBJECT lo_log
      EXPORTING id = ls_request-id.
    lo_log->delete( ).
  ENDMETHOD.

  METHOD delete_tms_transport.
    TYPES: BEGIN OF ty_request,
             trkorr TYPE trkorr,
             system TYPE tmssysnam,
           END OF ty_request.
    DATA: lo_transport    TYPE REF TO /atrm/cl_transport,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_delete.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    CREATE OBJECT lo_transport
      EXPORTING trkorr = ls_request-trkorr.
    lo_transport->delete_from_tms_queue( system = ls_request-system ).
  ENDMETHOD.

  METHOD delete_transport.
    TYPES: BEGIN OF ty_request,
             trkorr TYPE trkorr,
           END OF ty_request.
    DATA: lo_transport    TYPE REF TO /atrm/cl_transport,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_delete.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    CREATE OBJECT lo_transport
      EXPORTING trkorr = ls_request-trkorr.
    lo_transport->delete( ).
  ENDMETHOD.

  METHOD dequeue_tr.
    TYPES: BEGIN OF ty_request,
             trkorr TYPE trkorr,
           END OF ty_request.
    DATA: lo_transport    TYPE REF TO /atrm/cl_transport,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_post.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    CREATE OBJECT lo_transport
      EXPORTING trkorr = ls_request-trkorr.
    lo_transport->dequeue( ).
  ENDMETHOD.

  METHOD execute_post_activity.
    TYPES: BEGIN OF ty_response,
             messages TYPE symsg_tab,
             execute  TYPE flag,
           END OF ty_response.
    DATA: lv_xpre     TYPE xstring,
          lv_pre      TYPE flag,
          lv_data     TYPE xstring,
          ls_response TYPE ty_response,
          lo_response TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_post.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    DATA(lo_entity) = NEW cl_rest_multipart_form_data( mo_request->get_entity( ) ).
    lo_entity->get_file( EXPORTING iv_name = 'pre'
                         IMPORTING ev_data = lv_xpre ).
    lv_pre = cl_bcs_convert=>xstring_to_string( EXPORTING iv_xstr = lv_xpre
                                                          iv_cp   = 1100 ).
    lo_entity->get_file( EXPORTING iv_name = 'data'
                         IMPORTING ev_data = lv_data ).

    IF lv_pre EQ 'X'.
      /atrm/cl_post_activity=>pre( EXPORTING data     = lv_data
                                   IMPORTING messages = ls_response-messages
                                             execute  = ls_response-execute ).
    ELSE.
      /atrm/cl_post_activity=>execute( EXPORTING data     = lv_data
                                       IMPORTING messages = ls_response-messages ).
    ENDIF.

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD forward_tr.
    TYPES: BEGIN OF ty_request,
             trkorr       TYPE trkorr,
             target       TYPE tmssysnam,
             source       TYPE tmssysnam,
             import_again TYPE flag,
           END OF ty_request.
    DATA: lo_transport    TYPE REF TO /atrm/cl_transport,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_post.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    CREATE OBJECT lo_transport
      EXPORTING trkorr = ls_request-trkorr.
    lo_transport->forward( EXPORTING target       = ls_request-target
                                     source       = ls_request-source
                                     import_again = ls_request-import_again ).
  ENDMETHOD.

  METHOD get_abapgit_source.
    TYPES: BEGIN OF ty_request,
             devclass TYPE devclass,
           END OF ty_request.
    DATA: lv_request_json TYPE string,
          ls_request      TYPE ty_request,
          lv_zip          TYPE xstring,
          lt_objects      TYPE /atrm/cl_abapgit=>tyt_ser_objs,
          lo_response     TYPE REF TO if_rest_multipart_entity,
          lo_zip          TYPE REF TO if_rest_entity,
          lo_objects      TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    /atrm/cl_abapgit=>serialize( EXPORTING devclass = ls_request-devclass
                                 IMPORTING zip      = lv_zip
                                           objects  = lt_objects ).

    lo_response ?= mo_response->create_entity( iv_multipart = 'X' ).
    lo_response->set_content_type( if_rest_media_type=>gc_multipart_mixed ).
    lo_zip = lo_response->create_entity( ).
    lo_objects = lo_response->create_entity( ).
    lo_zip->set_header_field( iv_name  = if_http_header_fields=>content_disposition
                              iv_value = 'attachment; name="zip"; filename="export.zip"' ).
    lo_zip->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_zip ).
    lo_zip->set_binary_data( lv_zip ).
    lo_objects->set_header_field( iv_name  = if_http_header_fields=>content_disposition
                                  iv_value = 'attachment; name="objects"' ).
    lo_objects->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_objects->set_string_data( /ui2/cl_json=>serialize( data        = lt_objects
                                                          pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD get_binary_file.
    TYPES: BEGIN OF ty_request,
             file_path TYPE string,
           END OF ty_request.
    DATA: lv_request_json TYPE string,
          ls_request      TYPE ty_request,
          lv_response     TYPE xstring,
          lo_response     TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    /atrm/cl_utilities=>get_binary_file( EXPORTING file_path = ls_request-file_path
                                         IMPORTING file      = lv_response ).

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_octet_stream ).
    lo_response->set_binary_data( lv_response ).
  ENDMETHOD.

  METHOD get_dest.
    TYPES: BEGIN OF ty_response,
             dest TYPE sy-sysid,
           END OF ty_response.
    DATA: ls_response TYPE ty_response,
          lo_response TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    ls_response-dest = /atrm/cl_utilities=>get_dest( get_request_rfcdest( ) ).

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD get_devclass_objs.
    TYPES: BEGIN OF ty_request,
             devclass TYPE devclass,
           END OF ty_request,
           BEGIN OF ty_response,
             tadir TYPE scts_tadir,
           END OF ty_response.
    DATA: lo_package      TYPE REF TO /atrm/cl_package,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request,
          ls_response     TYPE ty_response,
          lo_response     TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    CREATE OBJECT lo_package
      EXPORTING devclass = ls_request-devclass.
    lo_package->get_objects( IMPORTING tadir = ls_response-tadir ).

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD get_dir_trans.
    TYPES: BEGIN OF ty_response,
             dir_trans TYPE pfevalue,
           END OF ty_response.
    DATA: ls_response TYPE ty_response,
          lo_response TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    /atrm/cl_utilities=>get_dir_trans( IMPORTING dir_trans = ls_response-dir_trans ).

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD get_dot_abapgit.
    TYPES: BEGIN OF ty_request,
             devclass TYPE devclass,
           END OF ty_request.
    DATA: lv_request_json TYPE string,
          ls_request      TYPE ty_request,
          lv_response     TYPE xstring,
          lo_response     TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    lv_response = /atrm/cl_abapgit=>get_dot_abapgit( EXPORTING devclass = ls_request-devclass ).

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_xml ).
    lo_response->set_binary_data( lv_response ).
  ENDMETHOD.

  METHOD get_existing_objs_bulk.
    TYPES: BEGIN OF ty_request,
             objects TYPE /atrm/cl_rest_bulk=>tyt_tadir,
           END OF ty_request,
           BEGIN OF ty_response,
             tadir TYPE /atrm/cl_rest_bulk=>tyt_tadir,
           END OF ty_response.
    DATA: lv_request_json TYPE string,
          ls_request      TYPE ty_request,
          ls_response     TYPE ty_response,
          lo_response     TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    ls_response-tadir = /atrm/cl_rest_bulk=>get_existing_objs( it_tadir = ls_request-objects ).

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD get_file_sys.
    TYPES: BEGIN OF ty_response,
             file_sys TYPE filesys,
           END OF ty_response.
    DATA: ls_response TYPE ty_response,
          lo_response TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    /atrm/cl_utilities=>get_file_sys( IMPORTING file_sys = ls_response-file_sys ).

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD get_installed_packages.
    TYPES: BEGIN OF ty_request,
             package_name     TYPE /atrm/package_name,
             package_registry TYPE /atrm/package_registry,
           END OF ty_request,
           BEGIN OF ty_response,
             packages TYPE /atrm/packages_t,
           END OF ty_response.
    DATA: lv_request_json TYPE string,
          ls_request      TYPE ty_request,
          ls_response     TYPE ty_response,
          lo_response     TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    IF ls_request-package_name IS INITIAL.
      ls_response-packages = /atrm/cl_core=>get_installed_packages( ).
    ELSE.
      ls_response-packages = /atrm/cl_core=>get_installed_packages( package_name     = ls_request-package_name
                                                                    package_registry = ls_request-package_registry ).
    ENDIF.

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD get_objects_lock.
    TYPES: BEGIN OF ty_request,
             objects TYPE /atrm/cl_utilities=>tyt_tadir,
           END OF ty_request,
           BEGIN OF ty_response,
             locks TYPE /atrm/object_lock_t,
           END OF ty_response.
    DATA: lv_request_json TYPE string,
          ls_request      TYPE ty_request,
          ls_response     TYPE ty_response,
          lo_response     TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    ls_response-locks = /atrm/cl_utilities=>get_objs_locks( EXPORTING objects = ls_request-objects ).

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD get_object_dependencies.
    TYPES: BEGIN OF ty_request,
             object TYPE /atrm/object,
           END OF ty_request,
           BEGIN OF ty_response,
             dependencies TYPE /atrm/object_dependency_t,
           END OF ty_response.
    DATA: lo_transport    TYPE REF TO /atrm/cl_transport,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request,
          ls_response     TYPE ty_response,
          lo_response     TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    /atrm/cl_object_dispacher=>get( key = ls_request-object
      )->get_dependencies( IMPORTING dependencies = ls_response-dependencies ).

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD get_package_dependencies.
    TYPES: BEGIN OF ty_request,
             devclass TYPE devclass,
             incl_sub TYPE flag,
             log_id   TYPE /atrm/polling_id,
           END OF ty_request,
           BEGIN OF ty_response,
             dependencies TYPE /atrm/object_dependencies_t,
           END OF ty_response.
    DATA: lo_transport    TYPE REF TO /atrm/cl_transport,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request,
          ls_response     TYPE ty_response,
          lo_response     TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    ls_response-dependencies = /atrm/cl_object_dispacher=>get_package_dependencies(
                                 EXPORTING package  = ls_request-devclass
                                           incl_sub = ls_request-incl_sub
                                           log_id   = ls_request-log_id ).

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD get_request_json.
    rv_json = mo_request->get_entity( )->get_string_data( ).
  ENDMETHOD.

  METHOD get_request_rfcdest.
    " only users authorized to TRM can reach other systems through an RFC destination
    CALL FUNCTION '/ATRM/CHECK_AUTH'
      EXCEPTIONS trm_rfc_unauthorized = 1.
    IF sy-subrc = 0.
      rv_rfcdest = mo_request->get_uri_query_parameter( 'rfcdest' ).
    ENDIF.
    IF rv_rfcdest IS INITIAL.
      rv_rfcdest = 'NONE'.
    ENDIF.
  ENDMETHOD.

  METHOD get_transport_import_status.
    TYPES: BEGIN OF ty_request,
             trkorr TYPE trkorr,
             system TYPE tmssysnam,
           END OF ty_request,
           BEGIN OF ty_response,
             stat TYPE tpstat,
           END OF ty_response.
    DATA: lo_transport    TYPE REF TO /atrm/cl_transport,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request,
          ls_response     TYPE ty_response,
          lo_response     TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    CREATE OBJECT lo_transport
      EXPORTING trkorr = ls_request-trkorr.
    ls_response-stat = lo_transport->get_import_status( EXPORTING system = ls_request-system ).

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD get_transport_layer.
    TYPES: BEGIN OF ty_response,
             layer TYPE devlayer,
           END OF ty_response.
    DATA: ls_response TYPE ty_response,
          lo_response TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    /atrm/cl_utilities=>get_default_transport_layer( IMPORTING layer = ls_response-layer ).

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD get_transport_objs_bulk.
    TYPES: BEGIN OF ty_request,
             trkorr TYPE trkorr,
           END OF ty_request,
           BEGIN OF ty_response,
             tadir TYPE /atrm/cl_rest_bulk=>tyt_tadir,
           END OF ty_response.
    DATA: lv_request_json TYPE string,
          ls_request      TYPE ty_request,
          ls_response     TYPE ty_response,
          lo_response     TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    ls_response-tadir = /atrm/cl_rest_bulk=>get_transport_objs( iv_trkorr = ls_request-trkorr ).

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD get_tr_targets.
    TYPES: BEGIN OF ty_response,
             targets TYPE tarsystems,
           END OF ty_response.
    DATA: ls_response TYPE ty_response,
          lo_response TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    ls_response-targets = /atrm/cl_transport=>get_targets( ).

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD handle_request.
    DATA: lv_method           TYPE seocpdname,
          lv_status           TYPE i,
          lv_reason           TYPE string,
          lo_trm_exception    TYPE REF TO /atrm/cx_exception,
          lo_response         TYPE REF TO if_rest_entity,
          ls_message_response TYPE ty_message_response.

    lv_method = mo_request->get_uri_attribute( iv_name = 'METH' ).
    CONDENSE lv_method.
    TRANSLATE lv_method TO UPPER CASE.
    " like the standard RFC_SYSTEM_INFO, the system info doesn't require TRM authorization
    IF lv_method <> 'VERSION' AND lv_method <> 'GET_SYSTEM_INFO'.
      CALL FUNCTION '/ATRM/CHECK_AUTH'
        EXCEPTIONS trm_rfc_unauthorized = 1.
      lv_reason = 'TRM_RFC_UNAUTHORIZED'.
    ENDIF.
    IF sy-subrc <> 0.
      lv_status = cl_rest_status_code=>gc_client_error_unauthorized.
    ELSE.
      TRY.
          CLEAR lv_reason.
          CALL METHOD me->(lv_method)
            IMPORTING ev_status = lv_status
                      ev_reason = lv_reason.
          IF lv_status IS INITIAL.
            lv_status = cl_rest_status_code=>gc_success_ok.
          ENDIF.
        CATCH /atrm/cx_exception INTO lo_trm_exception.
          lv_status = cl_rest_status_code=>gc_server_error_internal.
          lv_reason = lo_trm_exception->reason( ).
        CATCH cx_root.
          lv_status = cl_rest_status_code=>gc_server_error_internal.
          lv_reason = 'METHOD_CALL_EXCEPTION'.
      ENDTRY.
    ENDIF.
    IF lv_status <> cl_rest_status_code=>gc_success_ok.
      lo_response = mo_response->create_entity( ).
      lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
      IF lo_trm_exception IS BOUND.
        ls_message_response-message = lo_trm_exception->message.
        ls_message_response-log     = lo_trm_exception->log( ).
      ELSE.
        MOVE-CORRESPONDING sy TO ls_message_response-message.
      ENDIF.
      lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_message_response
                                                             pretty_name = 'X' ) ).
    ENDIF.
    mo_response->set_status( lv_status ).
    mo_response->set_reason( lv_reason ).
  ENDMETHOD.

  METHOD if_rest_resource~delete.
    handle_request( ).
  ENDMETHOD.

  METHOD if_rest_resource~get.
    CHECK mo_request->get_uri_path( ) NE '/'.
    handle_request( ).
  ENDMETHOD.

  METHOD if_rest_resource~post.
    handle_request( ).
  ENDMETHOD.

  METHOD if_rest_resource~put.
    handle_request( ).
  ENDMETHOD.

  METHOD import_tr.
    TYPES: BEGIN OF ty_request,
             trkorr TYPE trkorr,
             system TYPE tmssysnam,
             test   TYPE flag,
           END OF ty_request,
           BEGIN OF ty_response,
             test_result TYPE /atrm/cl_transport=>ty_tp_result,
           END OF ty_response.
    DATA: lo_transport    TYPE REF TO /atrm/cl_transport,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request,
          ls_response     TYPE ty_response,
          lo_response     TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_post.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    CREATE OBJECT lo_transport
      EXPORTING trkorr = ls_request-trkorr.
    ls_response-test_result = lo_transport->import( EXPORTING system = ls_request-system
                                                              test   = ls_request-test ).

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD import_tr_multiple.
    TYPES: BEGIN OF ty_request,
             trkorr TYPE /atrm/trkorr_t,
             system TYPE tmssysnam,
             test   TYPE flag,
           END OF ty_request,
           BEGIN OF ty_response,
             test_result TYPE /atrm/cl_transport=>ty_tp_result,
           END OF ty_response.
    DATA: lo_transport    TYPE REF TO /atrm/cl_transport,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request,
          ls_response     TYPE ty_response,
          lo_response     TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_post.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    ls_response-test_result = /atrm/cl_transport=>import_multiple( EXPORTING transports = ls_request-trkorr
                                                                             system     = ls_request-system
                                                                             test       = ls_request-test ).

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD list_object_types.
    TYPES: BEGIN OF ty_response,
             object_text TYPE tr_object_texts,
           END OF ty_response.
    DATA: ls_response TYPE ty_response,
          lo_response TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    /atrm/cl_utilities=>get_supported_object_types( IMPORTING object_text = ls_response-object_text ).

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD ping.
    TYPES: BEGIN OF ty_response,
             return TYPE string,
           END OF ty_response.
    DATA: ls_response TYPE ty_response,
          lo_response TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    ls_response-return = 'PONG'.

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD read_log_polling.
    TYPES: BEGIN OF ty_request,
             id TYPE /atrm/polling_id,
           END OF ty_request,
           BEGIN OF ty_response,
             message TYPE /atrm/polling_last_msg,
           END OF ty_response.
    DATA: lo_log          TYPE REF TO /atrm/cl_log_polling,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request,
          ls_response     TYPE ty_response,
          lo_response     TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    CREATE OBJECT lo_log
      EXPORTING id = ls_request-id.
    ls_response-message = lo_log->last_message.

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD read_table.
    TYPES: tyt_tab512 TYPE STANDARD TABLE OF tab512 WITH DEFAULT KEY,
           BEGIN OF ty_request,
             query_table TYPE tabname,
             delimiter   TYPE so_text001,
             options     TYPE esh_t_co_rfcrt_options,
             fields      TYPE esh_t_co_rfcrt_fields,
             rowskips    TYPE soid-accnt,
             rowcount    TYPE soid-accnt,
           END OF ty_request,
           BEGIN OF ty_response,
             data    TYPE tyt_tab512,
             options TYPE esh_t_co_rfcrt_options,
             fields  TYPE esh_t_co_rfcrt_fields,
           END OF ty_response.
    DATA: lv_request_json TYPE string,
          ls_request      TYPE ty_request,
          lv_destination  TYPE rfcdest,
          ls_response     TYPE ty_response,
          lo_response     TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).
    lv_destination = get_request_rfcdest( ).

    CALL FUNCTION 'RFC_READ_TABLE' DESTINATION lv_destination
      EXPORTING  query_table        = ls_request-query_table
                 delimiter          = ls_request-delimiter
                 rowskips           = ls_request-rowskips
                 rowcount           = ls_request-rowcount
      TABLES     options            = ls_request-options
                 fields             = ls_request-fields
                 data               = ls_response-data
      EXCEPTIONS table_without_data = 1
                 OTHERS             = 2.
    IF sy-subrc EQ 0.
      ls_response-options = ls_request-options.
      ls_response-fields  = ls_request-fields.
      lo_response = mo_response->create_entity( ).
      lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
      lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                             pretty_name = 'X' ) ).
    ELSEIF sy-subrc EQ 1.
      ev_status = cl_rest_status_code=>gc_server_error_internal.
      ev_reason = 'TABLE_WITHOUT_DATA'.
    ELSE.
      ev_status = cl_rest_status_code=>gc_server_error_internal.
    ENDIF.
  ENDMETHOD.

  METHOD read_tms_queue.
    TYPES: BEGIN OF ty_request,
             target TYPE tmssysnam,
           END OF ty_request,
           BEGIN OF ty_response,
             requests TYPE tmsiqreqs,
           END OF ty_response.
    DATA: lv_request_json TYPE string,
          ls_request      TYPE ty_request,
          ls_response     TYPE ty_response,
          lo_response     TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    /atrm/cl_transport=>read_queue( EXPORTING target   = ls_request-target
                                    IMPORTING requests = ls_response-requests ).

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD refresh_tms_transport_txt.
    TYPES: BEGIN OF ty_request,
             trkorr TYPE trkorr,
           END OF ty_request.
    DATA: lo_transport    TYPE REF TO /atrm/cl_transport,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_delete.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    CREATE OBJECT lo_transport
      EXPORTING trkorr = ls_request-trkorr.
    lo_transport->refresh_tms_txt( ).
  ENDMETHOD.

  METHOD release_tr.
    TYPES: BEGIN OF ty_request,
             trkorr TYPE trkorr,
             lock   TYPE flag,
           END OF ty_request,
           BEGIN OF ty_response,
             messages TYPE ctsgerrmsgs,
           END OF ty_response.
    DATA: lo_transport    TYPE REF TO /atrm/cl_transport,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request,
          ls_response     TYPE ty_response,
          lo_response     TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_post.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    CREATE OBJECT lo_transport
      EXPORTING trkorr = ls_request-trkorr.
    lo_transport->release( EXPORTING lock     = ls_request-lock
                           IMPORTING messages = ls_response-messages ).

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD remove_tr_comments.
    TYPES: BEGIN OF ty_request,
             trkorr TYPE trkorr,
             object TYPE trobjtype,
           END OF ty_request.
    DATA: lo_transport    TYPE REF TO /atrm/cl_transport,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_delete.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    CREATE OBJECT lo_transport
      EXPORTING trkorr = ls_request-trkorr.
    lo_transport->remove_comments( object = ls_request-object ).
  ENDMETHOD.

  METHOD lock_tr_objects.
    TYPES: BEGIN OF ty_request,
             trkorr TYPE trkorr,
           END OF ty_request.
    DATA: lo_transport    TYPE REF TO /atrm/cl_transport,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_post.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    CREATE OBJECT lo_transport
      EXPORTING trkorr = ls_request-trkorr.
    lo_transport->lock( ).
  ENDMETHOD.

  METHOD rename_transport_request.
    TYPES: BEGIN OF ty_request,
             trkorr  TYPE trkorr,
             as4text TYPE as4text,
           END OF ty_request.
    DATA: lo_transport    TYPE REF TO /atrm/cl_transport,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_post.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    CREATE OBJECT lo_transport
      EXPORTING trkorr = ls_request-trkorr.
    lo_transport->rename( EXPORTING as4text = ls_request-as4text ).
  ENDMETHOD.

  METHOD repository_environment.
    TYPES: BEGIN OF ty_request,
             obj_type    TYPE seu_obj,
             object_name TYPE sobj_name,
           END OF ty_request,
           BEGIN OF ty_response,
             environment_tab TYPE tyt_senvi,
           END OF ty_response.
    DATA: lv_request_json TYPE string,
          ls_request      TYPE ty_request,
          lv_destination  TYPE rfcdest,
          ls_response     TYPE ty_response,
          lo_response     TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).
    lv_destination = get_request_rfcdest( ).

    CALL FUNCTION 'REPOSITORY_ENVIRONMENT_RFC' DESTINATION lv_destination
      EXPORTING  obj_type        = ls_request-obj_type
                 object_name     = ls_request-object_name
      TABLES     environment_tab = ls_response-environment_tab
      EXCEPTIONS OTHERS          = 1.
    IF sy-subrc <> 0.
      ev_status = cl_rest_status_code=>gc_server_error_internal.
    ELSE.
      lo_response = mo_response->create_entity( ).
      lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
      lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                             pretty_name = 'X' ) ).
    ENDIF.
  ENDMETHOD.

  METHOD set_install_devc.
    TYPES: BEGIN OF ty_request,
             package        TYPE /atrm/packages,
             package_exists TYPE flag,
             installdevc    TYPE /atrm/cl_utilities=>tyt_installdevc,
             installtr      TYPE /atrm/cl_utilities=>tyt_installtr,
           END OF ty_request.
    DATA: lv_request_json TYPE string,
          ls_request      TYPE ty_request,
          lo_utilities    TYPE REF TO /atrm/cl_utilities.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_put.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    IF ls_request-package-package_name IS NOT INITIAL.
      CREATE OBJECT lo_utilities.
      lo_utilities->restore_install_metadata( EXPORTING package        = ls_request-package
                                                        package_exists = ls_request-package_exists
                                                        installdevc    = ls_request-installdevc
                                                        installtr      = ls_request-installtr ).
    ELSE.
      /atrm/cl_utilities=>add_install_devclass( EXPORTING installdevc = ls_request-installdevc ).
    ENDIF.
  ENDMETHOD.

  METHOD set_transport_doc.
    TYPES: BEGIN OF ty_request,
             trkorr TYPE trkorr,
             doc    TYPE /atrm/cl_transport=>tyt_tline,
           END OF ty_request.
    DATA: lo_transport    TYPE REF TO /atrm/cl_transport,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_put.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    CREATE OBJECT lo_transport
      EXPORTING trkorr = ls_request-trkorr.
    lo_transport->set_documentation( EXPORTING doc = ls_request-doc ).
  ENDMETHOD.

  METHOD tadir_interface.
    TYPES: BEGIN OF ty_request,
             pgmid       TYPE pgmid,
             object      TYPE trobjtype,
             obj_name    TYPE sobj_name,
             devclass    TYPE devclass,
             srcsystem   TYPE srcsystem,
             author      TYPE responsibl,
             set_genflag TYPE genflag,
           END OF ty_request.
    DATA: lv_request_json TYPE string,
          ls_request      TYPE ty_request.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_post.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    /atrm/cl_utilities=>tadir_interface( EXPORTING pgmid     = ls_request-pgmid
                                                   object    = ls_request-object
                                                   objname   = ls_request-obj_name
                                                   devclass  = ls_request-devclass
                                                   srcsystem = ls_request-srcsystem
                                                   author    = ls_request-author
                                                   genflag   = ls_request-set_genflag ).
  ENDMETHOD.

  METHOD tdevc_interface.
    TYPES: BEGIN OF ty_request,
             devclass    TYPE devclass,
             parentcl    TYPE devclass,
             rm_parentcl TYPE flag,
             devlayer    TYPE devlayer,
           END OF ty_request.
    DATA: lo_package      TYPE REF TO /atrm/cl_package,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_post.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    CREATE OBJECT lo_package
      EXPORTING devclass = ls_request-devclass.
    lo_package->interface( EXPORTING parentcl    = ls_request-parentcl
                                     rm_parentcl = ls_request-rm_parentcl
                                     devlayer    = ls_request-devlayer ).
  ENDMETHOD.

  METHOD tr_copy.
    TYPES: BEGIN OF ty_request,
             from TYPE trkorr,
             to   TYPE trkorr,
             doc  TYPE trparflag,
           END OF ty_request.
    DATA: lo_transport    TYPE REF TO /atrm/cl_transport,
          lv_request_json TYPE string,
          ls_request      TYPE ty_request.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_post.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    CREATE OBJECT lo_transport
      EXPORTING trkorr = ls_request-to.
    lo_transport->copy( EXPORTING trkorr = ls_request-from
                                  doc    = ls_request-doc ).
  ENDMETHOD.

  METHOD update_trm_package_data.
    DATA: lv_xrequest_json TYPE xstring,
          lv_request_json  TYPE string,
          lv_manifest      TYPE xstring,
          ls_request       TYPE /atrm/packages.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_post.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    DATA(lo_entity) = NEW cl_rest_multipart_form_data( mo_request->get_entity( ) ).
    lo_entity->get_file( EXPORTING iv_name = 'data'
                         IMPORTING ev_data = lv_xrequest_json ).
    lv_request_json = cl_bcs_convert=>xstring_to_string( EXPORTING iv_xstr = lv_xrequest_json
                                                                   iv_cp   = 1100 ).
    lo_entity->get_file( EXPORTING iv_name = 'manifest'
                         IMPORTING ev_data = lv_manifest ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).
    ls_request-manifest = lv_manifest.

    /atrm/cl_utilities=>update_package( package = ls_request ).
  ENDMETHOD.

  METHOD version.
    TYPES: BEGIN OF ty_response,
             server_version TYPE string,
             rest_version   TYPE string,
           END OF ty_response.
    DATA: ls_response TYPE ty_response,
          lo_response TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    ls_response-server_version = /atrm/if_server=>version.
    ls_response-rest_version   = /atrm/if_rest=>version.

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD write_binary_file.
    DATA: lv_file_path  TYPE string,
          lv_xfile_path TYPE xstring,
          lv_file       TYPE xstring.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_post.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    DATA(lo_entity) = NEW cl_rest_multipart_form_data( mo_request->get_entity( ) ).
    lo_entity->get_file( EXPORTING iv_name = 'file_path'
                         IMPORTING ev_data = lv_xfile_path ).
    lv_file_path = cl_bcs_convert=>xstring_to_string( EXPORTING iv_xstr = lv_xfile_path
                                                                iv_cp   = 1100 ).
    lo_entity->get_file( EXPORTING iv_name = 'file'
                         IMPORTING ev_data = lv_file ).

    /atrm/cl_utilities=>write_binary_file( EXPORTING file_path = lv_file_path
                                                     file      = lv_file ).
  ENDMETHOD.

  METHOD get_transport_entries.
    TYPES: BEGIN OF ty_request,
             trkorr TYPE trkorr,
           END OF ty_request,
           BEGIN OF ty_response,
             e071   TYPE /atrm/cl_transport=>tyt_e071,
             tadir  TYPE scts_tadir,
             tdevc  TYPE /atrm/cl_core=>tyt_tdevc,
             tdevct TYPE /atrm/cl_core=>tyt_tdevct,
           END OF ty_response.
    DATA lv_request_json TYPE string.
    DATA ls_request      TYPE ty_request.
    DATA ls_response     TYPE ty_response.
    DATA lo_response     TYPE REF TO if_rest_entity.
    DATA lo_transport    TYPE REF TO /atrm/cl_transport.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    CREATE OBJECT lo_transport
      EXPORTING trkorr = ls_request-trkorr.
    lo_transport->get_entries( IMPORTING e071   = ls_response-e071
                                         tadir  = ls_response-tadir
                                         tdevc  = ls_response-tdevc
                                         tdevct = ls_response-tdevct ).

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD acquire_act_locks.
    TYPES: BEGIN OF ty_request,
             owner_token TYPE sysuuid_c32,
             action_name TYPE char40,
             keys        TYPE /atrm/act_lock_t,
           END OF ty_request.
    DATA: ls_request TYPE ty_request,
          lv_json    TYPE string.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_post.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.
    lv_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_json
                               CHANGING  data = ls_request ).
    /atrm/cl_action_lock=>acquire( it_keys        = ls_request-keys
                                   iv_owner_token = ls_request-owner_token
                                   iv_action_name = ls_request-action_name ).
  ENDMETHOD.

  METHOD release_act_locks.
    TYPES: BEGIN OF ty_request,
             owner_token TYPE sysuuid_c32,
             keys        TYPE /atrm/act_lock_t,
           END OF ty_request.
    DATA: ls_request TYPE ty_request,
          lv_json    TYPE string.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_post.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.
    lv_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_json
                               CHANGING  data = ls_request ).
    /atrm/cl_action_lock=>release( it_keys        = ls_request-keys
                                   iv_owner_token = ls_request-owner_token ).
  ENDMETHOD.

  METHOD set_install_tr.
    TYPES: BEGIN OF ty_request,
             package_name     TYPE /atrm/package_name,
             package_registry TYPE /atrm/package_registry,
             installtr        TYPE /atrm/cl_utilities=>tyt_installtr,
           END OF ty_request.
    DATA: lv_request_json TYPE string,
          ls_request      TYPE ty_request.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_put.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    /atrm/cl_utilities=>set_install_transports( EXPORTING package_name     = ls_request-package_name
                                                          package_registry = ls_request-package_registry
                                                          installtr        = ls_request-installtr ).
  ENDMETHOD.

  METHOD delete_install_devc.
    TYPES: BEGIN OF ty_request,
             installdevc TYPE /atrm/cl_utilities=>tyt_installdevc,
           END OF ty_request.
    DATA: lv_request_json TYPE string,
          ls_request      TYPE ty_request.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_delete.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    /atrm/cl_utilities=>delete_install_devclass( EXPORTING installdevc = ls_request-installdevc ).
  ENDMETHOD.

  METHOD get_transport_layers.
    TYPES: BEGIN OF ty_request,
             target TYPE tarsystem,
           END OF ty_request,
           BEGIN OF ty_response,
             layers TYPE /atrm/devlayer_t,
           END OF ty_response.
    DATA: lv_request_json TYPE string,
          ls_request      TYPE ty_request,
          ls_response     TYPE ty_response,
          lo_response     TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    lv_request_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_request_json
                               CHANGING  data = ls_request ).

    ls_response-layers = /atrm/cl_transport=>get_transport_layers( ls_request-target ).

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD get_system_info.
    TYPES: BEGIN OF ty_response,
             dest           TYPE rfcsi-rfcsysid,
             db_system      TYPE rfcsi-rfcdbsys,
             kernel_release TYPE rfcsi-rfckernrl,
           END OF ty_response.
    DATA: lv_rfcdest  TYPE rfcdest,
          ls_rfcsi    TYPE rfcsi,
          ls_response TYPE ty_response,
          lo_response TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    " like RFC_SYSTEM_INFO over RFC, it describes the system TRM works on: the RFC destination
    " is honored without TRM authorization, so the system ID can be read by any user
    lv_rfcdest = mo_request->get_uri_query_parameter( 'rfcdest' ).
    IF lv_rfcdest IS INITIAL.
      lv_rfcdest = 'NONE'.
    ENDIF.
    CALL FUNCTION 'RFC_SYSTEM_INFO' DESTINATION lv_rfcdest
      IMPORTING  rfcsi_export = ls_rfcsi
      EXCEPTIONS OTHERS       = 1.
    IF sy-subrc <> 0.
      /atrm/cx_exception=>raise( ).
    ENDIF.
    ls_response-dest           = ls_rfcsi-rfcsysid.
    ls_response-db_system      = ls_rfcsi-rfcdbsys.
    ls_response-kernel_release = ls_rfcsi-rfckernrl.

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.

  METHOD log_action_start.
    TYPES: BEGIN OF ty_request,
             action_id        TYPE /atrm/log_action_id,
             session_id       TYPE /atrm/log_session_id,
             parent_action_id TYPE /atrm/log_action_id,
             action_name      TYPE /atrm/log_action_name,
             package_name     TYPE /atrm/package_name,
             package_registry TYPE /atrm/package_registry,
             version          TYPE /atrm/log_version,
           END OF ty_request.
    DATA: ls_request TYPE ty_request,
          lv_json    TYPE string.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_post.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.
    lv_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_json
                               CHANGING  data = ls_request ).
    /atrm/cl_action_log=>start_action( iv_action_id        = ls_request-action_id
                                       iv_session_id       = ls_request-session_id
                                       iv_parent_action_id = ls_request-parent_action_id
                                       iv_action_name      = ls_request-action_name
                                       iv_package_name     = ls_request-package_name
                                       iv_package_registry = ls_request-package_registry
                                       iv_version          = ls_request-version ).
  ENDMETHOD.

  METHOD log_action_end.
    TYPES: BEGIN OF ty_request,
             action_id TYPE /atrm/log_action_id,
             status    TYPE /atrm/log_status,
             version   TYPE /atrm/log_version,
           END OF ty_request.
    DATA: ls_request TYPE ty_request,
          lv_json    TYPE string.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_post.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.
    lv_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_json
                               CHANGING  data = ls_request ).
    /atrm/cl_action_log=>end_action( iv_action_id = ls_request-action_id
                                     iv_status    = ls_request-status
                                     iv_version   = ls_request-version ).
  ENDMETHOD.

  METHOD log_tr_events.
    TYPES: BEGIN OF ty_request,
             action_id TYPE /atrm/log_action_id,
             events    TYPE /atrm/log_evt_in_t,
           END OF ty_request.
    DATA: ls_request TYPE ty_request,
          lv_json    TYPE string.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_post.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.
    lv_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_json
                               CHANGING  data = ls_request ).
    /atrm/cl_action_log=>add_events( iv_action_id = ls_request-action_id
                                     it_events    = ls_request-events ).
  ENDMETHOD.

  METHOD log_action_output.
    TYPES: BEGIN OF ty_request,
             action_id TYPE /atrm/log_action_id,
             lines     TYPE /atrm/log_out_t,
           END OF ty_request.
    DATA: ls_request TYPE ty_request,
          lv_json    TYPE string.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_post.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.
    lv_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_json
                               CHANGING  data = ls_request ).
    /atrm/cl_action_output=>add_lines( iv_action_id = ls_request-action_id
                                       it_lines     = ls_request-lines ).
  ENDMETHOD.

  METHOD reset_table_buffer.
    TYPES: BEGIN OF ty_request,
             tabname TYPE tabname,
           END OF ty_request.
    DATA: ls_request TYPE ty_request,
          lv_json    TYPE string.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_post.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.
    lv_json = get_request_json( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_json
                               CHANGING  data = ls_request ).
    /atrm/cl_utilities=>reset_table_buffer( ls_request-tabname ).
  ENDMETHOD.

  METHOD get_client.
    TYPES: BEGIN OF ty_response,
             client     TYPE mandt,
             cccoractiv TYPE cccoractiv,
           END OF ty_response.
    DATA: ls_response TYPE ty_response,
          lo_response TYPE REF TO if_rest_entity.

    IF mo_request->get_method( ) <> if_rest_message=>gc_method_get.
      ev_status = cl_rest_status_code=>gc_client_error_meth_not_allwd.
      RETURN.
    ENDIF.

    " the client of this system, not of the RFC destination: transports are created and changed here
    /atrm/cl_utilities=>get_client( IMPORTING client     = ls_response-client
                                              cccoractiv = ls_response-cccoractiv ).

    lo_response = mo_response->create_entity( ).
    lo_response->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    lo_response->set_string_data( /ui2/cl_json=>serialize( data        = ls_response
                                                           pretty_name = 'X' ) ).
  ENDMETHOD.
ENDCLASS.
