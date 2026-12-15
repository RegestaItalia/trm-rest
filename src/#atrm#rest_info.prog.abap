REPORT /atrm/rest_info LINE-SIZE 200.

CONSTANTS gc_service TYPE icfname VALUE 'ZTRMSERVER'.

CLASS lcl_report DEFINITION FINAL.
  PUBLIC SECTION.
    METHODS run.

  PRIVATE SECTION.
    TYPES ty_light TYPE c LENGTH 1.
    TYPES: BEGIN OF ty_node,
             icf_name   TYPE icfname,
             icfparguid TYPE icfparguid,
             icfnodguid TYPE icfnodguid,
             icfactive  TYPE icfactive,
           END OF ty_node,
           tyt_node TYPE STANDARD TABLE OF ty_node WITH DEFAULT KEY.

    CONSTANTS: gc_ok   TYPE ty_light VALUE 'G',
               gc_warn TYPE ty_light VALUE 'Y',
               gc_err  TYPE ty_light VALUE 'R',
               gc_info TYPE ty_light VALUE 'I'.
    CONSTANTS gc_root_guid TYPE icfparguid VALUE 'FFFFFFFFFFFFFFFFFFFFFFFFF'.
    CONSTANTS gc_box_width TYPE i          VALUE 120.

    TYPES: BEGIN OF ty_line,
             is_header TYPE abap_bool,
             light     TYPE ty_light,
             text      TYPE string,
             value     TYPE string,
           END OF ty_line,
           tyt_line TYPE STANDARD TABLE OF ty_line WITH DEFAULT KEY.

    DATA mv_endpoint       TYPE string.
    DATA mv_errors         TYPE i.
    DATA mv_warnings       TYPE i.
    DATA ms_node           TYPE ty_node.
    DATA mt_lines          TYPE tyt_line.
    DATA mv_endpoint_error TYPE string.

    METHODS header
      IMPORTING iv_text TYPE csequence.

    METHODS line
      IMPORTING iv_light TYPE ty_light
                iv_text  TYPE csequence
                iv_value TYPE csequence OPTIONAL.

    METHODS system_info.
    METHODS endpoint.
    METHODS icf_node.
    METHODS icf_handler.
    METHODS icf_runtime.
    METHODS icm.
    METHODS authorization.

    METHODS selftest_internal.
    METHODS selftest_network.

    METHODS get_icon
      IMPORTING iv_light       TYPE ty_light
      RETURNING VALUE(rv_icon) TYPE icon_d.

    METHODS write_overview.
    METHODS write_details.
ENDCLASS.


CLASS lcl_report IMPLEMENTATION.
  METHOD run.
    system_info( ).
    endpoint( ).
    icf_node( ).
    icf_handler( ).
    icf_runtime( ).
    icm( ).
    authorization( ).
    selftest_internal( ).
    selftest_network( ).
    write_overview( ).
    write_details( ).
  ENDMETHOD.

  METHOD header.
    DATA ls_line TYPE ty_line.

    ls_line-is_header = abap_true.
    ls_line-text      = iv_text.
    APPEND ls_line TO mt_lines.
  ENDMETHOD.

  METHOD line.
    DATA ls_line TYPE ty_line.

    CASE iv_light.
      WHEN gc_warn.
        mv_warnings = mv_warnings + 1.
      WHEN gc_err.
        mv_errors = mv_errors + 1.
    ENDCASE.
    ls_line-light = iv_light.
    ls_line-text  = iv_text.
    ls_line-value = iv_value.
    APPEND ls_line TO mt_lines.
  ENDMETHOD.

  METHOD get_icon.
    CASE iv_light.
      WHEN gc_ok.
        rv_icon = icon_green_light.
      WHEN gc_warn.
        rv_icon = icon_yellow_light.
      WHEN gc_err.
        rv_icon = icon_red_light.
      WHEN OTHERS.
        rv_icon = icon_information.
    ENDCASE.
  ENDMETHOD.

  METHOD system_info.
    DATA lv_value TYPE string.

    header( 'System' ).
    CONCATENATE sy-sysid '/' sy-mandt INTO lv_value.
    line( iv_light = gc_info
          iv_text  = 'System / client'
          iv_value = lv_value ).
    line( iv_light = gc_info
          iv_text  = 'Application server'
          iv_value = sy-host ).
    line( iv_light = gc_info
          iv_text  = 'Current user'
          iv_value = sy-uname ).
  ENDMETHOD.

  METHOD endpoint.
    DATA lo_exc TYPE REF TO /atrm/cx_exception.

    " the endpoint itself is shown in the overview box
    TRY.
        mv_endpoint = /atrm/cl_utilities=>get_http_base_url( service = 'ztrmserver' ).
      CATCH /atrm/cx_exception INTO lo_exc.
        mv_endpoint_error = lo_exc->get_text( ).
        header( 'REST endpoint' ).
        line( iv_light = gc_err
              iv_text  = 'Endpoint could not be determined'
              iv_value = mv_endpoint_error ).
    ENDTRY.
  ENDMETHOD.

  METHOD icf_node.
    DATA: lv_host_guid TYPE icfnodguid,
          lv_parguid   TYPE icfparguid,
          lv_path      TYPE string,
          lv_name      TYPE string,
          ls_node      TYPE ty_node,
          lt_path      TYPE tyt_node.

    header( 'ICF service node (SICF)' ).

    SELECT SINGLE icfnodguid FROM icfservice
      INTO lv_host_guid
      WHERE icf_name   = 'DEFAULT_HOST'
        AND icfparguid = gc_root_guid.
    IF sy-subrc <> 0.
      line( iv_light = gc_err
            iv_text  = 'Virtual host DEFAULT_HOST not found' ).
      RETURN.
    ENDIF.

    SELECT SINGLE icf_name icfparguid icfnodguid
      FROM icfservice
      INTO CORRESPONDING FIELDS OF ms_node
      WHERE icf_name   = gc_service
        AND icfparguid = lv_host_guid.
    IF sy-subrc <> 0.
      line( iv_light = gc_err
            iv_text  = 'Service node not found'
            iv_value = '/default_host/ztrmserver' ).
      RETURN.
    ENDIF.

    " walk the path up to the virtual host: every node must be active
    ls_node = ms_node.
    DO 20 TIMES.
      SELECT SINGLE icfactive FROM icfservloc
        INTO ls_node-icfactive
        WHERE icf_name   = ls_node-icf_name
          AND icfparguid = ls_node-icfparguid.
      IF sy-subrc <> 0.
        CLEAR ls_node-icfactive.
      ENDIF.
      INSERT ls_node INTO lt_path INDEX 1.
      IF ls_node-icfparguid = gc_root_guid.
        EXIT.
      ENDIF.
      lv_parguid = ls_node-icfparguid.
      CLEAR ls_node.
      SELECT SINGLE icf_name icfparguid icfnodguid
        FROM icfservice
        INTO CORRESPONDING FIELDS OF ls_node
        WHERE icfnodguid = lv_parguid.
      IF sy-subrc <> 0.
        EXIT.
      ENDIF.
    ENDDO.

    LOOP AT lt_path INTO ls_node.
      lv_name = ls_node-icf_name.
      TRANSLATE lv_name TO LOWER CASE.
      CONCATENATE lv_path '/' lv_name INTO lv_path.
      IF ls_node-icfactive = abap_true.
        line( iv_light = gc_ok
              iv_text  = lv_path
              iv_value = 'Active' ).
      ELSE.
        line( iv_light = gc_err
              iv_text  = lv_path
              iv_value = 'Inactive: activate the node in transaction SICF' ).
      ENDIF.
      IF ls_node-icf_name = ms_node-icf_name AND ls_node-icfparguid = ms_node-icfparguid.
        ms_node-icfactive = ls_node-icfactive.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD icf_handler.
    TYPES: BEGIN OF ty_handler,
             icforder   TYPE icforder,
             icfhandler TYPE icf_hand,
           END OF ty_handler.
    DATA: lt_handler TYPE STANDARD TABLE OF ty_handler WITH DEFAULT KEY,
          ls_handler TYPE ty_handler,
          lo_type    TYPE REF TO cl_abap_typedescr,
          lo_class   TYPE REF TO cl_abap_classdescr,
          lo_intf    TYPE REF TO cl_abap_intfdescr.

    IF ms_node-icfnodguid IS INITIAL.
      RETURN.
    ENDIF.

    header( 'ICF handler list' ).

    SELECT icforder icfhandler FROM icfhandler
      INTO TABLE lt_handler
      WHERE icf_name   = ms_node-icf_name
        AND icfparguid = ms_node-icfparguid
      ORDER BY icforder.
    IF lt_handler IS INITIAL.
      line( iv_light = gc_err
            iv_text  = 'No handler class assigned to the service' ).
      RETURN.
    ENDIF.

    LOOP AT lt_handler INTO ls_handler.
      cl_abap_typedescr=>describe_by_name( EXPORTING  p_name         = ls_handler-icfhandler
                                           RECEIVING  p_descr_ref    = lo_type
                                           EXCEPTIONS type_not_found = 1
                                                      OTHERS         = 2 ).
      IF sy-subrc <> 0 OR lo_type->kind <> cl_abap_typedescr=>kind_class.
        line( iv_light = gc_err
              iv_text  = ls_handler-icfhandler
              iv_value = 'Class does not exist or is not active' ).
        CONTINUE.
      ENDIF.
      lo_class ?= lo_type.
      lo_class->get_interface_type( EXPORTING  p_name              = 'IF_HTTP_EXTENSION'
                                    RECEIVING  p_descr_ref         = lo_intf
                                    EXCEPTIONS interface_not_found = 1
                                               OTHERS              = 2 ).
      IF sy-subrc <> 0.
        line( iv_light = gc_err
              iv_text  = ls_handler-icfhandler
              iv_value = 'Class does not implement IF_HTTP_EXTENSION' ).
      ELSE.
        line( iv_light = gc_ok
              iv_text  = ls_handler-icfhandler
              iv_value = 'Class exists and is active' ).
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD icf_runtime.
    DATA: lv_hostnumber TYPE icfhostnum,
          lv_hostnr     TYPE i,
          lv_url        TYPE string VALUE '/ztrmserver',
          ls_login      TYPE icflogin,
          lv_value      TYPE string.

    header( 'ICF runtime resolution and logon' ).

    SELECT SINGLE hostnumber FROM icfvirhost
      INTO lv_hostnumber
      WHERE icf_name = 'DEFAULT_HOST'
        AND protocol = 'HTTP'.
    IF sy-subrc <> 0.
      CLEAR lv_hostnumber.
    ENDIF.
    lv_hostnr = lv_hostnumber.

    CALL FUNCTION 'HTTP_GET_HANDLER_LIST'
      EXPORTING  url                 = lv_url
                 hostnumber          = lv_hostnr
                 enable_statistic    = 0
      IMPORTING  actlogin            = ls_login
      EXCEPTIONS no_virtual_host     = 1
                 host_inactive       = 2
                 empty_url           = 3
                 empty_url_component = 4
                 wrong_url           = 5
                 url_no_handler      = 6
                 service_inactive    = 7
                 cyclic_alias_error  = 8
                 broken_alias_error  = 9
                 OTHERS              = 10.
    CASE sy-subrc.
      WHEN 0.
        lv_value = 'OK'.
      WHEN 1.
        lv_value = 'Virtual host not found'.
      WHEN 2.
        lv_value = 'Virtual host inactive'.
      WHEN 3 OR 4 OR 5.
        lv_value = 'Invalid URL'.
      WHEN 6.
        lv_value = 'No handler found for the URL'.
      WHEN 7.
        lv_value = 'Service (or a parent node) is inactive'.
      WHEN 8 OR 9.
        lv_value = 'Alias error'.
      WHEN OTHERS.
        lv_value = 'Unknown error'.
    ENDCASE.
    IF sy-subrc <> 0.
      line( iv_light = gc_err
            iv_text  = 'URL /ztrmserver resolution'
            iv_value = lv_value ).
      RETURN.
    ENDIF.
    line( iv_light = gc_ok
          iv_text  = 'URL /ztrmserver resolution'
          iv_value = lv_value ).

    IF ls_login-protsec = 'S' OR ls_login-protsec = 'X'.
      line( iv_light = gc_info
            iv_text  = 'Security requirement'
            iv_value = 'SSL (HTTPS only)' ).
    ELSE.
      line( iv_light = gc_info
            iv_text  = 'Security requirement'
            iv_value = 'Standard (HTTP and HTTPS)' ).
    ENDIF.

    IF ls_login-icf_user IS NOT INITIAL.
      CONCATENATE ls_login-icf_user 'client' ls_login-icf_mandt
                  '- every caller runs as this user' INTO lv_value SEPARATED BY space.
      line( iv_light = gc_warn
            iv_text  = 'Fixed logon user configured'
            iv_value = lv_value ).
    ELSE.
      line( iv_light = gc_ok
            iv_text  = 'Logon'
            iv_value = 'Caller credentials (no fixed user)' ).
    ENDIF.
  ENDMETHOD.

  METHOD icm.
    DATA: ls_info   TYPE icm_info,
          lt_serv   TYPE STANDARD TABLE OF icm_sinfo2,
          ls_serv   TYPE icm_sinfo2,
          lv_text   TYPE string,
          lv_value  TYPE string,
          lv_active TYPE i,
          lv_first  TYPE i,
          ls_line   TYPE ty_line.

    header( 'ICM (SMICM)' ).

    CALL FUNCTION 'ICM_GET_INFO2'
      IMPORTING  info_data          = ls_info
      TABLES     servlist           = lt_serv
      EXCEPTIONS icm_error          = 1
                 icm_timeout        = 2
                 icm_not_authorized = 3
                 OTHERS             = 4.
    CASE sy-subrc.
      WHEN 0.
      WHEN 3.
        line( iv_light = gc_warn
              iv_text  = 'ICM status'
              iv_value = 'Not authorized to read ICM data (S_ADMI_FCD)' ).
        RETURN.
      WHEN OTHERS.
        line( iv_light = gc_err
              iv_text  = 'ICM status'
              iv_value = 'ICM not reachable' ).
        RETURN.
    ENDCASE.

    " ls_info-status is not reliable (it can be 0 on a running ICM):
    " ICM is considered up when it has at least one active HTTP/HTTPS service
    lv_first = lines( mt_lines ) + 1.
    " protocols 1 = HTTP, 2 = HTTPS (see include ICMDEF)
    LOOP AT lt_serv INTO ls_serv WHERE protocol = 1 OR protocol = 2.
      IF ls_serv-protocol = 1.
        lv_text = 'HTTP'.
      ELSE.
        lv_text = 'HTTPS'.
      ENDIF.
      CONCATENATE lv_text 'port' ls_serv-service INTO lv_text SEPARATED BY space.
      lv_value = ls_serv-hostname.
      IF lv_value IS INITIAL.
        lv_value = 'all hosts'.
      ENDIF.
      IF ls_serv-active IS NOT INITIAL AND ls_serv-active <> '0'.
        lv_active = lv_active + 1.
        CONCATENATE 'Active (' lv_value ')' INTO lv_value.
        line( iv_light = gc_ok
              iv_text  = lv_text
              iv_value = lv_value ).
      ELSE.
        " an unused port is not a problem: informational only
        CONCATENATE 'Inactive (' lv_value ')' INTO lv_value.
        line( iv_light = gc_info
              iv_text  = lv_text
              iv_value = lv_value ).
      ENDIF.
    ENDLOOP.
    IF lv_active = 0.
      line( iv_light = gc_err
            iv_text  = 'ICM status'
            iv_value = 'No active HTTP/HTTPS service in ICM' ).
    ELSE.
      ls_line-light = gc_ok.
      ls_line-text  = 'ICM status'.
      ls_line-value = 'Running'.
      INSERT ls_line INTO mt_lines INDEX lv_first.
    ENDIF.
  ENDMETHOD.

  METHOD authorization.
    header( 'Authorization' ).
    CALL FUNCTION '/ATRM/CHECK_AUTH'
      EXCEPTIONS trm_rfc_unauthorized = 1
                 OTHERS               = 2.
    IF sy-subrc = 0.
      line( iv_light = gc_ok
            iv_text  = 'TRM authorization (current user)'
            iv_value = 'Authorized' ).
    ELSE.
      line( iv_light = gc_warn
            iv_text  = 'TRM authorization (current user)'
            iv_value = 'Not authorized: REST calls by this user will return 401' ).
    ENDIF.
  ENDMETHOD.

  METHOD selftest_internal.
    DATA: lo_client TYPE REF TO if_http_client,
          lv_code   TYPE i,
          lv_reason TYPE string,
          lv_value  TYPE string,
          lv_light  TYPE ty_light,
          lv_test   TYPE string,
          lv_status TYPE string,
          lt_tests  TYPE STANDARD TABLE OF string WITH DEFAULT KEY.

    header( 'Self test (internal ICF call, current user)' ).

    APPEND 'version' TO lt_tests.
    APPEND 'ping' TO lt_tests.

    LOOP AT lt_tests INTO lv_test.
      CLEAR: lo_client,
             lv_code,
             lv_reason.
      cl_http_client=>create_internal( IMPORTING  client            = lo_client
                                       EXCEPTIONS plugin_not_active = 1
                                                  internal_error    = 2
                                                  OTHERS            = 3 ).
      IF sy-subrc <> 0.
        line( iv_light = gc_err
              iv_text  = 'Internal HTTP client'
              iv_value = 'Could not be created' ).
        RETURN.
      ENDIF.

      CONCATENATE '/ztrmserver/' lv_test INTO lv_value.
      cl_http_utility=>set_request_uri( request = lo_client->request
                                        uri     = lv_value ).
      lo_client->request->set_method( if_http_request=>co_request_method_get ).

      lo_client->send( EXCEPTIONS OTHERS = 1 ).
      IF sy-subrc = 0.
        lo_client->receive( EXCEPTIONS OTHERS = 1 ).
      ENDIF.
      IF sy-subrc <> 0.
        lo_client->get_last_error( IMPORTING message = lv_reason ).
        CONCATENATE 'GET' lv_value INTO lv_value SEPARATED BY space.
        line( iv_light = gc_err
              iv_text  = lv_value
              iv_value = lv_reason ).
        lo_client->close( ).
        CONTINUE.
      ENDIF.

      lo_client->response->get_status( IMPORTING code   = lv_code
                                                 reason = lv_reason ).
      lo_client->close( ).

      CASE lv_code.
        WHEN 200.
          lv_light = gc_ok.
        WHEN 401 OR 403.
          lv_light = gc_warn.
        WHEN OTHERS.
          lv_light = gc_err.
      ENDCASE.
      CONCATENATE 'GET' lv_value INTO lv_value SEPARATED BY space.
      lv_status = lv_code.
      CONDENSE lv_status.
      CONCATENATE 'HTTP' lv_status lv_reason INTO lv_status SEPARATED BY space.
      line( iv_light = lv_light
            iv_text  = lv_value
            iv_value = lv_status ).
    ENDLOOP.
  ENDMETHOD.

  METHOD selftest_network.
    DATA: lo_client TYPE REF TO if_http_client,
          lv_url    TYPE string,
          lv_code   TYPE i,
          lv_reason TYPE string,
          lv_value  TYPE string.

    IF mv_endpoint IS INITIAL.
      RETURN.
    ENDIF.

    header( 'Self test (network call to endpoint, no credentials)' ).

    CONCATENATE mv_endpoint '/version' INTO lv_url.
    cl_http_client=>create_by_url( EXPORTING  url                = lv_url
                                   IMPORTING  client             = lo_client
                                   EXCEPTIONS argument_not_found = 1
                                              plugin_not_active  = 2
                                              internal_error     = 3
                                              OTHERS             = 4 ).
    IF sy-subrc <> 0.
      line( iv_light = gc_err
            iv_text  = 'HTTP client'
            iv_value = 'Could not be created (for HTTPS check SSL client PSE in STRUST)' ).
      RETURN.
    ENDIF.
    lo_client->propertytype_logon_popup = if_http_client=>co_disabled.
    lo_client->request->set_method( if_http_request=>co_request_method_get ).

    lo_client->send( EXPORTING  timeout = 10
                     EXCEPTIONS OTHERS  = 1 ).
    IF sy-subrc = 0.
      lo_client->receive( EXCEPTIONS OTHERS = 1 ).
    ENDIF.
    IF sy-subrc <> 0.
      lo_client->get_last_error( IMPORTING message = lv_reason ).
      lo_client->close( ).
      line( iv_light = gc_err
            iv_text  = lv_url
            iv_value = lv_reason ).
      RETURN.
    ENDIF.

    lo_client->response->get_status( IMPORTING code   = lv_code
                                               reason = lv_reason ).
    lo_client->close( ).

    lv_value = lv_code.
    CONDENSE lv_value.
    CONCATENATE 'HTTP' lv_value lv_reason INTO lv_value SEPARATED BY space.
    IF lv_code = 200 OR lv_code = 401.
      " 401 is expected without credentials: the endpoint is reachable
      CONCATENATE lv_value '- endpoint reachable' INTO lv_value SEPARATED BY space.
      line( iv_light = gc_ok
            iv_text  = lv_url
            iv_value = lv_value ).
    ELSE.
      line( iv_light = gc_err
            iv_text  = lv_url
            iv_value = lv_value ).
    ENDIF.
  ENDMETHOD.

  METHOD write_overview.
    DATA: lv_errors   TYPE string,
          lv_warnings TYPE string,
          lv_verdict  TYPE string,
          lv_counts   TYPE string,
          lv_light    TYPE ty_light,
          lv_icon     TYPE icon_d,
          lv_endpoint TYPE string,
          lv_pos      TYPE i.

    lv_errors = mv_errors.
    lv_warnings = mv_warnings.
    CONDENSE: lv_errors,
              lv_warnings.
    CONCATENATE lv_errors 'error(s),' lv_warnings 'warning(s)' INTO lv_counts SEPARATED BY space.
    CONCATENATE '(' lv_counts ')' INTO lv_counts.
    IF mv_errors > 0.
      lv_light = gc_err.
      lv_verdict = 'REST service is NOT ready: see the red lines below'.
    ELSEIF mv_warnings > 0.
      lv_light = gc_warn.
      lv_verdict = 'REST service is ready: check the warnings below'.
    ELSE.
      lv_light = gc_ok.
      lv_verdict = 'REST service is ready'.
    ENDIF.
    lv_icon = get_icon( lv_light ).
    lv_pos = gc_box_width.

    IF mv_endpoint IS NOT INITIAL.
      lv_endpoint = mv_endpoint.
    ELSE.
      CONCATENATE 'Not available:' mv_endpoint_error INTO lv_endpoint SEPARATED BY space.
    ENDIF.

    SKIP.
    ULINE AT /1(lv_pos).
    FORMAT COLOR COL_HEADING INTENSIFIED ON.
    WRITE: / sy-vline NO-GAP,
             (118) 'Use this endpoint to connect a TRM client via REST' NO-GAP,
         AT lv_pos sy-vline.
    FORMAT RESET.
    WRITE: / sy-vline NO-GAP,
         AT lv_pos sy-vline.
    IF mv_endpoint IS NOT INITIAL.
      FORMAT COLOR COL_POSITIVE INTENSIFIED ON.
    ELSE.
      FORMAT COLOR COL_NEGATIVE INTENSIFIED ON.
    ENDIF.
    WRITE: / sy-vline NO-GAP,
             3(114) lv_endpoint,
         AT lv_pos sy-vline.
    FORMAT RESET.
    WRITE: / sy-vline NO-GAP,
         AT lv_pos sy-vline.
    WRITE: / sy-vline NO-GAP,
             3 lv_icon AS ICON,
             lv_verdict,
             lv_counts,
         AT lv_pos sy-vline.
    ULINE AT /1(lv_pos).
  ENDMETHOD.

  METHOD write_details.
    DATA: ls_line TYPE ty_line,
          lv_icon TYPE icon_d.

    LOOP AT mt_lines INTO ls_line.
      IF ls_line-is_header = abap_true.
        SKIP.
        FORMAT COLOR COL_HEADING INTENSIFIED ON.
        WRITE / ls_line-text.
        FORMAT RESET.
        ULINE.
      ELSE.
        lv_icon = get_icon( ls_line-light ).
        WRITE: / lv_icon AS ICON,
                 (45) ls_line-text,
                 ls_line-value.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.
ENDCLASS.


START-OF-SELECTION.
  NEW lcl_report( )->run( ).
