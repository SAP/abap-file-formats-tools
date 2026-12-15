CLASS zcl_aff_writer_xslt DEFINITION
  PUBLIC
  INHERITING FROM zcl_aff_writer
  CREATE PUBLIC.

  PUBLIC SECTION.

    METHODS:
      constructor
        IMPORTING
          st_root_name TYPE csequence DEFAULT 'root' ##NO_TEXT,

      zif_aff_writer~validate REDEFINITION.

  PROTECTED SECTION.

    METHODS: write_open_structure
        IMPORTING
          structure_name        TYPE string
          structure_description TYPE REF TO cl_abap_typedescr
        RAISING
          zcx_aff_tools,
      append_after_output REDEFINITION,
      append_before_output REDEFINITION,
      write_element REDEFINITION,
      open_structure REDEFINITION,
      open_table REDEFINITION,
      close_structure REDEFINITION,
      write_tag REDEFINITION,
      close_table REDEFINITION.

  PRIVATE SECTION.

    TYPES:
      BEGIN OF ty_variable_default_pair,
        var_name      TYPE string,
        default_value TYPE string,
      END OF ty_variable_default_pair,
      tt_variable_default_pair TYPE STANDARD TABLE OF ty_variable_default_pair WITH EMPTY KEY.

    TYPES:
      BEGIN OF ty_components_with_default,
        line_to_insert    TYPE i,
        table_of_defaults TYPE tt_variable_default_pair,
      END OF ty_components_with_default,

      tt_components_with_default TYPE STANDARD TABLE OF ty_components_with_default.

    TYPES:
      BEGIN OF ty_enum_value,
        abap_value             TYPE string,
        json_value             TYPE string,
        overwritten_json_value TYPE string,
      END OF ty_enum_value.

    TYPES: tt_enum_values TYPE STANDARD TABLE OF ty_enum_value WITH DEFAULT KEY.


    DATA:
      st_root_name                  TYPE string,
      st_template_imports           TYPE string_table,
      next_tag_without_name_and_ref TYPE abap_boolean,
      stack_default_comp_of_struc   TYPE tt_components_with_default,
      ignore_next_elements          TYPE abap_boolean.
    DATA condition_nodes TYPE zcl_aff_conditions=>nodes.
    DATA condition_stack TYPE STANDARD TABLE OF i WITH EMPTY KEY.
    DATA condition_lines TYPE STANDARD TABLE OF i WITH EMPTY KEY.
    DATA condition_checks TYPE string_table.
    DATA condition_loops TYPE STANDARD TABLE OF i WITH EMPTY KEY.

    METHODS remember_condition_node
      IMPORTING description TYPE REF TO cl_abap_typedescr
                name        TYPE string
                json_type   TYPE string
                enum_values TYPE tt_enum_values OPTIONAL
      RETURNING VALUE(result) TYPE i
      RAISING   zcx_aff_tools.
    METHODS finish_conditions RAISING zcx_aff_tools.

    METHODS: get_tag_from_type
      IMPORTING
        json_type     TYPE string
      RETURNING
        VALUE(result) TYPE string
      RAISING
        zcx_aff_tools,

      get_option
        IMPORTING
          json_type           TYPE string
          element_description TYPE REF TO cl_abap_elemdescr
        RETURNING
          VALUE(result)       TYPE string
        RAISING
          zcx_aff_tools,

      write_enum_value_mappings
        IMPORTING
          element_description TYPE REF TO cl_abap_elemdescr
          element_name        TYPE string
          enum_values         TYPE tt_enum_values
        RAISING
          zcx_aff_tools,

      get_abap_value
        IMPORTING
          abap_value          TYPE string
          element_description TYPE REF TO cl_abap_elemdescr
        RETURNING
          VALUE(result)       TYPE string,
      get_name
        IMPORTING
          name          TYPE string
        RETURNING
          VALUE(result) TYPE string,

      get_ref
        IMPORTING
          name          TYPE string
        RETURNING
          VALUE(result) TYPE string,

      get_ref_for_structure
        IMPORTING
          name          TYPE string
        RETURNING
          VALUE(result) TYPE string,

      get_condition_tab_or_struc
        IMPORTING
          type_name        TYPE string
        RETURNING
          VALUE(condition) TYPE string
        RAISING
          zcx_aff_tools,

      get_condition_for_element
        IMPORTING
          element_name        TYPE string
          element_description TYPE REF TO cl_abap_elemdescr
          type                TYPE string
          enum_values         TYPE tt_enum_values
        RETURNING
          VALUE(condition)    TYPE string
        RAISING
          zcx_aff_tools,

      get_enum_values
        IMPORTING
          enum_type     TYPE abap_typekind
        RETURNING
          VALUE(result) TYPE tt_enum_values
        RAISING
          zcx_aff_tools,


      get_default_value_from_default
        IMPORTING
          enum_values         TYPE tt_enum_values
          type                TYPE string
          element_description TYPE REF TO cl_abap_elemdescr
        RETURNING
          VALUE(default)      TYPE string
        RAISING
          zcx_aff_tools,

      get_prefixed_default
        IMPORTING
          value               TYPE string
          element_description TYPE REF TO cl_abap_elemdescr
        RETURNING
          VALUE(result)       TYPE string
        RAISING
          zcx_aff_tools,

      write_defaults,
      write_iso_language_callback
        IMPORTING
          element_name TYPE string,
      enable_extension
        IMPORTING
          structure_description TYPE REF TO cl_abap_structdescr,
      get_default
        IMPORTING
          structure_name      TYPE string
          enum_values         TYPE tt_enum_values
          element_description TYPE REF TO cl_abap_elemdescr
          type                TYPE string
        RETURNING
          VALUE(default)      TYPE string
        RAISING
          zcx_aff_tools,
      set_abapdoc_fullname_tab_struc
        IMPORTING
          type_description TYPE REF TO cl_abap_typedescr
          type_name        TYPE string,
      set_abapdoc_fullname_element
        IMPORTING
          element_description TYPE REF TO cl_abap_elemdescr
          element_name        TYPE string,
      write_enum_map_ext_compatible
        IMPORTING
          element_description TYPE REF TO cl_abap_elemdescr
          element_name        TYPE string
          enum_values         TYPE zcl_aff_writer_xslt=>tt_enum_values,
      get_to_ref
        IMPORTING
                  name          TYPE string
        RETURNING VALUE(result) TYPE string,
      "! Escapes a value for use inside an XML attribute of the generated transformation.
      "! Currently only the less-than sign is escaped; extend here for further characters.
      escape_xml_attribute
        IMPORTING
                  value         TYPE string
        RETURNING VALUE(result) TYPE string.


ENDCLASS.


CLASS zcl_aff_writer_xslt IMPLEMENTATION.
  METHOD remember_condition_node.
    DATA(parent) = VALUE i( condition_stack[ 1 ] OPTIONAL ).
    DATA(parts) = get_splitted_absolute_name( description->absolute_name ).
    DATA(type_key) = COND string( WHEN lines( parts ) >= 4 THEN parts[ 2 ] && '.' && parts[ 4 ] ).
    DATA(items) = xsdbool( parent > 0 AND condition_nodes[ parent ]-json_type = 'array' ).
    DATA(st_ref) = COND string( WHEN parent = 0 THEN '.' && st_root_name
      WHEN items = abap_true THEN |$affRow{ parent }|
      ELSE condition_nodes[ parent ]-st_ref && '.' && name ).
    DATA(node) = VALUE zcl_aff_conditions=>node( parent = parent name = format_name( name ) type_key = type_key
      items = items json_type = json_type kind = description->type_kind doc = abap_doc st_ref = st_ref ).
    IF abap_doc-enumvalues_link IS NOT INITIAL AND description->kind = cl_abap_typedescr=>kind_elem.
      get_structure_of_enum_values( EXPORTING link_to_values = abap_doc-enumvalues_link fullname_of_type = fullname_of_type
        IMPORTING structure_of_values = DATA(enum_structure) name_of_source = DATA(source) name_of_constant = DATA(constant) ).
      LOOP AT enum_values INTO DATA(mapping).
        DATA(index) = sy-tabix.
        DATA(external) = COND string( WHEN mapping-overwritten_json_value IS NOT INITIAL THEN mapping-overwritten_json_value ELSE mapping-json_value ).
        APPEND VALUE #( link = to_upper( source && '.' && constant && '.' && enum_structure->components[ index ]-name )
          json = '"' && escape( val = external format = cl_abap_format=>e_json_string ) && '"'
          st_value = get_prefixed_default( value = mapping-abap_value element_description = CAST #( description ) ) ) TO node-members.
      ENDLOOP.
    ENDIF.
    APPEND node TO condition_nodes.
    APPEND lines( content ) + 1 TO condition_lines.
    APPEND `` TO condition_checks.
    APPEND 0 TO condition_loops.
    result = lines( condition_nodes ).
  ENDMETHOD.

  METHOD finish_conditions.
    DATA(checks) = NEW zcl_aff_conditions( condition_nodes )->compile_serialization( ).
    IF checks IS INITIAL.
      RETURN.
    ENDIF.
    LOOP AT condition_loops INTO DATA(loop_line) WHERE table_line > 0.
      DATA(loop_index) = sy-tabix.
      DATA(alias_reference) = |$affRow{ loop_index }.|.
      DATA(alias_used) = abap_false.
      LOOP AT checks TRANSPORTING NO FIELDS WHERE expression CS alias_reference.
        alias_used = abap_true.
        EXIT.
      ENDLOOP.
      IF alias_used = abap_false.
        CONTINUE.
      ENDIF.
      DATA(loop_content) = content[ loop_line ].
      REPLACE FIRST OCCURRENCE OF '<tt:loop' IN loop_content WITH |<tt:loop name="affRow{ loop_index }"|.
      content[ loop_line ] = loop_content.
    ENDLOOP.
    LOOP AT checks INTO DATA(check).
      DATA(index) = check-target.
      DATA(original) = condition_checks[ index ].
      IF original IS INITIAL.
        CONTINUE.
      ENDIF.
      condition_checks[ index ] = '(' && check-expression && ') or (' && original && ')' ##NO_TEXT.
    ENDLOOP.
    LOOP AT checks INTO check.
      index = check-target.
      IF condition_checks[ index ] IS INITIAL.
        CONTINUE.
      ENDIF.
      DATA(expression) = condition_checks[ index ].
      DATA(line) = condition_lines[ index ].
      DATA(attribute) = ' s-check="' && escape( val = expression format = cl_abap_format=>e_xml_attr ) && '"'.
      REPLACE ALL OCCURRENCES OF '&apos;' IN attribute WITH `'`.
      DATA(line_content) = content[ line ].
      FIND FIRST OCCURRENCE OF PCRE '\s+s-check="[^"]*"' IN line_content MATCH OFFSET DATA(offset) MATCH LENGTH DATA(length).
      IF sy-subrc = 0.
        content[ line ] = substring( val = line_content len = offset ) && attribute
          && substring( val = line_content off = offset + length ).
      ENDIF.
    ENDLOOP.
  ENDMETHOD.



  METHOD constructor.
    super->constructor( ).
    me->st_root_name = st_root_name.
    next_tag_without_name_and_ref = abap_true.
  ENDMETHOD.


  METHOD open_structure.
    write_open_structure( structure_name = structure_name structure_description = structure_description ).
    INSERT VALUE #( name = structure_name absolute_name = structure_description->absolute_name ) INTO me->stack_of_structure INDEX 1.
  ENDMETHOD.


  METHOD write_open_structure.
    clear_type_specifics( ).
    set_abapdoc_fullname_tab_struc( type_description = structure_description type_name = structure_name ).
    DATA(condition_node) = remember_condition_node( description = structure_description name = structure_name json_type = 'object' ).

    write_open_tag( |<tt:cond{ get_condition_tab_or_struc( structure_name ) }>| ).
    INSERT condition_node INTO condition_stack INDEX 1.
    write_open_tag( |<object{ get_name( name = structure_name ) }{ get_ref_for_structure( structure_name ) }>| ).
    INSERT VALUE #( line_to_insert = lines( content ) ) INTO me->stack_default_comp_of_struc INDEX 1.
    write_open_tag( `<tt:group>` ).
    next_tag_without_name_and_ref = abap_false.
  ENDMETHOD.

  METHOD open_table.
    clear_type_specifics( ).
    set_abapdoc_fullname_tab_struc( type_description = table_description type_name = table_name ).
    DATA(condition_node) = remember_condition_node( description = table_description name = table_name json_type = 'array' ).

    write_open_tag( |<tt:cond{ get_condition_tab_or_struc( table_name ) }>| ).
    INSERT condition_node INTO condition_stack INDEX 1.
    write_open_tag( |<array{ get_name( name = table_name ) }>| ).
    write_open_tag( |<tt:loop{ get_ref( table_name ) }>| ).
    condition_loops[ condition_node ] = lines( content ).
    write_open_tag( `<tt:group>` ).
    next_tag_without_name_and_ref = abap_true.
  ENDMETHOD.


  METHOD close_structure.
    DELETE condition_stack INDEX 1.
    delete_first_of_struc_stack( ).
    write_defaults( ).
    enable_extension( CAST #( structure_description ) ).
    write_closing_tag( `</tt:group>` ).
    write_closing_tag( `</object>` ).
    write_closing_tag( `</tt:cond>` ).
    IF condition_stack IS INITIAL.
      finish_conditions( ).
    ENDIF.
  ENDMETHOD.


  METHOD close_table.
    DELETE condition_stack INDEX 1.
    write_closing_tag( `</tt:group>` ).
    write_closing_tag( `</tt:loop>` ).
    write_closing_tag( `</array>` ).
    write_closing_tag( `</tt:cond>` ).
    next_tag_without_name_and_ref = abap_false.
    IF condition_stack IS INITIAL.
      finish_conditions( ).
    ENDIF.
  ENDMETHOD.


  METHOD append_before_output.
    APPEND `<?sap.transform simple?>` TO output.
    APPEND `<tt:transform xmlns:tt="http://www.sap.com/transformation-templates">` TO output.
    APPEND LINES OF st_template_imports TO output.
    APPEND |<tt:root name="{ st_root_name }"/>| TO output.
    APPEND `<tt:variable name="VARIABLE"/>` TO output.
    APPEND `<tt:template>` TO output.
    APPEND |<tt:ref name="{ st_root_name }">| TO output.
  ENDMETHOD.


  METHOD append_after_output.
    APPEND `</tt:ref>` TO output.
    APPEND `</tt:template>` TO output.
    APPEND `</tt:transform>` TO output.
  ENDMETHOD.


  METHOD write_element.
    CHECK ignore_next_elements = abap_false.

    clear_type_specifics( ).
    set_abapdoc_fullname_element( element_description = element_description element_name = element_name ).

    IF abap_doc-enumvalues_link IS NOT INITIAL.
      DATA(enum_values) = get_enum_values( element_description->type_kind ).
    ENDIF.
    DATA(type) = COND #( WHEN enum_values IS NOT INITIAL THEN zif_aff_writer=>type_info-string
                         ELSE get_json_type_from_description( element_description ) ).

    DATA(tag) = get_tag_from_type( type ).
    remember_condition_node( description = element_description name = element_name json_type = type enum_values = enum_values ).

    write_open_tag( |<tt:cond{ get_condition_for_element( element_name = element_name element_description = element_description enum_values = enum_values type = type ) }>| ).
    write_open_tag( |<{ tag }{ get_name( name = element_name ) }>| ).
    IF ( is_sy_langu( element_description = element_description ) ).
      write_iso_language_callback( element_name = element_name ).
    ELSEIF enum_values IS INITIAL.
      write_tag( |<tt:value{ get_ref( element_name ) }{ get_option( json_type = type element_description = element_description ) }/>| ).
    ELSEIF abap_doc-default IS NOT INITIAL.
      write_open_tag( line = `<tt:deserialize>` ).
      write_enum_map_ext_compatible(
        element_description = element_description
        element_name        = element_name
        enum_values         = enum_values ).
      write_closing_tag( `</tt:deserialize>` ).
      write_open_tag( `<tt:serialize>` ).
      write_enum_value_mappings( element_description = element_description element_name = element_name enum_values = enum_values ).
      write_closing_tag( `</tt:serialize>` ).
    ELSE.
      write_enum_value_mappings( element_description = element_description element_name = element_name enum_values = enum_values ).
    ENDIF.

    write_closing_tag( |</{ tag }>| ).
    write_closing_tag( `</tt:cond>` ).
  ENDMETHOD.

  METHOD set_abapdoc_fullname_element.
    IF next_tag_without_name_and_ref = abap_true.
      DATA(splitted_absolute_name) = get_splitted_absolute_name( element_description->absolute_name ).
      DATA(source_type) = splitted_absolute_name[ 1 ].
      DATA(source) = splitted_absolute_name[ 2 ].
      fullname_of_type = element_name.
      DATA(already_searched) = abap_true.
    ELSE.
      get_all_path_information(
        EXPORTING
          name             = element_name
        IMPORTING
          source_type      = source_type
          source           = source
          fullname_of_type = fullname_of_type ).
    ENDIF.
    IF source_type = 'CLASS' OR source_type = 'INTERFACE'.
      abap_doc = call_reader_and_decode( name_of_source = source element_name = fullname_of_type ).
    ENDIF.
    IF already_searched = abap_false.
      DATA(abap_doc_second) = get_abap_doc_for_absolute_name( absolute_name = element_description->absolute_name ).
      compare_abap_doc(
        EXPORTING
          abap_doc_additional = abap_doc_second
        CHANGING
          abap_doc_base       = abap_doc ).
    ENDIF.
    check_redundant_annotations( ).
  ENDMETHOD.


  METHOD set_abapdoc_fullname_tab_struc.
    IF next_tag_without_name_and_ref = abap_false.
      get_all_path_information(
        EXPORTING
          name             = type_name
        IMPORTING
          source_type      = DATA(source_type)
          source           = DATA(source)
          fullname_of_type = fullname_of_type ).
      IF source_type = 'CLASS' OR source_type = 'INTERFACE'.
        abap_doc = call_reader_and_decode( name_of_source = source element_name = fullname_of_type ).
      ENDIF.
      DATA(abap_doc_second) = get_abap_doc_for_absolute_name( absolute_name = type_description->absolute_name ).
      compare_abap_doc(
        EXPORTING
          abap_doc_additional = abap_doc_second
        CHANGING
          abap_doc_base       = abap_doc ).
    ELSE.
      abap_doc = get_abap_doc_for_absolute_name( absolute_name = type_description->absolute_name ).
      fullname_of_type = type_name.
    ENDIF.
    check_redundant_annotations( ).
  ENDMETHOD.


  METHOD get_tag_from_type.
    CASE json_type.
      WHEN zif_aff_writer=>type_info-string OR zif_aff_writer=>type_info-date_time.
        result = `str`.
      WHEN zif_aff_writer=>type_info-boolean.
        result = `bool` ##NO_TEXT.
      WHEN zif_aff_writer=>type_info-numeric.
        result = `num`.
      WHEN OTHERS.
        DATA(msg) = log->get_message_text( msgno = 102 msgv1 = CONV #( json_type ) ).
        RAISE EXCEPTION NEW zcx_aff_tools( message = msg ).
    ENDCASE.
  ENDMETHOD.


  METHOD get_option.
    IF is_sy_langu( element_description ) = abap_true.
      result = ` option="format(language)"` ##NO_TEXT.
    ELSE.
      CASE json_type.
        WHEN zif_aff_writer=>type_info-string.
          result = space.
        WHEN zif_aff_writer=>type_info-date_time.
          result = ` option="format(dateTimeOffset)"`.
        WHEN zif_aff_writer=>type_info-boolean.
          result = ` option="format(boolean)"` ##NO_TEXT.
        WHEN zif_aff_writer=>type_info-numeric.
          result = ` option="format(alpha)"` ##NO_TEXT.
        WHEN OTHERS.
          DATA(msg) = log->get_message_text( msgno = 102 msgv1 = CONV #( json_type ) ).
          RAISE EXCEPTION NEW zcx_aff_tools( message = msg ).
      ENDCASE.
    ENDIF.
  ENDMETHOD.


  METHOD write_enum_value_mappings.
    IF lines( enum_values ) = 0.
      RETURN.
    ENDIF.
    write_tag( |<tt:value{ get_ref( element_name ) } map="| ) ##NO_TEXT.

    DATA(index) = 1.
    LOOP AT enum_values ASSIGNING FIELD-SYMBOL(<enum_value>).
      DATA(abap_value) = get_abap_value( abap_value = <enum_value>-abap_value element_description = element_description ).
      IF <enum_value>-overwritten_json_value IS INITIAL.
        DATA(xml_value) = <enum_value>-json_value.
      ELSE.
        xml_value = <enum_value>-overwritten_json_value.
      ENDIF.
      IF index < lines( enum_values ).
        write_tag( |  val({ escape_xml_attribute( abap_value ) })=xml('{ escape_xml_attribute( xml_value ) }'),| ) ##NO_TEXT.
      ELSE.
        write_tag( |  val({ escape_xml_attribute( abap_value ) })=xml('{ escape_xml_attribute( xml_value ) }')"| ) ##NO_TEXT.
        write_tag( `/>` ).
      ENDIF.
      index += 1.
    ENDLOOP.
  ENDMETHOD.


  METHOD get_abap_value.
    DATA abap_value_copy TYPE string.
    CASE element_description->type_kind.
      WHEN cl_abap_typedescr=>typekind_int OR cl_abap_typedescr=>typekind_int1 OR
           cl_abap_typedescr=>typekind_int2 OR cl_abap_typedescr=>typekind_int8.
        abap_value_copy = abap_value.
        CONDENSE abap_value_copy.
        result = |I({ abap_value_copy })|.
      WHEN cl_abap_typedescr=>typekind_num.
        result = |N('{ abap_value }')|.
      WHEN OTHERS.
        result = |'{ abap_value }'|.
    ENDCASE.
  ENDMETHOD.


  METHOD get_name.
    IF next_tag_without_name_and_ref = abap_false.
      result = | name="{ format_name( name ) }"| ##NO_TEXT.
    ENDIF.
  ENDMETHOD.


  METHOD get_ref.
    IF next_tag_without_name_and_ref = abap_false.
      result = | ref="{ name }"| ##NO_TEXT.
    ENDIF.
  ENDMETHOD.

  METHOD get_to_ref.
    IF next_tag_without_name_and_ref = abap_false.
      result = | to-ref="{ name }"| ##NO_TEXT.
    ENDIF.
  ENDMETHOD.


  METHOD get_ref_for_structure.
    IF next_tag_without_name_and_ref = abap_false.
      result = | tt:ref="{ name }"| ##NO_TEXT.
    ENDIF.
  ENDMETHOD.


  METHOD get_condition_tab_or_struc.
    IF next_tag_without_name_and_ref = abap_true.
      RETURN.
    ENDIF.
    IF abap_doc-required = abap_false AND abap_doc-showalways = abap_false.
      condition = | s-check="not-initial({ type_name })"| ##NO_TEXT.
    ENDIF.
    condition_checks[ lines( condition_nodes ) ] = COND #( WHEN condition IS NOT INITIAL THEN |not-initial({ type_name })| ).
    condition = |{ condition } frq="?"| ##NO_TEXT.
  ENDMETHOD.

  METHOD get_condition_for_element.
    IF next_tag_without_name_and_ref = abap_true.
      RETURN.
    ENDIF.

    IF abap_doc-default IS NOT INITIAL AND ( abap_doc-required = abap_false OR abap_doc-enumvalues_link IS NOT INITIAL ).
      DATA(default) = get_default( enum_values = enum_values structure_name = element_name element_description = element_description type = type ).
    ENDIF.

    IF abap_doc-required = abap_false AND abap_doc-showalways = abap_false.
      IF default IS NOT INITIAL.
        condition = | s-check="{ element_name }!={ default }"| ##NO_TEXT.
      ELSE.
        condition = | s-check="not-initial({ element_name })"| ##NO_TEXT.
      ENDIF.
    ENDIF.

    IF condition IS NOT INITIAL.
      condition_checks[ lines( condition_nodes ) ] = COND #( WHEN default IS NOT INITIAL
        THEN |{ element_name }!={ default }| ELSE |not-initial({ element_name })| ).
    ENDIF.

    condition = |{ condition } frq="?"| ##NO_TEXT.
  ENDMETHOD.

  METHOD get_default.
    default = get_default_value_from_default(
      enum_values         = enum_values
      element_description = element_description
      type                = type ).
    IF default IS NOT INITIAL.
      DATA(table) = stack_default_comp_of_struc[ 1 ]-table_of_defaults.
      APPEND VALUE #( var_name = structure_name default_value = default ) TO table.
      stack_default_comp_of_struc[ 1 ]-table_of_defaults = table.
    ENDIF.
  ENDMETHOD.


  METHOD get_enum_values.
    get_structure_of_enum_values(
      EXPORTING
        link_to_values      = abap_doc-enumvalues_link
        fullname_of_type    = fullname_of_type
      IMPORTING
        structure_of_values = DATA(structure_of_values)
        name_of_source      = DATA(name_of_source)
        name_of_constant    = DATA(name_of_constant) ).

    IF structure_of_values IS NOT INITIAL.
      FIELD-SYMBOLS:
        <attr>    TYPE data,
        <fs_data> TYPE any.
      ASSIGN (name_of_source)=>(name_of_constant) TO <attr>.
      LOOP AT structure_of_values->components ASSIGNING FIELD-SYMBOL(<component>).
        DATA(fullname_of_component) = name_of_constant && '-' && <component>-name.
        DATA(abap_doc_of_component) = call_reader_and_decode( name_of_source = name_of_source element_name = fullname_of_component ).
        IF <component>-type_kind <> enum_type.
          DATA(msg) = log->get_message_text( msgno = 122 msgv1 = CONV #( name_of_constant ) msgv2 = CONV #( fullname_of_type ) ).
          RAISE EXCEPTION NEW zcx_aff_tools( message = msg ).
        ENDIF.
        ASSIGN COMPONENT <component>-name OF STRUCTURE <attr> TO <fs_data>.
        IF CONV string( <fs_data> ) CA `&"'`.
          RAISE EXCEPTION NEW zcx_aff_tools( message = |{ zif_aff_log=>co_msg135 }: { fullname_of_component }| ).
        ENDIF.
        INSERT VALUE #( abap_value = <fs_data>  json_value = format_name( CONV #( <component>-name ) ) overwritten_json_value = abap_doc_of_component-enum_value ) INTO TABLE result.
      ENDLOOP.
      IF abap_doc-required = abap_false AND abap_doc-default IS INITIAL.
        log->add_warning( message_text = zif_aff_log=>co_msg127 component_name = fullname_of_type ).
      ENDIF.
    ENDIF.
  ENDMETHOD.


  METHOD write_tag.
    APPEND |{ repeat( val = ` `  occ = indent_level * c_indent_number_characters ) }{ line }| TO content.
  ENDMETHOD.


  METHOD get_default_value_from_default.
    IF element_description->type_kind = cl_abap_typedescr=>typekind_utclong.
      DATA(message) = log->get_message_text( msgno = 117 msgv1 = `UTCLONG` ).
      log->add_warning( message_text = message component_name = fullname_of_type ).
      RETURN.
    ENDIF.

    default = abap_doc-default.
    REPLACE ALL OCCURRENCES OF `"` IN default WITH ``.
    IF default CS '@link'.
      DATA(default_json) = get_default_from_link( link = default fullname_of_type = fullname_of_type element_type = element_description->type_kind ).
      IF default_json IS INITIAL.
        CLEAR default.
        RETURN.
      ENDIF.
      READ TABLE enum_values INTO DATA(mapping_for_given_default) WITH KEY json_value = default_json.
      IF sy-subrc = 0.
        default = get_prefixed_default(
          value               = mapping_for_given_default-abap_value
          element_description = element_description ).
      ELSE.
        CLEAR default.
        RETURN.
      ENDIF.
    ELSE.
      IF NOT is_default_value_valid( element_description = element_description default_value = default fullname_of_type = fullname_of_type ).
        CLEAR default.
        RETURN.
      ENDIF.

      IF type <> zif_aff_writer=>type_info-boolean.
        default = get_prefixed_default(
          value               = default
          element_description = element_description ).
      ELSEIF default = `abap_true` OR default = `X`.
        default = `C('X')`.
      ELSE.
        default = `C('')`.
      ENDIF.
    ENDIF.
  ENDMETHOD.


  METHOD get_prefixed_default.
    DATA value_copy TYPE string.
    CASE element_description->type_kind.                "#EC CI_BOOL_OK
      WHEN cl_abap_typedescr=>typekind_int OR cl_abap_typedescr=>typekind_int1 OR cl_abap_typedescr=>typekind_int2.
        value_copy = value.
        CONDENSE value_copy.
        result = |I({ value_copy })|.
      WHEN cl_abap_typedescr=>typekind_int8.
        result = |INT8({ value })|.
      WHEN cl_abap_typedescr=>typekind_float.
        result = |F('{ value }')|.
      WHEN cl_abap_typedescr=>typekind_xstring OR cl_abap_typedescr=>typekind_hex.
        result = |X('{ value }')|.
      WHEN cl_abap_typedescr=>typekind_decfloat16.
        result = |DECFLOAT16('{ value }')|.
      WHEN cl_abap_typedescr=>typekind_decfloat34.
        result = |DECFLOAT34('{ value }')|.
      WHEN cl_abap_typedescr=>typekind_packed.
        result = |P({ value })|.
      WHEN cl_abap_typedescr=>typekind_num.
        result = |N('{ value }')|.
      WHEN cl_abap_typedescr=>typekind_char OR cl_abap_typedescr=>typekind_string.
        result = |C('{ value }')|.
      WHEN cl_abap_typedescr=>typekind_date.
        result = |D('{ value }')|.
      WHEN cl_abap_typedescr=>typekind_time.
        result = |T('{ value }')|.
      WHEN cl_abap_typedescr=>typekind_utclong.
        DATA(message) = log->get_message_text( msgno = 117 msgv1 = `UTCLONG` ).
        RAISE EXCEPTION NEW zcx_aff_tools( message = message ).
      WHEN OTHERS.
        RAISE EXCEPTION NEW zcx_aff_tools( ).
    ENDCASE.
  ENDMETHOD.


  METHOD write_defaults.
    DATA(actual_entry) = me->stack_default_comp_of_struc[ 1 ].
    DATA list_of_applies LIKE content.
    LOOP AT actual_entry-table_of_defaults ASSIGNING FIELD-SYMBOL(<default>).
      APPEND |{ repeat( val = ` `  occ = ( indent_level * c_indent_number_characters ) - c_indent_number_characters ) }<tt:assign to-ref="{ <default>-var_name }" val="{ <default>-default_value }"/>| TO list_of_applies.
    ENDLOOP.
    LOOP AT condition_lines ASSIGNING FIELD-SYMBOL(<line>).
      IF <line> > actual_entry-line_to_insert.
        <line> += lines( list_of_applies ).
      ENDIF.
    ENDLOOP.
    LOOP AT condition_loops ASSIGNING <line>.
      IF <line> > actual_entry-line_to_insert.
        <line> += lines( list_of_applies ).
      ENDIF.
    ENDLOOP.
    DATA(insert_at) = actual_entry-line_to_insert + 1.
    LOOP AT list_of_applies INTO DATA(assignment).
      INSERT assignment INTO content INDEX insert_at.
      insert_at += 1.
    ENDLOOP.
    DELETE me->stack_default_comp_of_struc INDEX 1.
  ENDMETHOD.


  METHOD zif_aff_writer~validate.
    DATA tsource TYPE o2pageline_table.
    APPEND LINES OF source TO tsource.
    TRY.
        cl_o2_api_xsltdesc=>check_transformation_source(
          EXPORTING
            i_name       = 'GENERATED_AFF'
            i_source     = tsource
          IMPORTING
            e_error_list = DATA(errors) ).
      CATCH cx_o2_xslt_error INTO DATA(exception) ##NO_HANDLER.
    ENDTRY.
    IF lines( errors ) > 0 OR exception IS BOUND.
      LOOP AT errors ASSIGNING FIELD-SYMBOL(<error>).
        cl_message_helper=>set_msg_vars_for_clike( <error>-text ).
        DATA(msg) = log->get_message_text( msgno = 0 msgv1 = sy-msgv1 msgv2 = sy-msgv2 msgv3 = sy-msgv3 msgv4 = sy-msgv4 ).
        log->add_error( message_text = msg component_name = VALUE #( ) ).
      ENDLOOP.
      RETURN.
    ENDIF.
    result = abap_true.
  ENDMETHOD.

  METHOD write_iso_language_callback.
    write_open_tag( line = '<tt:call-method class="cl_aff_xslt_callback_language" d-name="deserialize" reader="reader" s-name="serialize" writer="writer">' ).
    write_tag( line = |<tt:with-parameter name="language" ref="{ element_name }"/>| ).
    write_closing_tag( '</tt:call-method>' ).
  ENDMETHOD.

  METHOD enable_extension.
    write_open_tag( `<tt:d-cond frq="*">` ).
    write_open_tag( ` <_ tt:lax="on">` ).
    write_open_tag( `<tt:call-method class="CL_AFF_XSLT_CALLBACK_TYPE" name="RAISE_DIFFERENT_TYPE_EXCEPTION" reader="IO_READER">` ).

    DATA(components) = structure_description->get_components( ).
    DATA table_with_all_components TYPE string_table.
    DATA current_row TYPE string.
    LOOP AT components INTO DATA(component).
      DATA(formatted_name) = format_name( name = component-name ).
      IF component-as_include IS NOT INITIAL.
        CONTINUE.
      ENDIF.
      IF strlen( current_row ) < 200.
        current_row = |{ current_row }{ formatted_name };|.
      ELSE.
        APPEND current_row TO table_with_all_components.
        CLEAR current_row.
        current_row = |{ formatted_name };|.
      ENDIF.
    ENDLOOP.
    APPEND current_row TO table_with_all_components.

    IF strlen( current_row ) > 150 OR lines( table_with_all_components ) > 1.
      write_tag( `<tt:with-parameter name="MEMBERS"` ).
      APPEND `val="'` TO content.
      INSERT LINES OF table_with_all_components INTO TABLE content.
      APPEND `'"/>` TO content.
    ELSE.
      write_tag( |<tt:with-parameter name="MEMBERS" val="'{ current_row }'"/>| ).
    ENDIF.

    write_closing_tag( `</tt:call-method>` ).
    write_tag( `<tt:skip/>` ).
    write_closing_tag( `</_>` ).
    write_closing_tag( `</tt:d-cond>` ).
    write_open_tag( `<tt:d-cond frq="?">` ).
    write_tag( `<__/>` ).
    write_closing_tag( `</tt:d-cond>` ).
  ENDMETHOD.


  METHOD write_enum_map_ext_compatible.
    write_tag( line = `<tt:read type="C" var="VARIABLE"/>` ).
    LOOP AT enum_values ASSIGNING FIELD-SYMBOL(<enum_value>).
      DATA(abap_value) = get_abap_value( abap_value = <enum_value>-abap_value element_description = element_description ).
      IF <enum_value>-overwritten_json_value IS INITIAL.
        DATA(xml_value) = <enum_value>-json_value.
      ELSE.
        xml_value = <enum_value>-overwritten_json_value.
      ENDIF.
      write_open_tag( |<tt:cond-var check="VARIABLE='{ escape_xml_attribute( xml_value ) }'">| ).
      write_tag( |<tt:assign { get_to_ref( element_name ) } val="{ escape_xml_attribute( abap_value ) }"/>| ).
      write_closing_tag( `</tt:cond-var>` ).
    ENDLOOP.
  ENDMETHOD.


  METHOD escape_xml_attribute.
    result = replace( val = value sub = '<' with = '&lt;' occ = 0 ).
  ENDMETHOD.

ENDCLASS.
