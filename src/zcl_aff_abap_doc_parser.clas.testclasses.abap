"!@testing CL_AFF_ABAP_DOC_PARSER
CLASS ltcl_aff_abap_doc_parser DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    DATA parser TYPE REF TO zcl_aff_abap_doc_parser.
    DATA log TYPE REF TO zif_aff_log.
    DATA exp_abap_doc TYPE zcl_aff_abap_doc_parser=>abap_doc.
    METHODS setup.
    METHODS title_and_description FOR TESTING RAISING cx_static_check.
    METHODS default_minimum FOR TESTING RAISING cx_static_check.
    METHODS required_max_exclmin FOR TESTING RAISING cx_static_check.
    METHODS showalways_exclmax_multipleof FOR TESTING RAISING cx_static_check.
    METHODS enum_values FOR TESTING RAISING cx_static_check.

    METHODS default_with_link FOR TESTING RAISING cx_static_check.
    METHODS short_links FOR TESTING RAISING cx_static_check.
    METHODS too_many_titles_and_showalways FOR TESTING RAISING cx_static_check.
    METHODS too_many_number_annotations FOR TESTING RAISING cx_static_check.
    METHODS too_many_default_mixed FOR TESTING RAISING cx_static_check.
    METHODS too_many_default_link FOR TESTING RAISING cx_static_check.
    METHODS too_many_default_value FOR TESTING RAISING cx_static_check.
    METHODS too_many_value_links FOR TESTING RAISING cx_static_check.

    METHODS too_many_required_annotations FOR TESTING RAISING cx_static_check.
    METHODS unknown_annotation FOR TESTING RAISING cx_static_check.
    METHODS wrong_usage_default FOR TESTING RAISING cx_static_check.
    METHODS wrong_usage_enum_values FOR TESTING RAISING cx_static_check.
    METHODS wrong_value_number_annotation FOR TESTING RAISING cx_static_check.
    METHODS wrong_links FOR TESTING RAISING cx_static_check.
    METHODS description_at_false_position FOR TESTING RAISING cx_static_check.
    METHODS text_between_annotations FOR TESTING RAISING cx_static_check.
    METHODS title_at_wrong_position FOR TESTING RAISING cx_static_check.
    METHODS overwriting_enum_value FOR TESTING RAISING cx_static_check.
    METHODS too_many_enum_values FOR TESTING RAISING cx_static_check.
    METHODS enum_value_with_entity FOR TESTING RAISING cx_static_check.
    METHODS enum_value_with_double_quote FOR TESTING RAISING cx_static_check.
    METHODS enum_value_with_less_than FOR TESTING RAISING cx_static_check.
    METHODS default_with_entity FOR TESTING RAISING cx_static_check.
    METHODS content_media_type FOR TESTING RAISING cx_static_check.
    METHODS content_encoding FOR TESTING RAISING cx_static_check.
    METHODS content_encod_multiple_entries FOR TESTING RAISING cx_static_check.
    METHODS content_media_multiple_entries FOR TESTING RAISING cx_static_check.
    METHODS content_media_type_used_wrong FOR TESTING RAISING cx_static_check.
    METHODS content_encoding_used_wrong FOR TESTING RAISING cx_static_check.
    METHODS too_many_patterns FOR TESTING RAISING cx_static_check.
    METHODS pattern_with_colon FOR TESTING RAISING cx_static_check.
    METHODS pattern_no_single_quotes FOR TESTING RAISING cx_static_check.
    METHODS pattern_no_value FOR TESTING RAISING cx_static_check.
    METHODS pattern FOR TESTING RAISING cx_static_check.
    METHODS min_max_items FOR TESTING RAISING cx_static_check.
    METHODS available_when FOR TESTING RAISING cx_static_check.
    METHODS required_when FOR TESTING RAISING cx_static_check.
    METHODS both_conditions FOR TESTING RAISING cx_static_check.
    METHODS condition_followed_by_annot FOR TESTING RAISING cx_static_check.
    METHODS condition_dollar_in_literal FOR TESTING RAISING cx_static_check.
    METHODS condition_dollar_in_link FOR TESTING RAISING cx_static_check.
    METHODS condition_escaped_quote FOR TESTING RAISING cx_static_check.
    METHODS condition_duplicate FOR TESTING RAISING cx_static_check.
    METHODS condition_empty FOR TESTING RAISING cx_static_check.
    METHODS parse_condition_doc
      IMPORTING abap_doc      TYPE string
      RETURNING VALUE(result) TYPE zcl_aff_abap_doc_parser=>abap_doc.

ENDCLASS.

CLASS ltcl_aff_abap_doc_parser IMPLEMENTATION.

  METHOD setup.
    parser = NEW zcl_aff_abap_doc_parser( ).
    log = NEW zcl_aff_log( ).
  ENDMETHOD.

  METHOD title_and_description.
    DATA(abap_doc_to_parse) = `<p class="shorttext">Title  </p> This is the description.`.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( description = `This is the description.` title = `Title` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_has_no_message( log = log message_severity_threshold = zif_aff_log=>c_message_type-info ).
  ENDMETHOD.

  METHOD short_links.
    DATA(doc) = parse_condition_doc( `$values {@link .data:co_mode} $default {@link .data:co_mode.standard}` ).
    cl_abap_unit_assert=>assert_equals( act = doc-enumvalues_link exp = `.data:co_mode` ).
    cl_abap_unit_assert=>assert_equals( act = doc-default exp = `@link .data:co_mode.standard` ).
    zcl_aff_tools_unit_test_helper=>assert_log_has_no_message( log = log message_severity_threshold = zif_aff_log=>c_message_type-info ).
  ENDMETHOD.


  METHOD default_minimum.
    DATA(abap_doc_to_parse) = `<p class="shorttext">Title</p> This is the description. $minimum 12 $default '20'`.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( description = `This is the description.` title = `Title` minimum = `12` default = `"20"` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_has_no_message( log = log message_severity_threshold = zif_aff_log=>c_message_type-info ).
  ENDMETHOD.


  METHOD required_max_exclmin.
    DATA(abap_doc_to_parse) = `<p class="shorttext">Title</p> This is the description. $exclusiveMinimum 12 $maximum 20 $required`.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( description = `This is the description.` title = `Title` exclusive_minimum = `12` maximum = `20` required = abap_true ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_has_no_message( log = log message_severity_threshold = zif_aff_log=>c_message_type-info ).
  ENDMETHOD.


  METHOD showalways_exclmax_multipleof.
    DATA(abap_doc_to_parse) = `<p class="shorttext">Title</p> This is the description. $exclusiveMaximum 12 $multipleOf 2 $showAlways `.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( description = `This is the description.` title = `Title` exclusive_maximum = `12` multiple_of = `2` showalways = abap_true ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_has_no_message( log = log message_severity_threshold = zif_aff_log=>c_message_type-info ).
  ENDMETHOD.


  METHOD enum_values.
    DATA(abap_doc_to_parse) = `<p class="shorttext">Title</p> This is the description. $values    {    @link    cl_aff_test_types_for_writer.data:enum_values    }`.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( title = `Title` description = `This is the description.` enumvalues_link = `cl_aff_test_types_for_writer.data:enum_values` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_has_no_message( log = log message_severity_threshold = zif_aff_log=>c_message_type-info ).
  ENDMETHOD.


  METHOD content_media_type.
    DATA(abap_doc_to_parse) = `<p class="shorttext">Title</p> This is the description.$contentMediaType     'text/html' `.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( title = `Title` description = `This is the description.` content_media_type = `text/html` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_has_no_message( log = log message_severity_threshold = zif_aff_log=>c_message_type-info ).
  ENDMETHOD.

  METHOD content_media_multiple_entries.
    DATA(abap_doc_to_parse) = `<p class="shorttext">Title</p> This is the description. $contentMediaType     'text/html' $contentMediaType     'text/html123' `.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( title = `Title` description = `This is the description.` content_media_type = `text/html` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = |There are several occurrences of annotation { zcl_aff_abap_doc_parser=>abap_doc_annotation-content_media_type } . First valid is used|
                                                              exp_type           = zif_aff_log=>c_message_type-info
                                                              exp_component_name = `Component Name` ).
  ENDMETHOD.

  METHOD content_media_type_used_wrong.
    DATA(abap_doc_to_parse) = `<p class="shorttext">Title</p> This is the description. $contentMediaType  text/html `. " opening and closing "'" are missing
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( title = `Title` description = `This is the description.` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = `Annotation $contentMediaType was used incorrectly`
                                                              exp_type           = zif_aff_log=>c_message_type-warning
                                                              exp_component_name = `Component Name` ).
  ENDMETHOD.


  METHOD content_encoding.
    DATA(abap_doc_to_parse) = `<p class="shorttext">Title</p> This is the description. $contentEncoding     'base64' `.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( title = `Title` description = `This is the description.` content_encoding = `base64` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_has_no_message( log = log message_severity_threshold = zif_aff_log=>c_message_type-info ).
  ENDMETHOD.

  METHOD content_encod_multiple_entries.
    DATA(abap_doc_to_parse) = `<p class="shorttext">Title</p> This is the description. $contentEncoding     'base64' $contentEncoding     'base42' `.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( title = `Title` description = `This is the description.` content_encoding = `base64` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = |There are several occurrences of annotation { zcl_aff_abap_doc_parser=>abap_doc_annotation-content_encoding } . First valid is used|
                                                              exp_type           = zif_aff_log=>c_message_type-info
                                                              exp_component_name = `Component Name` ).
  ENDMETHOD.

  METHOD content_encoding_used_wrong.
    DATA(abap_doc_to_parse) = `<p class="shorttext">Title</p> This is the description. $contentEncoding     base64 `. " opening and closing "'" are missing
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( title = `Title` description = `This is the description.` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = `Annotation $contentEncoding was used incorrectly`
                                                              exp_type           = zif_aff_log=>c_message_type-warning
                                                              exp_component_name = `Component Name` ).
  ENDMETHOD.


  METHOD default_with_link.
    DATA(abap_doc_to_parse) = `<p class="shorttext">Title</p> This is the description. $default {@link cl_aff_test_types_for_writer.data:enum_values.classic_badi } `.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( title = `Title` description = `This is the description.` default = `@link cl_aff_test_types_for_writer.data:enum_values.classic_badi` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_has_no_message( log = log message_severity_threshold = zif_aff_log=>c_message_type-info ).
  ENDMETHOD.


  METHOD too_many_titles_and_showalways.
    DATA(abap_doc_to_parse) = `<p class="shorttext">Title</p> <p class="shorttext">Title2</p> This is the description $default {@link cl_aff_test_types_for_writer.data:enum_values.classic_badi }  $showAlways $minimum 2 $showAlways`.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( title = `Title`  description = `This is the description` showalways = abap_true minimum = `2` default = `@link cl_aff_test_types_for_writer.data:enum_values.classic_badi` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = `There are several occurrences of annotation 'Title' . First valid is used`
                                                              exp_type           = zif_aff_log=>c_message_type-info
                                                              exp_component_name = `Component Name` ).

    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = |There are several occurrences of annotation { zcl_aff_abap_doc_parser=>abap_doc_annotation-show_always } . First valid is used|
                                                              exp_type           = zif_aff_log=>c_message_type-info
                                                              exp_component_name = `Component Name` ).
  ENDMETHOD.

  METHOD too_many_number_annotations.
    DATA(abap_doc_to_parse) = `Here are too many number annotations $minimum 4 $maximum 9 $maximum 19 $minimum 3 `.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( description = `Here are too many number annotations`  minimum = '4' maximum = '9' ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = |There are several occurrences of annotation { zcl_aff_abap_doc_parser=>abap_doc_annotation-minimum } . First valid is used|
                                                              exp_type           = zif_aff_log=>c_message_type-info
                                                              exp_component_name = `Component Name` ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = |There are several occurrences of annotation { zcl_aff_abap_doc_parser=>abap_doc_annotation-maximum } . First valid is used|
                                                              exp_type           = zif_aff_log=>c_message_type-info
                                                              exp_component_name = `Component Name` ).
  ENDMETHOD.

  METHOD too_many_default_mixed.
    DATA(abap_doc_to_parse) = `Here are too many defaults  $required $default '10' $minimum 4 $default {@link cl_aff_test_types_for_writer.data:enum_values.classic_badi } $default '11'`.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( description = `Here are too many defaults`  minimum = '4' default = `"10"` required = abap_true ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = |There are several occurrences of annotation { zcl_aff_abap_doc_parser=>abap_doc_annotation-default } . First valid is used|
                                                              exp_type           = zif_aff_log=>c_message_type-info
                                                              exp_component_name = `Component Name` ).
  ENDMETHOD.

  METHOD too_many_default_link.
    DATA(abap_doc_to_parse) = `Here are too many defaults  $required $default {@link cl_aff_test_types_for_writer.data:enum_values.classic_badi } $minimum 4 $default {@link cl_aff_test_types_for_writer.data:enum_values.classic_badi } `.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( description = `Here are too many defaults`  minimum = '4' default = `@link cl_aff_test_types_for_writer.data:enum_values.classic_badi` required = abap_true ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = |There are several occurrences of annotation { zcl_aff_abap_doc_parser=>abap_doc_annotation-default } . First valid is used|
                                                              exp_type           = zif_aff_log=>c_message_type-info
                                                              exp_component_name = `Component Name` ).
  ENDMETHOD.

  METHOD too_many_default_value.
    DATA(abap_doc_to_parse) = `Here are too many defaults  $required $default '10' $minimum 4 $default '19' `.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( description = `Here are too many defaults`  minimum = '4' default = `"10"` required = abap_true ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = |There are several occurrences of annotation { zcl_aff_abap_doc_parser=>abap_doc_annotation-default } . First valid is used|
                                                              exp_type           = zif_aff_log=>c_message_type-info
                                                              exp_component_name = `Component Name` ).
  ENDMETHOD.

  METHOD too_many_value_links.
    DATA(abap_doc_to_parse) = `Here are two many value links. $values { @link    cl_aff_test_types_for_writer.data:enum_values    } $values { @link    cl_aff_test_types_for_writer.data:enum_values } $required`.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( description = `Here are two many value links.` enumvalues_link = `cl_aff_test_types_for_writer.data:enum_values` required = abap_true ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = |There are several occurrences of annotation { zcl_aff_abap_doc_parser=>abap_doc_annotation-values } . First valid is used|
                                                              exp_type           = zif_aff_log=>c_message_type-info
                                                              exp_component_name = `Component Name` ).
  ENDMETHOD.


  METHOD too_many_required_annotations.
    DATA(abap_doc_to_parse) = `Here are too many required annotations. $required $minLength 5 $required $maxLength 10`.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( description = `Here are too many required annotations.` required = abap_true min_length = '5' max_length = '10' ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = |There are several occurrences of annotation { zcl_aff_abap_doc_parser=>abap_doc_annotation-required } . First valid is used|
                                                              exp_type           = zif_aff_log=>c_message_type-info
                                                              exp_component_name = `Component Name` ).
  ENDMETHOD.

  METHOD unknown_annotation.
    DATA(abap_doc_to_parse) = `Here is a unknown annoataion. $required $unknown`.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( description = `Here is a unknown annoataion.` required = abap_true ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text(
      log                = log
      exp_text           = `Annotation $unknown is unknown`
      exp_type           = zif_aff_log=>c_message_type-warning
      exp_component_name = `Component Name` ).
  ENDMETHOD.

  METHOD wrong_usage_default.
    DATA(abap_doc_to_parse) = `Wrong usage of default  $required $default 10 `.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name1`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( description = `Wrong usage of default` required = abap_true ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).

    abap_doc_to_parse = `Wrong usage of default  $required $default {cl_aff_test_types_for_writer.data:enum_values.classic_badi } `.
    act_abap_doc = parser->parse(
      EXPORTING
        component_name = `Component Name2`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( description = `Wrong usage of default` required = abap_true ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).

    zcl_aff_tools_unit_test_helper=>assert_log_contains_text(
      log                = log
      exp_text           = `Annotation $default was used incorrectly`
      exp_type           = zif_aff_log=>c_message_type-warning
      exp_component_name = `Component Name1` ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text(
      log                = log
      exp_text           = `Annotation $default was used incorrectly`
      exp_type           = zif_aff_log=>c_message_type-warning
      exp_component_name = `Component Name2` ).
  ENDMETHOD.

  METHOD wrong_usage_enum_values.
    DATA(abap_doc_to_parse) = `Wrong usage of values. $values { cl_aff_test_types_for_writer.data:enum_values} $required`.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( description = `Wrong usage of values.` required = abap_true ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text(
      log                = log
      exp_text           = `Annotation $values was used incorrectly`
      exp_type           = zif_aff_log=>c_message_type-warning
      exp_component_name = `Component Name` ).

  ENDMETHOD.

  METHOD wrong_value_number_annotation.
    DATA(abap_doc_to_parse) = `Wrong usage of minimum and maximum. $minimum '2' $maximum basjkasjdsa $default '3' `.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( description = `Wrong usage of minimum and maximum.` default = '"3"' ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = |No number was provided for annotation { zcl_aff_abap_doc_parser=>abap_doc_annotation-minimum }|
                                                              exp_type           = zif_aff_log=>c_message_type-warning
                                                              exp_component_name = `Component Name` ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = |No number was provided for annotation { zcl_aff_abap_doc_parser=>abap_doc_annotation-maximum }|
                                                              exp_type           = zif_aff_log=>c_message_type-warning
                                                              exp_component_name = `Component Name` ).
  ENDMETHOD.

  METHOD wrong_links.
    DATA(abap_doc_to_parse) = `Wrong links for default and values. $values{@link cl_aff_test_types_for_writer.data:enum_values.component} $default{@link cl_aff_test_types_for_writer.data:enum_values}`.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( description = `Wrong links for default and values.` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = |Link in annotation { zcl_aff_abap_doc_parser=>abap_doc_annotation-values } is incorrect|
                                                              exp_type           = zif_aff_log=>c_message_type-warning
                                                              exp_component_name = `Component Name` ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = |Link in annotation { zcl_aff_abap_doc_parser=>abap_doc_annotation-default } is incorrect|
                                                              exp_type           = zif_aff_log=>c_message_type-warning
                                                              exp_component_name = `Component Name` ).
  ENDMETHOD.

  METHOD description_at_false_position.
    DATA(abap_doc_to_parse) = `<p class="shorttext">Title</p> $minimum 12 This is the description at wrong position $default '20'`.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( title = `Title` minimum = `12` default = `"20"` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = zif_aff_log=>co_msg115
                                                              exp_component_name = `Component Name`
                                                              exp_type           = zif_aff_log=>c_message_type-warning ).
  ENDMETHOD.

  METHOD text_between_annotations.
    DATA(abap_doc_to_parse) = `<p class="shorttext">Title</p> Here is text between annotation $default {@link cl_aff_test_types_for_writer.data:enum_values.classic_badi} Some unused text $required`.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( description = `Here is text between annotation` title = `Title` required = abap_true default = `@link cl_aff_test_types_for_writer.data:enum_values.classic_badi` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = zif_aff_log=>co_msg116
                                                              exp_component_name = `Component Name`
                                                              exp_type           = zif_aff_log=>c_message_type-info ).
  ENDMETHOD.

  METHOD title_at_wrong_position.
    DATA(abap_doc_to_parse) = `Description first <p class="shorttext">This is the title at wrong position</p> $values{@link cl_aff_test_types_for_writer.data:enum_values} Unused Text`.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( description = `Description first` title = `This is the title at wrong position` enumvalues_link = `cl_aff_test_types_for_writer.data:enum_values` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = zif_aff_log=>co_msg116
                                                              exp_component_name = `Component Name`
                                                              exp_type           = zif_aff_log=>c_message_type-info ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = zif_aff_log=>co_msg113
                                                              exp_component_name = `Component Name`
                                                              exp_type           = zif_aff_log=>c_message_type-info ).
  ENDMETHOD.

  METHOD overwriting_enum_value.
    DATA(abap_doc_to_parse) = `<p class="shorttext">Field With Overwritten Enum Value</p> Field with overwritten enum value $enumValue 'ownValue'`.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( description = `Field with overwritten enum value` title = `Field With Overwritten Enum Value` enum_value = `ownValue` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_has_no_message( log = log message_severity_threshold = zif_aff_log=>c_message_type-info ).
  ENDMETHOD.

  METHOD too_many_enum_values.
    DATA(abap_doc_to_parse) = `<p class="shorttext">Field With Overwritten Enum Value</p> Field with overwritten enum value $enumValue 'ownValue' blablabl $enumValue 'ownValue2'`.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( description = `Field with overwritten enum value` title = `Field With Overwritten Enum Value` enum_value = `ownValue` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = |There are several occurrences of annotation { zcl_aff_abap_doc_parser=>abap_doc_annotation-enum_value } . First valid is used|
                                                              exp_type           = zif_aff_log=>c_message_type-info
                                                              exp_component_name = `Component Name` ).
  ENDMETHOD.

  METHOD enum_value_with_entity.
    DATA(abap_doc_to_parse) = `<p class="shorttext">Title</p> Description $enumValue 'a&apos;),val(&apos;T&apos;)=xml(&apos;b'`.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( title = `Title` description = `Description` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = zif_aff_log=>co_msg134
                                                              exp_type           = zif_aff_log=>c_message_type-warning
                                                              exp_component_name = `Component Name` ).
  ENDMETHOD.

  METHOD enum_value_with_double_quote.
    DATA(abap_doc_to_parse) = `<p class="shorttext">Title</p> Description $enumValue 'a"b'`.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( title = `Title` description = `Description` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = zif_aff_log=>co_msg134
                                                              exp_type           = zif_aff_log=>c_message_type-warning
                                                              exp_component_name = `Component Name` ).
  ENDMETHOD.

  METHOD enum_value_with_less_than.
    DATA(abap_doc_to_parse) = `<p class="shorttext">Title</p> Description $enumValue '<='`.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( title = `Title` description = `Description` enum_value = `<=` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_has_no_message( log = log message_severity_threshold = zif_aff_log=>c_message_type-info ).
  ENDMETHOD.

  METHOD default_with_entity.
    DATA(abap_doc_to_parse) = `Description $default 'a&apos;b'`.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( description = `Description` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = zif_aff_log=>co_msg134
                                                              exp_type           = zif_aff_log=>c_message_type-warning
                                                              exp_component_name = `Component Name` ).
  ENDMETHOD.

  METHOD pattern.
    DATA(abap_doc_to_parse) = `<p class="shorttext">Title</p> This is the description. $pattern '[a-z]*'`.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( title = `Title` description = `This is the description.` pattern = `[a-z]*` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_has_no_message( log = log message_severity_threshold = zif_aff_log=>c_message_type-info ).
  ENDMETHOD.

  METHOD pattern_with_colon.
    DATA(abap_doc_to_parse) = `<p class="shorttext">Title</p> This is the description. $pattern   :         '[a-z]*'`.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( title = `Title` description = `This is the description.` pattern = `[a-z]*` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_has_no_message( log = log message_severity_threshold = zif_aff_log=>c_message_type-info ).
  ENDMETHOD.

  METHOD pattern_no_single_quotes.
    DATA(abap_doc_to_parse) = `<p class="shorttext">Title</p> This is the description. $pattern [a-z]*`.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( title = `Title` description = `This is the description.` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = `Annotation $pattern was used incorrectly`
                                                              exp_type           = zif_aff_log=>c_message_type-warning
                                                              exp_component_name = `Component Name` ).
  ENDMETHOD.

  METHOD pattern_no_value.
    DATA(abap_doc_to_parse) = `<p class="shorttext">Title</p> This is the description. $pattern ''`.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( title = `Title` description = `This is the description.` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = `Annotation $pattern was used incorrectly`
                                                              exp_type           = zif_aff_log=>c_message_type-warning
                                                              exp_component_name = `Component Name` ).
  ENDMETHOD.

  METHOD too_many_patterns.
    DATA(abap_doc_to_parse) = `<p class="shorttext">Title</p> This is the description. $pattern '[a-z]*' $pattern '[A-Z]*'`.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( title = `Title` description = `This is the description.` pattern = `[a-z]*` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = |There are several occurrences of annotation { zcl_aff_abap_doc_parser=>abap_doc_annotation-pattern } . First valid is used|
                                                              exp_type           = zif_aff_log=>c_message_type-info
                                                              exp_component_name = `Component Name` ).
  ENDMETHOD.

  METHOD min_max_items.
    DATA(abap_doc_to_parse) = `<p class="shorttext">Title</p> This is the description. $minItems 1 $maxItems 5`.
    DATA(act_abap_doc) = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc_to_parse
      CHANGING
        log            = log ).
    exp_abap_doc = VALUE #( title = `Title` description = `This is the description.` min_items = '1' max_items = '5' ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
  ENDMETHOD.

  METHOD parse_condition_doc.
    result = parser->parse(
      EXPORTING
        component_name = `Component Name`
        to_parse       = abap_doc
      CHANGING
        log            = log ).
  ENDMETHOD.

  METHOD available_when.
    DATA(act_abap_doc) = parse_condition_doc( `<p class="shorttext">Title</p> This is the description. $availableWhen {@link .mode} = 'A'` ).
    exp_abap_doc = VALUE #( title = `Title` description = `This is the description.` available_when = `{@link .mode} = 'A'` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_has_no_message( log = log message_severity_threshold = zif_aff_log=>c_message_type-info ).
  ENDMETHOD.

  METHOD required_when.
    DATA(act_abap_doc) = parse_condition_doc( `<p class="shorttext">Title</p> This is the description. $requiredWhen {@link .flag} = abap_true` ).
    exp_abap_doc = VALUE #( title = `Title` description = `This is the description.` required_when = `{@link .flag} = abap_true` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_has_no_message( log = log message_severity_threshold = zif_aff_log=>c_message_type-info ).
  ENDMETHOD.

  METHOD condition_followed_by_annot.
    DATA(act_abap_doc) = parse_condition_doc( `<p class="shorttext">Title</p> This is the description. $availableWhen {@link .mode} = 'A' $minimum 1` ).
    exp_abap_doc = VALUE #( title = `Title` description = `This is the description.` available_when = `{@link .mode} = 'A'` minimum = `1` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_has_no_message( log = log message_severity_threshold = zif_aff_log=>c_message_type-info ).
  ENDMETHOD.

  METHOD both_conditions.
    DATA(act_abap_doc) = parse_condition_doc(
      `Description $requiredWhen {@link .flag} = true $availableWhen {@link .flag} = true` ).
    exp_abap_doc = VALUE #( description = `Description` required_when = `{@link .flag} = true` available_when = `{@link .flag} = true` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_has_no_message( log = log message_severity_threshold = zif_aff_log=>c_message_type-warning ).
  ENDMETHOD.

  METHOD condition_dollar_in_literal.
    DATA(act_abap_doc) = parse_condition_doc( `<p class="shorttext">Title</p> This is the description. $availableWhen {@link .mode} = '$minimum'` ).
    exp_abap_doc = VALUE #( title = `Title` description = `This is the description.` available_when = `{@link .mode} = '$minimum'` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_has_no_message( log = log message_severity_threshold = zif_aff_log=>c_message_type-info ).
  ENDMETHOD.

  METHOD condition_dollar_in_link.
    DATA(act_abap_doc) = parse_condition_doc( `<p class="shorttext">Title</p> This is the description. $availableWhen {@link $required} = 'A'` ).
    exp_abap_doc = VALUE #( title = `Title` description = `This is the description.` available_when = `{@link $required} = 'A'` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
  ENDMETHOD.

  METHOD condition_escaped_quote.
    DATA(act_abap_doc) = parse_condition_doc( `<p class="shorttext">Title</p> This is the description. $availableWhen {@link .mode} = 'it''s $pattern' $minimum 1` ).
    exp_abap_doc = VALUE #( title = `Title` description = `This is the description.` available_when = `{@link .mode} = 'it''s $pattern'` minimum = `1` ).
    cl_abap_unit_assert=>assert_equals( exp = exp_abap_doc act = act_abap_doc ).
    zcl_aff_tools_unit_test_helper=>assert_log_has_no_message( log = log message_severity_threshold = zif_aff_log=>c_message_type-info ).
  ENDMETHOD.

  METHOD condition_duplicate.
    DATA(act_abap_doc) = parse_condition_doc( `<p class="shorttext">Title</p> This is the description. $availableWhen {@link .a} = 'A' $availableWhen {@link .b} = 'B'` ).
    cl_abap_unit_assert=>assert_equals( exp = `#invalid` act = act_abap_doc-available_when ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = `Duplicate conditional annotation $availableWhen`
                                                              exp_type           = zif_aff_log=>c_message_type-error
                                                              exp_component_name = `Component Name` ).
  ENDMETHOD.

  METHOD condition_empty.
    DATA(act_abap_doc) = parse_condition_doc( `<p class="shorttext">Title</p> This is the description. $requiredWhen $minimum 1` ).
    cl_abap_unit_assert=>assert_equals( exp = `#invalid` act = act_abap_doc-required_when ).
    zcl_aff_tools_unit_test_helper=>assert_log_contains_text( log                = log
                                                              exp_text           = `Empty conditional annotation $requiredWhen`
                                                              exp_type           = zif_aff_log=>c_message_type-error
                                                              exp_component_name = `Component Name` ).
  ENDMETHOD.

ENDCLASS.
