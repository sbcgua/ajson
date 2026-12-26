**********************************************************************
* UTIL
**********************************************************************

class lcl_nodes_helper definition final.
  public section.

    data mt_nodes type zif_ajson_types=>ty_nodes_tt read-only.

    methods add
      importing
        iv_str type string.
    methods sorted
      returning
        value(rt_nodes) type zif_ajson_types=>ty_nodes_ts.

endclass.

class lcl_nodes_helper implementation.
  method add.

    field-symbols <n> like line of mt_nodes.
    data lv_children type string.
    data lv_index type string.

    append initial line to mt_nodes assigning <n>.

    split iv_str at '|' into
      <n>-path
      <n>-name
      <n>-type
      <n>-value
      lv_index
      lv_children.
    condense <n>-path.
    condense <n>-name.
    condense <n>-type.
    condense <n>-value.
    <n>-index = lv_index.
    <n>-children = lv_children.

  endmethod.

  method sorted.
    rt_nodes = mt_nodes.
  endmethod.
endclass.

**********************************************************************
* PARSER
**********************************************************************

class ltcl_parser_test definition final
  for testing
  risk level harmless
  duration short.

  public section.

    class-methods sample_json
      importing
        iv_separator   type string optional
      returning
        value(rv_json) type string.

endclass.

class ltcl_parser_test implementation.

  method sample_json.

    rv_json =
      '{\n' &&
      '  "string": "abc",\n' &&
      '  "number": 123,\n' &&
      '  "float": 123.45,\n' &&
      '  "boolean": true,\n' &&
      '  "false": false,\n' &&
      '  "null": null,\n' &&
      '  "date": "2020-03-15",\n' &&
      '  "issues": [\n' &&
      '    {\n' &&
      '      "message": "Indentation problem ...",\n' &&
      '      "key": "indentation",\n' &&
      '      "start": {\n' &&
      '        "row": 4,\n' &&
      '        "col": 3\n' &&
      '      },\n' &&
      '      "end": {\n' &&
      '        "row": 4,\n' &&
      '        "col": 26\n' &&
      '      },\n' &&
      '      "filename": "./zxxx.prog.abap"\n' &&
      '    },\n' &&
      '    {\n' &&
      '      "message": "Remove space before XXX",\n' &&
      '      "key": "space_before_dot",\n' &&
      '      "start": {\n' &&
      '        "row": 3,\n' &&
      '        "col": 21\n' &&
      '      },\n' &&
      '      "end": {\n' &&
      '        "row": 3,\n' &&
      '        "col": 22\n' &&
      '      },\n' &&
      '      "filename": "./zxxx.prog.abap"\n' &&
      '    }\n' &&
      '  ]\n' &&
      '}'.

    replace all occurrences of '\n' in rv_json with iv_separator.

  endmethod.

endclass.

**********************************************************************
* JSON UTILITIES
**********************************************************************

class ltcl_json_utils definition
  for testing
  risk level harmless
  duration short
  final.

  private section.

    methods json_diff for testing raising zcx_ajson_error.
    methods json_diff_types for testing raising zcx_ajson_error.
    methods json_diff_arrays for testing raising zcx_ajson_error.
    methods json_merge for testing raising zcx_ajson_error.
    methods json_sort for testing raising zcx_ajson_error.
    methods is_equal for testing raising zcx_ajson_error.

    methods iterate_array for testing raising zcx_ajson_error.
    methods iterate_object for testing raising zcx_ajson_error.

    methods iterate_array_writable for testing raising zcx_ajson_error.

endclass.

class ltcl_json_utils implementation.

  method json_diff.

    data:
      lv_json       type string,
      lo_util       type ref to zcl_ajson_utilities,
      lo_insert     type ref to zif_ajson,
      lo_delete     type ref to zif_ajson,
      lo_change     type ref to zif_ajson,
      lo_insert_exp type ref to lcl_nodes_helper,
      lo_delete_exp type ref to lcl_nodes_helper,
      lo_change_exp type ref to lcl_nodes_helper.

    lv_json =
      '{\n' &&
      '  "string": "abc",\n' && " no changes
      '  "number": 789,\n' &&   " changed value
      '  "float": 123.45,\n' &&
      '  "boolean": "true",\n' && " changed type
      '  "true": true,\n' &&    " insert
*      '  "false": false,\n' &&    " delete
      '  "null": null,\n' &&
      '  "date": "2020-03-15",\n' &&
      '  "issues": [\n' &&
      '    {\n' &&
      '      "message": "Indentation problem ...",\n' &&
      '      "key": "indentation",\n' &&
      '      "start": {\n' &&
      '        "row": 5,\n' &&  " array change
      '        "col": 3\n' &&
      '      },\n' &&
      '      "end": {\n' &&
      '        "new": 1,\n' &&  " array insert
*      '        "row": 4,\n' && " array delete
      '        "col": 26\n' &&
      '      },\n' &&
      '      "filename": "./zxxx.prog.abap"\n' &&
      '    },\n' &&
      '    {\n' &&
      '      "message": "Remove space before XXX",\n' &&
      '      "key": "space_before_dot",\n' &&
      '      "start": {\n' &&
      '        "row": 3,\n' &&
      '        "col": 21\n' &&
      '      },\n' &&
      '      "end": {\n' &&
      '        "row": 3,\n' &&
      '        "col": 22\n' &&
      '      },\n' &&
      '      "filename": "./zxxx.prog.abap"\n' &&
      '    }\n' &&
      '  ]\n' &&
      '}'.

    replace all occurrences of '\n' in lv_json with cl_abap_char_utilities=>newline.

    create object lo_insert_exp.
    lo_insert_exp->add( '                |        |object |        |0|3' ).
    lo_insert_exp->add( '/               |boolean |str    |true    |0|0' ). " changed type (insert new)
    lo_insert_exp->add( '/               |issues  |array  |        |0|1' ).
    lo_insert_exp->add( '/               |true    |bool   |true    |0|0' ). " insert
    lo_insert_exp->add( '/issues/        |1       |object |        |1|1' ).
    lo_insert_exp->add( '/issues/1/      |end     |object |        |0|1' ).
    lo_insert_exp->add( '/issues/1/end/  |new     |num    |1       |0|0' ). " array insert

    create object lo_delete_exp.
    lo_delete_exp->add( '                |        |object |        |0|3' ).
    lo_delete_exp->add( '/               |boolean |bool   |true    |0|0' ). " changed type (delete old)
    lo_delete_exp->add( '/               |false   |bool   |false   |0|0' ). " delete
    lo_delete_exp->add( '/               |issues  |array  |        |0|1' ).
    lo_delete_exp->add( '/issues/        |1       |object |        |1|1' ).
    lo_delete_exp->add( '/issues/1/      |end     |object |        |0|1' ).
    lo_delete_exp->add( '/issues/1/end/  |row     |num    |4       |0|0' ). " array delete

    create object lo_change_exp.
    lo_change_exp->add( '                |        |object |        |0|2' ).
    lo_change_exp->add( '/               |issues  |array  |        |0|1' ).
    lo_change_exp->add( '/               |number  |num    |789     |0|0' ). " changed value
    lo_change_exp->add( '/issues/        |1       |object |        |1|1' ).
    lo_change_exp->add( '/issues/1/      |start   |object |        |0|1' ).
    lo_change_exp->add( '/issues/1/start/|row     |num    |5       |0|0' ). " array change

    create object lo_util.

    lo_util->diff(
      exporting
        iv_json_a = ltcl_parser_test=>sample_json( )
        iv_json_b = lv_json
      importing
        eo_insert = lo_insert
        eo_delete = lo_delete
        eo_change = lo_change ).

    cl_abap_unit_assert=>assert_equals(
      act = lo_insert->mt_json_tree
      exp = lo_insert_exp->mt_nodes ).

    cl_abap_unit_assert=>assert_equals(
      act = lo_delete->mt_json_tree
      exp = lo_delete_exp->mt_nodes ).

    cl_abap_unit_assert=>assert_equals(
      act = lo_change->mt_json_tree
      exp = lo_change_exp->mt_nodes ).

  endmethod.

  method json_diff_types.

    data:
      lv_json_a     type string,
      lv_json_b     type string,
      lo_util       type ref to zcl_ajson_utilities,
      lo_insert     type ref to zif_ajson,
      lo_delete     type ref to zif_ajson,
      lo_change     type ref to zif_ajson,
      lo_insert_exp type ref to lcl_nodes_helper,
      lo_delete_exp type ref to lcl_nodes_helper.

    " Change single value to array
    lv_json_a =
      '{\n' &&
      '  "string": "abc",\n' &&
      '  "number": 123\n' &&
      '}'.

    lv_json_b =
      '{\n' &&
      '  "string": [\n' &&
      '    "a",\n' &&
      '    "b",\n' &&
      '    "c"\n' &&
      '  ],\n' &&
      '  "number": 123\n' &&
      '}'.

    replace all occurrences of '\n' in lv_json_a with cl_abap_char_utilities=>newline.
    replace all occurrences of '\n' in lv_json_b with cl_abap_char_utilities=>newline.

    create object lo_insert_exp.
    lo_insert_exp->add( '                |        |object |        |0|1' ).
    lo_insert_exp->add( '/               |string  |array  |        |0|3' ).
    lo_insert_exp->add( '/string/        |1       |str    |a       |1|0' ).
    lo_insert_exp->add( '/string/        |2       |str    |b       |2|0' ).
    lo_insert_exp->add( '/string/        |3       |str    |c       |3|0' ).

    create object lo_delete_exp.
    lo_delete_exp->add( '                |        |object |        |0|1' ).
    lo_delete_exp->add( '/               |string  |str    |abc     |0|0' ).

    create object lo_util.

    lo_util->diff(
      exporting
        iv_json_a = lv_json_a
        iv_json_b = lv_json_b
      importing
        eo_insert = lo_insert
        eo_delete = lo_delete
        eo_change = lo_change ).

    cl_abap_unit_assert=>assert_equals(
      act = lo_insert->mt_json_tree
      exp = lo_insert_exp->mt_nodes ).

    cl_abap_unit_assert=>assert_equals(
      act = lo_delete->mt_json_tree
      exp = lo_delete_exp->mt_nodes ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lo_change->mt_json_tree )
      exp = 0 ).

    " Change array to single value
    lo_util->diff(
      exporting
        iv_json_a = lv_json_b
        iv_json_b = lv_json_a
      importing
        eo_insert = lo_insert
        eo_delete = lo_delete
        eo_change = lo_change ).

    cl_abap_unit_assert=>assert_equals(
      act = lo_insert->mt_json_tree
      exp = lo_delete_exp->mt_nodes ).

    cl_abap_unit_assert=>assert_equals(
      act = lo_delete->mt_json_tree
      exp = lo_insert_exp->mt_nodes ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lo_change->mt_json_tree )
      exp = 0 ).

  endmethod.

  method json_diff_arrays.

    data:
      lv_json_a     type string,
      lv_json_b     type string,
      lo_util       type ref to zcl_ajson_utilities,
      lo_insert     type ref to zif_ajson,
      lo_delete     type ref to zif_ajson,
      lo_change     type ref to zif_ajson,
      lo_insert_exp type ref to lcl_nodes_helper.

    " Add empty array
    lv_json_a =
      '{\n' &&
      '  "number": 123\n' &&
      '}'.

    lv_json_b =
      '{\n' &&
      '  "names": [],\n' &&
      '  "number": 123\n' &&
      '}'.

    replace all occurrences of '\n' in lv_json_a with cl_abap_char_utilities=>newline.
    replace all occurrences of '\n' in lv_json_b with cl_abap_char_utilities=>newline.

    create object lo_util.

    " Empty arrays are ignored by default
    lo_util->diff(
      exporting
        iv_json_a = lv_json_a
        iv_json_b = lv_json_b
      importing
        eo_insert = lo_insert
        eo_delete = lo_delete
        eo_change = lo_change ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lo_insert->mt_json_tree )
      exp = 0 ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lo_delete->mt_json_tree )
      exp = 0 ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lo_change->mt_json_tree )
      exp = 0 ).

    " Keep empty arrays
    lo_util->diff(
      exporting
        iv_json_a = lv_json_a
        iv_json_b = lv_json_b
        iv_keep_empty_arrays = abap_true
      importing
        eo_insert = lo_insert
        eo_delete = lo_delete
        eo_change = lo_change ).

    create object lo_insert_exp.
    lo_insert_exp->add( '                |        |object |        |0|1' ).
    lo_insert_exp->add( '/               |names   |array  |        |0|0' ).

    cl_abap_unit_assert=>assert_equals(
      act = lo_insert->mt_json_tree
      exp = lo_insert_exp->mt_nodes ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lo_delete->mt_json_tree )
      exp = 0 ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lo_change->mt_json_tree )
      exp = 0 ).

  endmethod.

  method json_merge.

    data:
      lv_json_a    type string,
      lv_json_b    type string,
      lo_util      type ref to zcl_ajson_utilities,
      lo_merge     type ref to zif_ajson,
      lo_merge_exp type ref to lcl_nodes_helper.

    " Merge new value of b into a
    lv_json_a =
      '{\n' &&
      '  "string": [\n' &&
      '    "a",\n' &&
      '    "c"\n' &&
      '  ],\n' &&
      '  "number": 123\n' &&
      '}'.

    lv_json_b =
      '{\n' &&
      '  "string": [\n' &&
      '    "a",\n' &&
      '    "b"\n' && " new array value
      '  ],\n' &&
      '  "number": 456,\n' && " existing values are not overwritten
      '  "float": 123.45\n' &&
      '}'.

    replace all occurrences of '\n' in lv_json_a with cl_abap_char_utilities=>newline.
    replace all occurrences of '\n' in lv_json_b with cl_abap_char_utilities=>newline.

    create object lo_merge_exp.
    lo_merge_exp->add( '                |        |object |        |0|3' ).
    lo_merge_exp->add( '/               |float   |num    |123.45  |0|0' ).
    lo_merge_exp->add( '/               |number  |num    |123     |0|0' ).
    lo_merge_exp->add( '/               |string  |array  |        |0|3' ).
    lo_merge_exp->add( '/string/        |1       |str    |a       |1|0' ).
    lo_merge_exp->add( '/string/        |2       |str    |c       |2|0' ).
    lo_merge_exp->add( '/string/        |3       |str    |b       |3|0' ).

    create object lo_util.

    lo_merge = lo_util->merge(
      iv_json_a = lv_json_a
      iv_json_b = lv_json_b ).

    cl_abap_unit_assert=>assert_equals(
      act = lo_merge->mt_json_tree
      exp = lo_merge_exp->mt_nodes ).

  endmethod.

  method json_sort.

    data:
      lv_json       type string,
      lo_util       type ref to zcl_ajson_utilities,
      lv_sorted     type string,
      lv_sorted_exp type string.

    lv_json =
      '{\n' &&
      '  "string": "abc",\n' &&
      '  "number": 789,\n' &&
      '  "float": 123.45,\n' &&
      '  "boolean": "true",\n' &&
      '  "true": true,\n' &&
      '  "false": false,\n' &&
      '  "null": null,\n' &&
      '  "date": "2020-03-15"\n' &&
      '}'.

    replace all occurrences of '\n' in lv_json with cl_abap_char_utilities=>newline.

    lv_sorted_exp =
      '{\n' &&
      '  "boolean": "true",\n' &&
      '  "date": "2020-03-15",\n' &&
      '  "false": false,\n' &&
      '  "float": 123.45,\n' &&
      '  "null": null,\n' &&
      '  "number": 789,\n' &&
      '  "string": "abc",\n' &&
      '  "true": true\n' &&
      '}'.

    replace all occurrences of '\n' in lv_sorted_exp with cl_abap_char_utilities=>newline.

    create object lo_util.

    lv_sorted = lo_util->sort( iv_json = lv_json ).

    cl_abap_unit_assert=>assert_equals(
      act = lv_sorted
      exp = lv_sorted_exp ).

  endmethod.

  method is_equal.

    cl_abap_unit_assert=>assert_equals(
      act = zcl_ajson_utilities=>new( )->is_equal(
        ii_json_a = zcl_ajson=>parse( '{"a":1,"b":2}' )
        ii_json_b = zcl_ajson=>parse( '{"a":1,"b":2}' ) )
      exp = abap_true ).

    cl_abap_unit_assert=>assert_equals(
      act = zcl_ajson_utilities=>new( )->is_equal(
        iv_json_a = '{"a":1,"b":2}'
        iv_json_b = '{"a":1,"b":2}' )
      exp = abap_true ).

    cl_abap_unit_assert=>assert_equals(
      act = zcl_ajson_utilities=>new( )->is_equal(
        iv_json_a = '{"a":1,"b":2}'
        iv_json_b = '{"a":1,"b":3}' )
      exp = abap_false ).

    cl_abap_unit_assert=>assert_equals(
      act = zcl_ajson_utilities=>new( )->is_equal(
        iv_json_a = '{"a":1,"b":2}'
        iv_json_b = '{"a":1,"b":2,"c":3}' )
      exp = abap_false ).

    cl_abap_unit_assert=>assert_equals(
      act = zcl_ajson_utilities=>new( )->is_equal(
        iv_json_a = '{"a":1,"b":2,"c":3}'
        iv_json_b = '{"a":1,"b":2}' )
      exp = abap_false ).

  endmethod.


  method iterate_array.

    data li_cut type ref to zif_ajson.
    data li_iterator type ref to zif_ajson_iterator.
    data lx type ref to zcx_ajson_error.

    li_cut = zcl_ajson=>new( ).
    li_cut->touch_array( '/a' ).
    li_cut->touch_array( '/b' ).
    li_cut->touch_array( '/c' ).
    li_cut->touch_array( '/empty' ).
    li_cut->push(
      iv_path = '/a'
      iv_val  = 1 ).
    li_cut->push(
      iv_path = '/a'
      iv_val  = 2 ).
    li_cut->push(
      iv_path = '/b'
      iv_val  = 3 ).
    li_cut->push(
      iv_path = '/b'
      iv_val  = 4 ).
    li_cut->push(
      iv_path = '/c'
      iv_val  = 5 ).
    li_cut->push(
      iv_path = '/c'
      iv_val  = 6 ).

    data lt_data type table of string.
    data li_json_item type ref to zif_ajson.

    li_iterator = zcl_ajson_utilities=>iterate_array(
      ii_json = li_cut
      iv_path = '/b' ).
    while li_iterator->has_next( ) = abap_true.
      li_json_item = li_iterator->next( ).
      append li_json_item->get( '/' ) to lt_data.
    endwhile.

    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_data )
      exp = 2 ).
    cl_abap_unit_assert=>assert_equals(
      act = concat_lines_of( table = lt_data sep = ',' )
      exp = '3,4' ).

    clear lt_data.
    li_iterator = zcl_ajson_utilities=>iterate_array(
      ii_json = li_cut
      iv_path = '/empty' ).
    while li_iterator->has_next( ) = abap_true.
      li_json_item = li_iterator->next( ).
      append li_json_item->get( '/' ) to lt_data.
    endwhile.
    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_data )
      exp = 0 ).

    try.
      zcl_ajson_utilities=>iterate_array(
        ii_json = li_cut
        iv_path = '/notexisting' ).
      cl_abap_unit_assert=>fail( ).
    catch zcx_ajson_error into lx.
      cl_abap_unit_assert=>assert_char_cp(
        act = lx->get_text( )
        exp = 'Path not found*' ).
    endtry.

    try.
      zcl_ajson_utilities=>iterate_array(
        ii_json = li_cut
        iv_path = '/' ).
      cl_abap_unit_assert=>fail( ).
    catch zcx_ajson_error into lx.
      cl_abap_unit_assert=>assert_char_cp(
        act = lx->get_text( )
        exp = 'Array expected*' ).
    endtry.

  endmethod.

  method iterate_object.

    data li_cut type ref to zif_ajson.
    data li_iterator type ref to zif_ajson_iterator.
    data lx type ref to zcx_ajson_error.

    li_cut = zcl_ajson=>new( ).
    li_cut->touch_array( '/array' ).
    li_cut->set(
      iv_path = '/b/b'
      iv_val  = 1 ).
    li_cut->set(
      iv_path = '/b/c'
      iv_val  = 2 ).
    li_cut->set(
      iv_path = '/x/y'
      iv_val  = 3 ).

    data lt_data type table of string.
    data li_json_item type ref to zif_ajson.

    li_iterator = zcl_ajson_utilities=>iterate_object(
      ii_json = li_cut
      iv_path = '/b' ).
    while li_iterator->has_next( ) = abap_true.
      li_json_item = li_iterator->next( ).
      append li_json_item->get( '/' ) to lt_data.
    endwhile.

    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_data )
      exp = 2 ).
    cl_abap_unit_assert=>assert_equals(
      act = concat_lines_of( table = lt_data sep = ',' )
      exp = '1,2' ).

    try.
      zcl_ajson_utilities=>iterate_object(
        ii_json = li_cut
        iv_path = '/notexisting' ).
      cl_abap_unit_assert=>fail( ).
    catch zcx_ajson_error into lx.
      cl_abap_unit_assert=>assert_char_cp(
        act = lx->get_text( )
        exp = 'Path not found*' ).
    endtry.

    try.
      zcl_ajson_utilities=>iterate_object(
        ii_json = li_cut
        iv_path = '/array' ).
      cl_abap_unit_assert=>fail( ).
    catch zcx_ajson_error into lx.
      cl_abap_unit_assert=>assert_char_cp(
        act = lx->get_text( )
        exp = 'Object expected*' ).
    endtry.

  endmethod.

  method iterate_array_writable.

    data li_base type ref to zif_ajson.
    data li_iterator type ref to zif_ajson_iterator.
    data li_json_item type ref to zif_ajson.
    data lv_num type i.

    li_base = zcl_ajson=>parse( ltcl_parser_test=>sample_json( ) ).

    cl_abap_unit_assert=>assert_equals(
      act = li_base->exists( '/issues/1/num' )
      exp = abap_false ).

    li_iterator = zcl_ajson_utilities=>iterate_array(
      ii_json = li_base
      iv_in_place = abap_true
      iv_path = '/issues' ).
    while li_iterator->has_next( ) = abap_true.
      lv_num = lv_num + 1.
      li_json_item = li_iterator->next( ).
      li_json_item->set(
        iv_path = '/num'
        iv_val  = lv_num ).
    endwhile.

    cl_abap_unit_assert=>assert_equals(
      act = li_base->get_number( '/issues/1/num' )
      exp = 1 ).
    cl_abap_unit_assert=>assert_equals(
      act = li_base->get_number( '/issues/2/num' )
      exp = 2 ).

  endmethod.

endclass.

class ltcl_writable_iterator definition final for testing risk level harmless duration short.
  private section.
    methods nested_arrays for testing raising zcx_ajson_error.
    methods nested_objects for testing raising zcx_ajson_error.
    methods retained_items for testing raising zcx_ajson_error.
    methods copy_mode for testing raising zcx_ajson_error.
    methods special_member_names for testing raising zcx_ajson_error.
    methods item_structure_changes for testing raising zcx_ajson_error.
endclass.

class ltcl_writable_iterator implementation.
  method nested_arrays.
    data li_json type ref to zif_ajson.
    data li_outer type ref to zif_ajson_iterator.
    data li_inner type ref to zif_ajson_iterator.
    data li_outer_item type ref to zif_ajson.
    data li_item type ref to zif_ajson.
    data lv_count type i.

    li_json = zcl_ajson=>parse( '{"items":[{"groups":[{"id":1},{"id":2}]},{"groups":[{"id":3}]}]}' ).
    li_outer = zcl_ajson_utilities=>iterate_array(
      ii_json = li_json iv_path = '/items' iv_in_place = abap_true ).
    while li_outer->has_next( ) = abap_true.
      li_outer_item = li_outer->next( ).
      li_inner = zcl_ajson_utilities=>iterate_array(
        ii_json = li_outer_item iv_path = '/groups' iv_in_place = abap_true ).
      while li_inner->has_next( ) = abap_true.
        li_item = li_inner->next( ).
        lv_count = lv_count + 1.
        li_item->set_integer( iv_path = '/n' iv_val = lv_count ).
      endwhile.
    endwhile.
    cl_abap_unit_assert=>assert_equals( act = lv_count exp = 3 ).
    cl_abap_unit_assert=>assert_equals( act = li_json->get_integer( '/items/1/groups/1/n' ) exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = li_json->get_integer( '/items/1/groups/2/n' ) exp = 2 ).
    cl_abap_unit_assert=>assert_equals( act = li_json->get_integer( '/items/2/groups/1/n' ) exp = 3 ).
  endmethod.

  method nested_objects.
    data li_json type ref to zif_ajson.
    data li_outer type ref to zif_ajson_iterator.
    data li_inner type ref to zif_ajson_iterator.
    data li_outer_item type ref to zif_ajson.
    data li_item type ref to zif_ajson.

    li_json = zcl_ajson=>parse( '{"items":{"b":{"details":{"n":2}},"a":{"details":{"n":1}}}}' ).
    li_outer = zcl_ajson_utilities=>iterate_object(
      ii_json = li_json iv_path = '/items' iv_in_place = abap_true ).
    while li_outer->has_next( ) = abap_true.
      li_outer_item = li_outer->next( ).
      li_inner = zcl_ajson_utilities=>iterate_object(
        ii_json = li_outer_item iv_path = '/' iv_in_place = abap_true ).
      li_item = li_inner->next( ).
      li_item->set_integer( iv_path = '/new' iv_val = li_item->get_integer( '/n' ) ).
      cl_abap_unit_assert=>assert_false( li_inner->has_next( ) ).
    endwhile.
    cl_abap_unit_assert=>assert_equals( act = li_json->get_integer( '/items/a/details/new' ) exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = li_json->get_integer( '/items/b/details/new' ) exp = 2 ).
  endmethod.

  method retained_items.
    data li_json type ref to zif_ajson.
    data li_iterator type ref to zif_ajson_iterator.
    data li_first type ref to zif_ajson.
    data li_item type ref to zif_ajson.
    data lv_count type i.
    data begin of ls_item.
    data id type i.
    data end of ls_item.

    li_json = zcl_ajson=>parse( '{"items":[]}' ).
    do 12 times.
      ls_item-id = sy-index.
      li_json->push( iv_path = '/items' iv_val = ls_item ).
    enddo.
    li_iterator = zcl_ajson_utilities=>iterate_array(
      ii_json = li_json iv_path = '/items' iv_in_place = abap_true ).
    while li_iterator->has_next( ) = abap_true.
      li_item = li_iterator->next( ).
      lv_count = lv_count + 1.
      cl_abap_unit_assert=>assert_equals( act = li_item->get_integer( '/id' ) exp = lv_count ).
      if li_first is not bound.
        li_first = li_item.
      endif.
    endwhile.
    cl_abap_unit_assert=>assert_equals( act = lv_count exp = 12 ).
    cl_abap_unit_assert=>assert_initial( li_iterator->next( ) ).
    li_first->set_integer( iv_path = '/n' iv_val = 100 ).
    li_item->set_integer( iv_path = '/n' iv_val = 1200 ).
    cl_abap_unit_assert=>assert_equals( act = li_json->get_integer( '/items/1/n' ) exp = 100 ).
    cl_abap_unit_assert=>assert_equals( act = li_json->get_integer( '/items/12/n' ) exp = 1200 ).
    cl_abap_unit_assert=>assert_initial( li_item->mt_json_tree ).
  endmethod.

  method copy_mode.
    data li_json type ref to zif_ajson.
    data li_view type ref to zif_ajson.
    data li_iterator type ref to zif_ajson_iterator.
    data li_item type ref to zif_ajson.

    li_json = zcl_ajson=>parse( '{"a":{"items":[{"n":1}]}}' ).
    li_view = li_json->slice( iv_path = '/a' iv_in_place = abap_true ).
    li_iterator = zcl_ajson_utilities=>iterate_array( ii_json = li_view iv_path = '/items' ).
    li_item = li_iterator->next( ).
    cl_abap_unit_assert=>assert_not_initial( li_item->mt_json_tree ).
    li_item->set_integer( iv_path = '/n' iv_val = 2 ).
    cl_abap_unit_assert=>assert_equals( act = li_json->get_integer( '/a/items/1/n' ) exp = 1 ).
    li_iterator = zcl_ajson_utilities=>iterate_object( ii_json = li_json iv_path = '/a' ).
    li_item = li_iterator->next( ).
    li_item->push( iv_path = '/' iv_val = 3 ).
    cl_abap_unit_assert=>assert_false( li_json->exists( '/a/items/2' ) ).
  endmethod.

  method special_member_names.
    data li_json type ref to zif_ajson.
    data li_iterator type ref to zif_ajson_iterator.
    data li_item type ref to zif_ajson.
    data lv_count type i.

    li_json = zcl_ajson=>parse( '{"items":{"a/b":{"v":1},"a*":{"v":2},"ab":{"v":3}}}' ).
    li_iterator = zcl_ajson_utilities=>iterate_object(
      ii_json = li_json iv_path = '/items' iv_in_place = abap_true ).
    while li_iterator->has_next( ) = abap_true.
      li_item = li_iterator->next( ).
      li_item->set_integer( iv_path = '/n' iv_val = li_item->get_integer( '/v' ) ).
      lv_count = lv_count + 1.
    endwhile.
    cl_abap_unit_assert=>assert_equals( act = lv_count exp = 3 ).
    cl_abap_unit_assert=>assert_equals( act = li_json->get_integer( |/items/a\tb/n| ) exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = li_json->get_integer( '/items/a*/n' ) exp = 2 ).
    cl_abap_unit_assert=>assert_equals( act = li_json->get_integer( '/items/ab/n' ) exp = 3 ).
  endmethod.

  method item_structure_changes.
    data li_json type ref to zif_ajson.
    data li_iterator type ref to zif_ajson_iterator.
    data li_item type ref to zif_ajson.
    data lv_count type i.

    li_json = zcl_ajson=>parse( '{"items":[{"old":{"x":1}},{"old":{"x":2}}]}' ).
    li_iterator = zcl_ajson_utilities=>iterate_array(
      ii_json = li_json iv_path = '/items' iv_in_place = abap_true ).
    while li_iterator->has_next( ) = abap_true.
      li_item = li_iterator->next( ).
      lv_count = lv_count + 1.
      li_item->delete( '/old' )->set_integer( iv_path = '/new/deep/n' iv_val = lv_count ).
      li_item->touch_array( '/array' )->push( iv_path = '/array' iv_val = lv_count ).
    endwhile.
    cl_abap_unit_assert=>assert_equals( act = lv_count exp = 2 ).
    cl_abap_unit_assert=>assert_equals( act = li_json->get_integer( '/items/1/new/deep/n' ) exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = li_json->get_integer( '/items/2/array/1' ) exp = 2 ).
    cl_abap_unit_assert=>assert_false( li_json->exists( '/items/1/old' ) ).
    cl_abap_unit_assert=>assert_false( li_json->exists( '/items/2/old' ) ).
  endmethod.
endclass.
