class zcl_ajson definition
  public
  create public.

  public section.

    interfaces zif_ajson.

    class-methods parse
      importing
        !iv_json            type any
        !iv_freeze          type abap_bool default abap_false
        !iv_keep_item_order type abap_bool default abap_false
      returning
        value(ri_instance) type ref to zif_ajson
      raising
        zcx_ajson_error.

    methods constructor
      importing
        iv_keep_item_order type abap_bool default abap_false
        iv_format_datetime type abap_bool default abap_true
        iv_to_abap_corresponding_only type abap_bool default abap_false.

    class-methods new
      importing
        iv_keep_item_order type abap_bool default abap_false
        iv_format_datetime type abap_bool default abap_true
        iv_to_abap_corresponding_only type abap_bool default abap_false
      returning
        value(ri_instance) type ref to zif_ajson.

    class-methods normalize_path
      importing
        iv_path type string
      returning
        value(rv_path) type string.

  protected section.

  private section.

    aliases:
      mt_json_tree for zif_ajson~mt_json_tree.

    class-data go_float_regex type ref to cl_abap_regex.

    data ms_opts type zif_ajson=>ty_opts.
    data mo_owner type ref to zcl_ajson.
    data mo_parent type ref to zcl_ajson.
    data mv_base_path type string.
    data mv_revision type i.

    methods resolve_path
      importing
        iv_path type string
      returning
        value(rv_path) type string.
    methods get_tree
      returning
        value(rt_tree) type zif_ajson_types=>ty_nodes_ts
      raising
        zcx_ajson_error.
    methods check_view_path
      importing
        iv_path type string
        iv_allow_root type abap_bool default abap_false
      raising
        zcx_ajson_error.
    methods set_value
      importing
        iv_path type string
        iv_val type any
        iv_ignore_empty type abap_bool default abap_true
        iv_node_type type zif_ajson_types=>ty_node_type optional
        is_opts type zif_ajson=>ty_opts
      raising
        zcx_ajson_error.
    methods push_value
      importing
        iv_path type string
        iv_val type any
        is_opts type zif_ajson=>ty_opts
      raising
        zcx_ajson_error.
    methods touch_array_value
      importing
        iv_path type string
        iv_clear type abap_bool
        is_opts type zif_ajson=>ty_opts
      raising
        zcx_ajson_error.

    methods get_item
      importing
        iv_path        type string
      returning
        value(rv_item) type ref to zif_ajson_types=>ty_node.
    methods prove_path_exists
      importing
        iv_path              type string
      returning
        value(rr_end_node) type ref to zif_ajson_types=>ty_node
      raising
        zcx_ajson_error.
    methods delete_subtree
      importing
        iv_path           type string
        iv_name           type string
        ir_parent         type ref to zif_ajson_types=>ty_node optional
      returning
        value(rs_top_node) type zif_ajson_types=>ty_node.
    methods read_only_watchdog
      raising
        zcx_ajson_error.
ENDCLASS.



CLASS ZCL_AJSON IMPLEMENTATION.


  method check_view_path.
    if mo_owner is not bound.
      return.
    endif.
    if iv_allow_root = abap_false and normalize_path( iv_path ) = '/'.
      zcx_ajson_error=>raise( 'Cannot replace or delete the root of an in-place slice' ).
    endif.
    if mo_owner->get_item( mv_base_path ) is initial.
      zcx_ajson_error=>raise( 'The root of this in-place slice no longer exists' ).
    endif.
  endmethod.


  method constructor.
    ms_opts-keep_item_order = iv_keep_item_order.
    ms_opts-to_abap_corresponding_only = iv_to_abap_corresponding_only.
    zif_ajson~format_datetime( iv_format_datetime ).
  endmethod.


  method delete_subtree.

    data lv_parent_path type string.
    data lr_parent like ir_parent.
    data lv_prefix_length type i.
    data lv_first_index type i.
    data lv_last_index type i.
    field-symbols <child> like line of mt_json_tree.

    read table mt_json_tree into rs_top_node
      with table key
        path = iv_path
        name = iv_name.
    if sy-subrc <> 0.
      return. " Not found ? nothing to delete !
    endif.

    mv_revision = mv_revision + 1.
    delete mt_json_tree index sy-tabix. "#EC CI_SORTSEQ where path = iv_path and name = iv_name.

    if rs_top_node-children > 0. " only for objects and arrays
      lv_parent_path = iv_path && replace(
        val = iv_name sub = '/' with = cl_abap_char_utilities=>horizontal_tab occ = 0 ) && '/'.
      read table mt_json_tree transporting no fields with key path = lv_parent_path.
      if sy-subrc = 0.
        lv_first_index = sy-tabix.
        lv_prefix_length = strlen( lv_parent_path ).
        loop at mt_json_tree assigning <child> from lv_first_index.
          if strlen( <child>-path ) < lv_prefix_length
            or substring( val = <child>-path len = lv_prefix_length ) <> lv_parent_path.
            exit.
          endif.
          lv_last_index = sy-tabix.
        endloop.
        delete mt_json_tree from lv_first_index to lv_last_index. "#EC CI_SORTSEQ
      endif.
    endif.

    " decrement parent children
    if ir_parent is supplied.
      ir_parent->children = ir_parent->children - 1.
    else.
      lr_parent = get_item( iv_path ).
      if lr_parent is not initial.
        lr_parent->children = lr_parent->children - 1.
      endif.
    endif.

  endmethod.


  method get_item.

    if mo_owner is bound.
      rv_item = mo_owner->get_item( resolve_path( iv_path ) ).
      return.
    endif.

    data ls_path_name type zif_ajson_types=>ty_path_name.
    ls_path_name = lcl_utils=>split_path( iv_path ).

    read table mt_json_tree
      reference into rv_item
      with key
        path = ls_path_name-path
        name = ls_path_name-name.

  endmethod.


  method get_tree.
    data li_nodes type ref to zif_ajson_node_iterator.
    data ls_node type zif_ajson_types=>ty_node.

    if mo_owner is not bound.
      rt_tree = mt_json_tree.
      return.
    endif.
    li_nodes = zif_ajson~iterate_nodes( ).
    while li_nodes->has_next( ) = abap_true.
      ls_node = li_nodes->next( ).
      insert ls_node into table rt_tree.
    endwhile.
  endmethod.


  method new.
    create object ri_instance type zcl_ajson
      exporting
        iv_to_abap_corresponding_only = iv_to_abap_corresponding_only
        iv_format_datetime = iv_format_datetime
        iv_keep_item_order = iv_keep_item_order.
  endmethod.


  method normalize_path.
    rv_path = lcl_utils=>normalize_path( iv_path ).
  endmethod.


  method parse.

    data lo_instance type ref to zcl_ajson.
    data lo_parser type ref to lcl_json_parser.

    create object lo_instance
      exporting
        iv_keep_item_order = iv_keep_item_order.
    create object lo_parser.
    lo_instance->mt_json_tree = lo_parser->parse(
      iv_json            = iv_json
      iv_keep_item_order = iv_keep_item_order ).

    ri_instance = lo_instance.
    if iv_freeze = abap_true.
      ri_instance->freeze( ).
    endif.

  endmethod.


  method prove_path_exists.

    data lt_path type string_table.
    data lv_target_path type string.
    data lv_search_path type string.
    data lv_cur_path type string.
    data lv_cur_name type string.
    data lv_encoded_name type string.
    data lv_offset type i.
    data lv_name_length type i.
    data lv_has_escaped_names type abap_bool.
    data lv_check_existing type abap_bool.
    data lr_existing like rr_end_node.
    data ls_new_node like line of mt_json_tree.

    " Callers supply normalized paths with leading and trailing slashes.
    if iv_path = '/' and mt_json_tree is not initial.
      read table mt_json_tree reference into rr_end_node
        with table key path = '' name = ''.
      if sy-subrc = 0.
        return.
      endif.
    endif.
    lv_target_path = iv_path.
    if lv_target_path cs '//'.
      split lv_target_path at '/' into table lt_path.
      delete lt_path where table_line is initial.
      lv_target_path = '/' && concat_lines_of( table = lt_path sep = '/' ).
      if lt_path is not initial.
        lv_target_path = lv_target_path && '/'.
      endif.
    endif.
    lv_has_escaped_names = boolc( lv_target_path ca cl_abap_char_utilities=>horizontal_tab ).
    lv_search_path = lv_target_path.

    if mt_json_tree is not initial.
      " Try the requested parent and its immediate ancestor first.
      do 2 times.
        if lv_search_path = '/'.
          clear: lv_cur_path, lv_cur_name.
        else.
          lv_offset = find( val = lv_search_path sub = '/' occ = -2 ) + 1.
          lv_cur_path = substring( val = lv_search_path len = lv_offset ).
          lv_name_length = strlen( lv_search_path ) - lv_offset - 1.
          lv_cur_name = substring( val = lv_search_path off = lv_offset len = lv_name_length ).
          if lv_has_escaped_names = abap_true.
            lv_cur_name = replace(
              val = lv_cur_name sub = cl_abap_char_utilities=>horizontal_tab with = '/' occ = 0 ).
          endif.
        endif.
        read table mt_json_tree reference into rr_end_node
          with table key path = lv_cur_path name = lv_cur_name.
        if sy-subrc = 0 or lv_search_path = '/'.
          exit.
        endif.
        lv_search_path = lv_cur_path.
      enddo.
      if rr_end_node is not bound.
        lv_search_path = '/'.
        read table mt_json_tree reference into rr_end_node
          with table key path = '' name = ''.
        lv_check_existing = boolc( sy-subrc = 0 ).
      endif.
    else.
      lv_search_path = '/'.
    endif.

    if rr_end_node is not bound.
      mv_revision = mv_revision + 1.
      clear ls_new_node.
      ls_new_node-type = zif_ajson_types=>node_type-object.
      insert ls_new_node into table mt_json_tree reference into rr_end_node.
    endif.

    lv_cur_path = lv_search_path.
    " Reuse the existing prefix, then create only the missing suffix.
    while lv_cur_path <> lv_target_path.
      lv_offset = strlen( lv_cur_path ).
      lv_name_length = find( val = lv_target_path sub = '/' off = lv_offset ) - lv_offset.
      lv_encoded_name = substring( val = lv_target_path off = lv_offset len = lv_name_length ).
      lv_cur_name = lv_encoded_name.
      if lv_has_escaped_names = abap_true.
        lv_cur_name = replace(
          val = lv_cur_name sub = cl_abap_char_utilities=>horizontal_tab with = '/' occ = 0 ).
      endif.
      if lv_check_existing = abap_true.
        read table mt_json_tree reference into lr_existing
          with table key path = lv_cur_path name = lv_cur_name.
        if sy-subrc = 0.
          rr_end_node = lr_existing.
          lv_cur_path = lv_cur_path && lv_encoded_name && '/'.
          continue.
        endif.
        lv_check_existing = abap_false.
      endif.
      mv_revision = mv_revision + 1.
      clear ls_new_node.
      rr_end_node->children = rr_end_node->children + 1.
      if rr_end_node->type = zif_ajson_types=>node_type-array.
        ls_new_node-index = lcl_utils=>validate_array_index(
          iv_path = lv_cur_path
          iv_index = lv_cur_name ).
      endif.
      ls_new_node-path = lv_cur_path.
      ls_new_node-name = lv_cur_name.
      ls_new_node-type = zif_ajson_types=>node_type-object.
      insert ls_new_node into table mt_json_tree reference into rr_end_node.
      lv_cur_path = lv_cur_path && lv_encoded_name && '/'.
    endwhile.

  endmethod.


  method push_value.
    data lr_parent type ref to zif_ajson_types=>ty_node.
    data lr_new_node type ref to zif_ajson_types=>ty_node.

    lr_parent = get_item( iv_path ).

    if lr_parent is initial.
      zcx_ajson_error=>raise( |Path [{ iv_path }] does not exist| ).
    endif.

    if lr_parent->type <> zif_ajson_types=>node_type-array.
      zcx_ajson_error=>raise( |Path [{ iv_path }] is not array| ).
    endif.

    data lt_new_nodes type zif_ajson_types=>ty_nodes_tt.
    data ls_new_path type zif_ajson_types=>ty_path_name.
    data lv_new_index type i.

    lv_new_index     = lr_parent->children + 1.
    ls_new_path-path = lcl_utils=>normalize_path( iv_path ).
    ls_new_path-name = |{ lv_new_index }|.

    lt_new_nodes = lcl_abap_to_json=>convert(
      is_opts            = is_opts
      iv_data   = iv_val
      is_prefix = ls_new_path ).
    read table lt_new_nodes index 1 reference into lr_new_node. " assume first record is the array item - not ideal !
    assert sy-subrc = 0.
    lr_new_node->index = lv_new_index.

    " update data
    mv_revision = mv_revision + 1.
    lr_parent->children = lv_new_index.
    insert lines of lt_new_nodes into table mt_json_tree.
  endmethod.


  method read_only_watchdog.
    if ms_opts-read_only = abap_true.
      zcx_ajson_error=>raise( 'This json instance is read only' ).
    endif.
    if mo_parent is bound.
      mo_parent->read_only_watchdog( ).
    endif.
  endmethod.


  method resolve_path.
    rv_path = iv_path.
    if mo_owner is bound.
      rv_path = mv_base_path && substring( val = normalize_path( iv_path ) off = 1 ).
    endif.
  endmethod.


  method set_value.
    data ls_split_path type zif_ajson_types=>ty_path_name.
    data lr_parent type ref to zif_ajson_types=>ty_node.
    data ls_deleted_node type zif_ajson_types=>ty_node.
    data lv_item_order type zif_ajson_types=>ty_node-order.
    data lt_new_nodes type zif_ajson_types=>ty_nodes_tt.

    if iv_val is initial and iv_ignore_empty = abap_true and iv_node_type is initial.
      return. " nothing to assign
    endif.

    if iv_node_type is not initial
      and iv_node_type <> zif_ajson_types=>node_type-boolean and iv_node_type <> zif_ajson_types=>node_type-null
      and iv_node_type <> zif_ajson_types=>node_type-number and iv_node_type <> zif_ajson_types=>node_type-string.
      zcx_ajson_error=>raise( |Unexpected type { iv_node_type }| ).
    endif.

    ls_split_path = lcl_utils=>split_path( iv_path ).
    if ls_split_path is initial. " Assign root, exceptional processing
      if iv_node_type is not initial.
        lt_new_nodes = lcl_abap_to_json=>insert_with_type(
          is_opts            = is_opts
          iv_data            = iv_val
          iv_type            = iv_node_type
          is_prefix          = ls_split_path ).
      else.
        lt_new_nodes = lcl_abap_to_json=>convert(
          is_opts            = is_opts
          iv_data            = iv_val
          is_prefix          = ls_split_path ).
      endif.
      mv_revision = mv_revision + 1.
      clear mt_json_tree.
      insert lines of lt_new_nodes into table mt_json_tree.
      return.
    endif.

    " Ensure whole path exists
    lr_parent = prove_path_exists( ls_split_path-path ).
    assert lr_parent is not initial.

    " delete if exists with subtree
    ls_deleted_node = delete_subtree(
      ir_parent = lr_parent
      iv_path   = ls_split_path-path
      iv_name   = ls_split_path-name ).
    lv_item_order = ls_deleted_node-order.

    " convert to json
    data lv_array_index type i.

    if lr_parent->type = zif_ajson_types=>node_type-array.
      lv_array_index = lcl_utils=>validate_array_index(
        iv_path  = ls_split_path-path
        iv_index = ls_split_path-name ).
    elseif lr_parent->type = zif_ajson_types=>node_type-object
      and lv_item_order = 0 and is_opts-keep_item_order = abap_true.
      lv_item_order = lr_parent->children + 1.
    endif.

    if iv_node_type is not initial.
      lt_new_nodes = lcl_abap_to_json=>insert_with_type(
        is_opts            = is_opts
        iv_item_order      = lv_item_order
        iv_data            = iv_val
        iv_type            = iv_node_type
        iv_array_index     = lv_array_index
        is_prefix          = ls_split_path ).
    else.
      lt_new_nodes = lcl_abap_to_json=>convert(
        is_opts            = is_opts
        iv_item_order      = lv_item_order
        iv_data            = iv_val
        iv_array_index     = lv_array_index
        is_prefix          = ls_split_path ).
    endif.

    " update nodes
    if lines( lt_new_nodes ) > 0.
      mv_revision = mv_revision + 1.
      lr_parent->children = lr_parent->children + 1.
      insert lines of lt_new_nodes into table mt_json_tree.
    endif.
  endmethod.


  method touch_array_value.
    data lr_node type ref to zif_ajson_types=>ty_node.
    data ls_deleted_node type zif_ajson_types=>ty_node.
    data ls_new_node like line of mt_json_tree.
    data ls_split_path type zif_ajson_types=>ty_path_name.
    ls_split_path = lcl_utils=>split_path( iv_path ).
    if ls_split_path is initial. " Assign root, exceptional processing
      if get_item( '/' ) is initial.
        mv_revision = mv_revision + 1.
      endif.
      ls_new_node-path = ls_split_path-path.
      ls_new_node-name = ls_split_path-name.
      ls_new_node-type = zif_ajson_types=>node_type-array.
      insert ls_new_node into table mt_json_tree.
      return.
    endif.

    if iv_clear = abap_true.
      ls_deleted_node = delete_subtree(
        iv_path = ls_split_path-path
        iv_name = ls_split_path-name ).
    else.
      lr_node = get_item( iv_path ).
    endif.

    if lr_node is initial. " Or node was cleared

      data lr_parent type ref to zif_ajson_types=>ty_node.
      lr_parent = prove_path_exists( ls_split_path-path ).
      assert lr_parent is not initial.

      mv_revision = mv_revision + 1.
      lr_parent->children = lr_parent->children + 1.

      ls_new_node-path = ls_split_path-path.
      ls_new_node-name = ls_split_path-name.
      ls_new_node-type = zif_ajson_types=>node_type-array.

      if is_opts-keep_item_order = abap_true.
        if ls_deleted_node is not initial.
          ls_new_node-order = ls_deleted_node-order.
        else.
          ls_new_node-order = lr_parent->children.
        endif.
      endif.

      insert ls_new_node into table mt_json_tree.

    elseif lr_node->type <> zif_ajson_types=>node_type-array.
      zcx_ajson_error=>raise( |Path [{ iv_path }] already used and is not array| ).
    endif.
  endmethod.


  method zif_ajson~array_to_string_table.
    if mo_owner is bound.
      rt_string_table = mo_owner->zif_ajson~array_to_string_table( resolve_path( iv_path ) ).
      return.
    endif.

    data lv_normalized_path type string.
    data lr_node type ref to zif_ajson_types=>ty_node.
    field-symbols <item> like line of mt_json_tree.

    lv_normalized_path = lcl_utils=>normalize_path( iv_path ).
    lr_node = get_item( iv_path ).

    if lr_node is initial.
      zcx_ajson_error=>raise( |Path not found: { iv_path }| ).
    endif.
    if lr_node->type <> zif_ajson_types=>node_type-array.
      zcx_ajson_error=>raise( |Array expected at: { iv_path }| ).
    endif.

    loop at mt_json_tree assigning <item> where path = lv_normalized_path.
      case <item>-type.
        when zif_ajson_types=>node_type-number or zif_ajson_types=>node_type-string.
          append <item>-value to rt_string_table.
        when zif_ajson_types=>node_type-null.
          append '' to rt_string_table.
        when zif_ajson_types=>node_type-boolean.
          data lv_tmp type string.
          if <item>-value = 'true'.
            lv_tmp = abap_true.
          else.
            clear lv_tmp.
          endif.
          append lv_tmp to rt_string_table.
        when others.
          zcx_ajson_error=>raise( |Cannot convert [{ <item>-type
            }] to string at [{ <item>-path }{ <item>-name }]| ).
      endcase.
    endloop.
  endmethod.


  method zif_ajson~clear.
    read_only_watchdog( ).
    check_view_path( '/' ).
    mv_revision = mv_revision + 1.
    clear mt_json_tree.
  endmethod.


  method zif_ajson~clone.
    data lo_new_instance type ref to zcl_ajson.

    create object lo_new_instance
      exporting
        iv_to_abap_corresponding_only = me->zif_ajson~opts( )-to_abap_corresponding_only
        iv_format_datetime            = me->zif_ajson~opts( )-format_datetime
        iv_keep_item_order            = me->zif_ajson~opts( )-keep_item_order.

    lo_new_instance->mt_json_tree = get_tree( ).
    ri_json = lo_new_instance.
  endmethod.


  method zif_ajson~delete.
    read_only_watchdog( ).

    if mo_owner is bound.
      check_view_path( iv_path ).
      mo_owner->zif_ajson~delete( resolve_path( iv_path ) ).
      ri_json = me.
      return.
    endif.
    data ls_split_path type zif_ajson_types=>ty_path_name.
    ls_split_path = lcl_utils=>split_path( iv_path ).

    delete_subtree(
      iv_path = ls_split_path-path
      iv_name = ls_split_path-name ).

    ri_json = me.
  endmethod.


  method zif_ajson~exists.
    rv_exists = boolc( get_item( iv_path ) is not initial ).
  endmethod.


  method zif_ajson~filter.
    if ii_filter is not bound.
      zcx_ajson_error=>raise( 'Filter not bound' ).
    endif.

    data lo_new_instance type ref to zcl_ajson.
    data lo_mutator_queue type ref to lcl_mutator_queue.

    create object lo_new_instance
      exporting
        iv_to_abap_corresponding_only = me->zif_ajson~opts( )-to_abap_corresponding_only
        iv_format_datetime            = me->zif_ajson~opts( )-format_datetime
        iv_keep_item_order            = me->zif_ajson~opts( )-keep_item_order.

    create object lo_mutator_queue.
    lo_mutator_queue->add( lcl_filter_runner=>new( ii_filter ) ).
    lo_mutator_queue->lif_mutator_runner~run(
      exporting
        it_source_tree = get_tree( )
      importing
        et_dest_tree = lo_new_instance->mt_json_tree ).

    ri_json = lo_new_instance.
  endmethod.


  method zif_ajson~format_datetime.
    ms_opts-format_datetime = iv_use_iso.
    ri_json = me.
  endmethod.


  method zif_ajson~freeze.
    ms_opts-read_only = abap_true.
  endmethod.


  method zif_ajson~get.

    data lr_item type ref to zif_ajson_types=>ty_node.
    lr_item = get_item( iv_path ).
    if lr_item is not initial.
      rv_value = lr_item->value.
    endif.

  endmethod.


  method zif_ajson~get_boolean.

    data lr_item type ref to zif_ajson_types=>ty_node.
    lr_item = get_item( iv_path ).
    if lr_item is initial or lr_item->type = zif_ajson_types=>node_type-null.
      return.
    elseif lr_item->type = zif_ajson_types=>node_type-boolean.
      rv_value = boolc( lr_item->value = 'true' ).
    elseif lr_item->value is not initial.
      rv_value = abap_true.
    endif.

  endmethod.


  method zif_ajson~get_date.

    data lr_item type ref to zif_ajson_types=>ty_node.
    data lv_y type c length 4.
    data lv_m type c length 2.
    data lv_d type c length 2.

    lr_item = get_item( iv_path ).

    if lr_item is not initial and lr_item->type = zif_ajson_types=>node_type-string.
      find first occurrence of regex '^(\d{4})-(\d{2})-(\d{2})(T|$)' "#EC NOTEXT
        in lr_item->value
        submatches lv_y lv_m lv_d ##REGEX_POSIX.
      concatenate lv_y lv_m lv_d into rv_value.
    endif.

  endmethod.


  method zif_ajson~get_integer.

    data lr_item type ref to zif_ajson_types=>ty_node.
    lr_item = get_item( iv_path ).
    if lr_item is not initial and lr_item->type = zif_ajson_types=>node_type-number.
      rv_value = lr_item->value.
    endif.

  endmethod.


  method zif_ajson~get_node_type.

    data lr_item type ref to zif_ajson_types=>ty_node.
    lr_item = get_item( iv_path ).
    if lr_item is not initial.
      rv_node_type = lr_item->type.
    endif.

  endmethod.


  method zif_ajson~get_number.

    data lr_item type ref to zif_ajson_types=>ty_node.
    lr_item = get_item( iv_path ).
    if lr_item is not initial and lr_item->type = zif_ajson_types=>node_type-number.
      rv_value = lr_item->value.
    endif.

  endmethod.


  method zif_ajson~get_string.

    data lr_item type ref to zif_ajson_types=>ty_node.
    lr_item = get_item( iv_path ).
    if lr_item is not initial and lr_item->type <> zif_ajson_types=>node_type-null.
      rv_value = lr_item->value.
    endif.

  endmethod.


  method zif_ajson~get_timestamp.

    data lo_to_abap type ref to lcl_json_to_abap.
    data lr_item type ref to zif_ajson_types=>ty_node.

    lr_item = get_item( iv_path ).

    if lr_item is initial.
      return.
    endif.

    create object lo_to_abap.

    try.
      rv_value = lo_to_abap->to_timestamp( lr_item->value ).
    catch zcx_ajson_error.
      return.
    endtry.

  endmethod.


  method zif_ajson~get_timestampl.

    data lo_to_abap type ref to lcl_json_to_abap.
    data lr_item type ref to zif_ajson_types=>ty_node.

    lr_item = get_item( iv_path ).

    if lr_item is initial.
      return.
    endif.

    create object lo_to_abap.

    try.
      rv_value = lo_to_abap->to_timestampl( lr_item->value ).
    catch zcx_ajson_error.
      return.
    endtry.

  endmethod.


  method zif_ajson~is_empty.
    if mo_owner is bound.
      rv_yes = boolc( get_item( '/' ) is initial ).
    else.
      rv_yes = boolc( lines( mt_json_tree ) = 0 ).
    endif.
  endmethod.


  method zif_ajson~iterate_nodes.
    data lo_owner type ref to zcl_ajson.
    data lr_tree type ref to zif_ajson_types=>ty_nodes_ts.
    data lr_revision type ref to i.
    data lv_base_path type string.

    lo_owner = me.
    lv_base_path = '/'.
    if mo_owner is bound.
      lo_owner = mo_owner.
      lv_base_path = mv_base_path.
    endif.
    get reference of lo_owner->mt_json_tree into lr_tree.
    get reference of lo_owner->mv_revision into lr_revision.
    create object ri_iterator type lcl_tree_iterator
      exporting
        ir_tree = lr_tree
        ir_revision = lr_revision
        iv_base_path = lv_base_path
        iv_path = resolve_path( iv_path )
        iv_children_only = iv_children_only.
  endmethod.


  method zif_ajson~keep_item_order.
    ms_opts-keep_item_order = abap_true.
    ri_json = me.
  endmethod.


  method zif_ajson~map.
    if ii_mapper is not bound.
      zcx_ajson_error=>raise( 'Mapper not bound' ).
    endif.

    data lo_new_instance type ref to zcl_ajson.
    data lo_mutator_queue type ref to lcl_mutator_queue.

    create object lo_new_instance
      exporting
        iv_to_abap_corresponding_only = me->zif_ajson~opts( )-to_abap_corresponding_only
        iv_format_datetime            = me->zif_ajson~opts( )-format_datetime
        iv_keep_item_order            = me->zif_ajson~opts( )-keep_item_order.

    create object lo_mutator_queue.
    lo_mutator_queue->add( lcl_mapper_runner=>new( ii_mapper ) ).
    lo_mutator_queue->lif_mutator_runner~run(
      exporting
        it_source_tree = get_tree( )
      importing
        et_dest_tree = lo_new_instance->mt_json_tree ).

    ri_json = lo_new_instance.
  endmethod.


  method zif_ajson~members.
    if mo_owner is bound.
      rt_members = mo_owner->zif_ajson~members( resolve_path( iv_path ) ).
      return.
    endif.

    data lv_normalized_path type string.
    field-symbols <item> like line of mt_json_tree.

    lv_normalized_path = lcl_utils=>normalize_path( iv_path ).

    loop at mt_json_tree assigning <item> where path = lv_normalized_path.
      append <item>-name to rt_members.
    endloop.
  endmethod.


  method zif_ajson~opts.
    data ls_parent_opts type zif_ajson=>ty_opts.
    rs_opts = ms_opts.
    if mo_parent is bound.
      ls_parent_opts = mo_parent->zif_ajson~opts( ).
      rs_opts-read_only = boolc( rs_opts-read_only = abap_true or ls_parent_opts-read_only = abap_true ).
    endif.
  endmethod.


  method zif_ajson~push.
    read_only_watchdog( ).
    if mo_owner is bound.
      check_view_path( iv_path = iv_path iv_allow_root = abap_true ).
      mo_owner->push_value(
        iv_path = resolve_path( iv_path )
        iv_val = iv_val
        is_opts = ms_opts ).
    else.
      push_value(
        iv_path = iv_path
        iv_val = iv_val
        is_opts = ms_opts ).
    endif.
    ri_json = me.
  endmethod.


  method zif_ajson~set.
    read_only_watchdog( ).
    if mo_owner is bound.
      check_view_path( iv_path ).
      mo_owner->set_value(
        iv_path = resolve_path( iv_path )
        iv_val = iv_val
        iv_ignore_empty = iv_ignore_empty
        iv_node_type = iv_node_type
        is_opts = ms_opts ).
    else.
      set_value(
        iv_path = iv_path
        iv_val = iv_val
        iv_ignore_empty = iv_ignore_empty
        iv_node_type = iv_node_type
        is_opts = ms_opts ).
    endif.
    ri_json = me.
  endmethod.


  method zif_ajson~setx.

    data lv_path type string.
    data lv_val type string.
    data lv_int type i.
    data lv_dec type decfloat34.
    data lv_last type i.

    if iv_param is initial.
      ri_json = me.
      return.
    endif.

    split iv_param at ':' into lv_path lv_val.
    condense lv_path.
    condense lv_val.

    if lv_val is initial.
      ri_json = me.
      return. " Hmm ? or empty string ? or null ?
    endif.

    if go_float_regex is not bound.
      create object go_float_regex exporting pattern = '^([1-9][0-9]*|0)\.[0-9]+$' ##REGEX_POSIX.
      " expects fractional, because ints are detected separately
    endif.

    if lv_val = 'null'.
      zif_ajson~set_null( lv_path ).
    elseif lv_val = 'true'.
      zif_ajson~set_boolean(
        iv_path = lv_path
        iv_val  = abap_true ).
    elseif lv_val = 'false'.
      zif_ajson~set_boolean(
        iv_path = lv_path
        iv_val  = abap_false ).
    elseif lv_val co '0123456789'.
      lv_int = lv_val.
      zif_ajson~set_integer(
        iv_path = lv_path
        iv_val  = lv_int ).
    elseif lv_val co '0123456789.' and go_float_regex->create_matcher( text = lv_val )->match( ) = abap_true.
      lv_dec = lv_val.
      zif_ajson~set(
        iv_path = lv_path
        iv_val  = lv_dec ).
    elseif lv_val+0(1) = '{' or lv_val+0(1) = '['.
      "Expect object/array, but no further checks, parser will catch errors
      zif_ajson~set(
        iv_path = lv_path
        iv_val  = parse(
          iv_json = lv_val
          iv_keep_item_order = ms_opts-keep_item_order ) ).
    else. " string
      lv_last = strlen( lv_val ) - 1.
      if lv_val+0(1) = '"' and lv_val+lv_last(1) = '"'.
        lv_val = substring(
          val = lv_val
          off = 1
          len = lv_last - 1 ).
      endif.
      zif_ajson~set_string(
        iv_path = lv_path
        iv_val  = lv_val ).
    endif.

    ri_json = me.

  endmethod.


  method zif_ajson~set_boolean.

    ri_json = me.

    data lv_bool type abap_bool.
    lv_bool = boolc( iv_val is not initial ).
    zif_ajson~set(
      iv_ignore_empty = abap_false
      iv_path = iv_path
      iv_val  = lv_bool ).

  endmethod.


  method zif_ajson~set_date.

    ri_json = me.

    data lv_val type string.
    lv_val = lcl_abap_to_json=>format_date( iv_val ).

    zif_ajson~set(
      iv_ignore_empty = abap_false
      iv_path = iv_path
      iv_val  = lv_val ).

  endmethod.


  method zif_ajson~set_integer.

    ri_json = me.

    zif_ajson~set(
      iv_ignore_empty = abap_false
      iv_path = iv_path
      iv_val  = iv_val ).

  endmethod.


  method zif_ajson~set_null.

    ri_json = me.

    data lv_null_ref type ref to data.
    zif_ajson~set(
      iv_ignore_empty = abap_false
      iv_path = iv_path
      iv_val  = lv_null_ref ).

  endmethod.


  method zif_ajson~set_string.

    ri_json = me.

    data lv_val type string.
    lv_val = iv_val.
    zif_ajson~set(
      iv_ignore_empty = abap_false
      iv_path = iv_path
      iv_val  = lv_val ).

  endmethod.


  method zif_ajson~set_timestamp.

    ri_json = me.

    data lv_timestamp_iso type string.
    lv_timestamp_iso = lcl_abap_to_json=>format_timestamp( iv_val ).

    zif_ajson~set(
      iv_ignore_empty = abap_false
      iv_path = iv_path
      iv_val  = lv_timestamp_iso ).

  endmethod.


  method zif_ajson~set_timestampl.

    ri_json = me.

    data lv_timestamp_iso type string.
    lv_timestamp_iso = lcl_abap_to_json=>format_timestampl( iv_val ).

    zif_ajson~set(
      iv_ignore_empty = abap_false
      iv_path = iv_path
      iv_val  = lv_timestamp_iso ).

  endmethod.


  method zif_ajson~slice.
    data lo_section type ref to zcl_ajson.
    data ls_item like line of mt_json_tree.
    data lr_item type ref to zif_ajson_types=>ty_node.
    data lv_path type string.
    data lv_path_len type i.
    data lv_first_index type i.

    if iv_in_place = abap_true.
      lr_item = get_item( iv_path ).
      if lr_item is initial.
        return.
      endif.
      create object lo_section.
      lo_section->mo_owner = mo_owner.
      if lo_section->mo_owner is not bound.
        lo_section->mo_owner = me.
      endif.
      lo_section->mo_parent = me.
      lo_section->mv_base_path = normalize_path( resolve_path( iv_path ) ).
      lo_section->ms_opts = zif_ajson~opts( ).
    elseif mo_owner is bound.
      ri_json = mo_owner->zif_ajson~slice( resolve_path( iv_path ) ).
      return.
    else.
      lr_item = get_item( iv_path ).
      if lr_item is initial.
        return.
      endif.
      create object lo_section.
      ls_item = lr_item->*.
      clear: ls_item-path, ls_item-name, ls_item-order.
      insert ls_item into table lo_section->mt_json_tree.
      if ls_item-children > 0.
        lv_path = normalize_path( iv_path ).
        lv_path_len = strlen( lv_path ).
        read table mt_json_tree transporting no fields with key path = lv_path.
        if sy-subrc = 0.
          lv_first_index = sy-tabix.
          " Literal prefix matching also supports names containing '*' and '+'.
          loop at mt_json_tree into ls_item from lv_first_index.
            if ls_item-path = lv_path.
              ls_item-path = '/'.
            else.
              if strlen( ls_item-path ) < lv_path_len
                or substring( val = ls_item-path len = lv_path_len ) <> lv_path.
                exit.
              endif.
              ls_item-path = substring( val = ls_item-path off = lv_path_len - 1 ).
            endif.
            insert ls_item into table lo_section->mt_json_tree.
          endloop.
        endif.
      endif.
    endif.
    ri_json = lo_section.
  endmethod.


  method zif_ajson~stringify.
    rv_json = lcl_json_serializer=>stringify(
      it_json_tree       = get_tree( )
      iv_keep_item_order = ms_opts-keep_item_order
      iv_indent          = iv_indent ).
  endmethod.


  method zif_ajson~touch_array.
    read_only_watchdog( ).
    if mo_owner is bound.
      check_view_path( iv_path = iv_path iv_allow_root = boolc( iv_clear = abap_false ) ).
      if normalize_path( iv_path ) = '/'
        and zif_ajson~get_node_type( iv_path ) <> zif_ajson_types=>node_type-array.
        zcx_ajson_error=>raise( 'Cannot replace the root of an in-place slice with an array' ).
      endif.
      mo_owner->touch_array_value(
        iv_path = resolve_path( iv_path )
        iv_clear = iv_clear
        is_opts = ms_opts ).
    else.
      touch_array_value(
        iv_path = iv_path
        iv_clear = iv_clear
        is_opts = ms_opts ).
    endif.
    ri_json = me.
  endmethod.


  method zif_ajson~to_abap.
    data lo_to_abap type ref to lcl_json_to_abap.

    clear ev_container.
    create object lo_to_abap
      exporting
        iv_corresponding  = boolc( iv_corresponding = abap_true or ms_opts-to_abap_corresponding_only = abap_true )
        ii_refs_initiator = ii_refs_initiator.

    lo_to_abap->to_abap(
      exporting
        it_nodes    = get_tree( )
      changing
        c_container = ev_container ).
  endmethod.


  method zif_ajson~to_abap_corresponding_only.
    ms_opts-to_abap_corresponding_only = iv_enable.
    ri_json = me.
  endmethod.
ENDCLASS.
