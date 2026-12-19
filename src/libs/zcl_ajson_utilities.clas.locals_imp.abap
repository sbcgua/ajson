**********************************************************************
* ITERATOR
**********************************************************************

class lcl_node_iterator definition final.
  public section.
    interfaces zif_ajson_iterator.
    methods constructor
      importing
        ii_json type ref to zif_ajson
        iv_path type string
        iv_node_type type zif_ajson_types=>ty_node_type
        iv_in_place type abap_bool default abap_false
      raising
        zcx_ajson_error.

  private section.
    data mi_json type ref to zif_ajson.
    data mt_paths type string_table.
    data mv_position type i value 1.
    data mv_in_place type abap_bool.
endclass.

class lcl_node_iterator implementation.

  method constructor.
    data lv_node_type type zif_ajson_types=>ty_node_type.
    data li_nodes type ref to zif_ajson_node_iterator.
    data ls_node type zif_ajson_types=>ty_node.
    data lv_path type string.

    if not ( iv_node_type = zif_ajson_types=>node_type-array or iv_node_type = zif_ajson_types=>node_type-object ).
      zcx_ajson_error=>raise( |Iterator can iterate arrays or objects only ("{ iv_node_type }" passed)| ).
    endif.
    mi_json = ii_json.
    mv_in_place = iv_in_place.
    lv_node_type = ii_json->get_node_type( iv_path ).
    if lv_node_type is initial.
      zcx_ajson_error=>raise( |Path not found: { iv_path }| ).
    elseif iv_node_type = zif_ajson_types=>node_type-array and lv_node_type <> iv_node_type.
      zcx_ajson_error=>raise( |Array expected at: { iv_path }| ).
    elseif iv_node_type = zif_ajson_types=>node_type-object and lv_node_type <> iv_node_type.
      zcx_ajson_error=>raise( |Object expected at: { iv_path }| ).
    endif.

    " Snapshot membership before caller code can modify any item.
    li_nodes = ii_json->iterate_nodes( iv_path = iv_path iv_children_only = abap_true ).
    while li_nodes->has_next( ) = abap_true.
      ls_node = li_nodes->next( ).
      lv_path = ls_node-path && replace(
        val = ls_node-name
        sub = '/'
        with = cl_abap_char_utilities=>horizontal_tab
        occ = 0 ).
      append lv_path to mt_paths.
    endwhile.
  endmethod.

  method zif_ajson_iterator~has_next.
    rv_yes = boolc( mv_position <= lines( mt_paths ) ).
  endmethod.

  method zif_ajson_iterator~next.
    data lv_path type string.
    read table mt_paths index mv_position into lv_path.
    if sy-subrc <> 0.
      return.
    endif.
    ri_item = mi_json->slice( iv_path = lv_path iv_in_place = mv_in_place ).
    mv_position = mv_position + 1.
  endmethod.
endclass.
