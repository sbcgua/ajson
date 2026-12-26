**********************************************************************
* UTILS
**********************************************************************

interface lif_kind.

  types ty_kind type c length 1.

  constants:
    any         type ty_kind value cl_abap_typedescr=>typekind_any,
    date        type ty_kind value cl_abap_typedescr=>typekind_date,
    time        type ty_kind value cl_abap_typedescr=>typekind_time,
    packed      type ty_kind value cl_abap_typedescr=>typekind_packed,
    table       type ty_kind value cl_abap_typedescr=>typekind_table,
    struct_flat type ty_kind value cl_abap_typedescr=>typekind_struct1,
    struct_deep type ty_kind value cl_abap_typedescr=>typekind_struct2,
    data_ref    type ty_kind value cl_abap_typedescr=>typekind_dref,
    object_ref  type ty_kind value cl_abap_typedescr=>typekind_oref,
    utclong     type ty_kind value 'p', " cl_abap_typedescr=>typekind_utclong not in lower releases
    enum        type ty_kind value 'k'. " cl_abap_typedescr=>typekind_enum not in lower releases

  constants:
    begin of numeric,
      int1       type ty_kind value cl_abap_typedescr=>typekind_int1,
      int2       type ty_kind value cl_abap_typedescr=>typekind_int2,
      int4       type ty_kind value cl_abap_typedescr=>typekind_int,
      int8       type ty_kind value '8', " cl_abap_typedescr=>typekind_int8 not in lower releases
      float      type ty_kind value cl_abap_typedescr=>typekind_float,
      packed     type ty_kind value cl_abap_typedescr=>typekind_packed,
      decfloat16 type ty_kind value cl_abap_typedescr=>typekind_decfloat16,
      decfloat34 type ty_kind value cl_abap_typedescr=>typekind_decfloat34,
    end of numeric.

  constants:
    begin of texts,
      char   type ty_kind value cl_abap_typedescr=>typekind_char,
      numc   type ty_kind value cl_abap_typedescr=>typekind_num,
      string type ty_kind value cl_abap_typedescr=>typekind_string,
    end of texts.

  constants:
    begin of binary,
      hex     type ty_kind value cl_abap_typedescr=>typekind_hex,
      xstring type ty_kind value cl_abap_typedescr=>typekind_xstring,
    end of binary.

  constants:
    begin of deep_targets,
      table       type ty_kind value cl_abap_typedescr=>typekind_table,
      struct_flat type ty_kind value cl_abap_typedescr=>typekind_struct1,
      struct_deep type ty_kind value cl_abap_typedescr=>typekind_struct2,
      data_ref    type ty_kind value cl_abap_typedescr=>typekind_dref,
      object_ref  type ty_kind value cl_abap_typedescr=>typekind_oref,
    end of deep_targets.

endinterface.

class lcl_utils definition final.
  public section.

    class-methods normalize_path
      importing
        iv_path type string
      returning
        value(rv_path) type string.
    class-methods split_path
      importing
        iv_path type string
      returning
        value(rv_path_name) type zif_ajson_types=>ty_path_name.
    class-methods validate_array_index
      importing
        iv_path type string
        iv_index type string
      returning
        value(rv_index) type i
      raising
        zcx_ajson_error.
    class-methods string_to_xstring_utf8
      importing
        iv_str type string
      returning
        value(rv_xstr) type xstring.
    class-methods xstring_to_string_utf8
      importing
        iv_xstr type xstring
      returning
        value(rv_str) type string.
    class-methods any_to_xstring
      importing
        iv_data type any
      returning
        value(rv_xstr) type xstring
      raising
        zcx_ajson_error.
    class-methods any_to_string
      importing
        iv_data type any
      returning
        value(rv_str) type string
      raising
        zcx_ajson_error.
    class-methods sanity_check
      importing
        iv_data type csequence
      raising
        zcx_ajson_error.

endclass.

class lcl_utils implementation.

  method string_to_xstring_utf8.

    data lo_conv type ref to object.
    data lv_out_ce type string.

    lv_out_ce = 'CL_ABAP_CONV_OUT_CE'.

    try.
      call method ('CL_ABAP_CONV_CODEPAGE')=>create_out
        receiving
          instance = lo_conv.
      call method lo_conv->('IF_ABAP_CONV_OUT~CONVERT')
        exporting
          source = iv_str
        receiving
          result = rv_xstr.
    catch cx_sy_dyn_call_illegal_class.
      call method (lv_out_ce)=>create
        exporting
          encoding = 'UTF-8'
        receiving
          conv = lo_conv.
      call method lo_conv->('CONVERT')
        exporting
          data = iv_str
        importing
          buffer = rv_xstr.
    endtry.

  endmethod.

  method xstring_to_string_utf8.

    data lo_conv type ref to object.
    data lv_in_ce type string.

    lv_in_ce = 'CL_ABAP_CONV_IN_CE'.

    try.
      call method ('CL_ABAP_CONV_CODEPAGE')=>create_in
        receiving
          instance = lo_conv.
      call method lo_conv->('IF_ABAP_CONV_IN~CONVERT')
        exporting
          source = iv_xstr
        receiving
          result = rv_str.
    catch cx_sy_dyn_call_illegal_class.
      call method (lv_in_ce)=>create
        exporting
          encoding = 'UTF-8'
        receiving
          conv = lo_conv.
      call method lo_conv->('CONVERT')
        exporting
          input = iv_xstr
        importing
          data = rv_str.
    endtry.

  endmethod.

  method validate_array_index.

    if not iv_index co '0123456789'.
      zcx_ajson_error=>raise( |Cannot add non-numeric key [{ iv_index }] to array [{ iv_path }]| ).
    endif.
    rv_index = iv_index.
    if rv_index = 0.
      zcx_ajson_error=>raise( |Cannot add zero key to array [{ iv_path }]| ).
    endif.

  endmethod.

  method normalize_path.

    rv_path = iv_path.
    if strlen( rv_path ) = 0.
      rv_path = '/'.
    endif.
    if rv_path+0(1) <> '/'.
      rv_path = '/' && rv_path.
    endif.
    if substring( val = rv_path off = strlen( rv_path ) - 1 ) <> '/'.
      rv_path = rv_path && '/'.
    endif.

  endmethod.

  method split_path.

    data lv_offs type i.
    data lv_len type i.
    data lv_trim_slash type i.

    lv_len = strlen( iv_path ).
    if lv_len = 0 or iv_path = '/'.
      return. " empty path is the alias for root item = '' + ''
    endif.

    if substring( val = iv_path off = lv_len - 1 ) = '/'.
      lv_trim_slash = 1. " ignore last '/'
    endif.

    lv_offs = find( val = reverse( iv_path ) sub = '/' off = lv_trim_slash ).
    if lv_offs = -1.
      lv_offs  = lv_len. " treat whole string as the 'name' part
    endif.
    lv_offs = lv_len - lv_offs.

    rv_path_name-path = normalize_path( substring( val = iv_path len = lv_offs ) ).
    rv_path_name-name = substring( val = iv_path off = lv_offs len = lv_len - lv_offs - lv_trim_slash ).
    " Replace tabs with slash to get original value
    rv_path_name-name = replace(
      val  = rv_path_name-name
      sub  = cl_abap_char_utilities=>horizontal_tab
      with = '/'
      occ  = 0 ).

  endmethod.

  method any_to_xstring.
    " supports xstring, char, string, or string_table as input

    data lo_type type ref to cl_abap_typedescr.
    data lo_table_type type ref to cl_abap_tabledescr.
    data lv_str type string.

    field-symbols: <data> type standard table.

    lo_type = cl_abap_typedescr=>describe_by_data( iv_data ).

    case lo_type->type_kind.
      when lif_kind=>binary-xstring.
        " in case of binary data, skip the sanity check to have best performance
        rv_xstr = iv_data.
      when lif_kind=>texts-string or lif_kind=>texts-char.
        sanity_check( iv_data ).
        rv_xstr = string_to_xstring_utf8( iv_data ).
      when lif_kind=>table.
        lo_table_type ?= lo_type.
        if lo_table_type->table_kind <> cl_abap_tabledescr=>tablekind_std.
          zcx_ajson_error=>raise( 'Unsupported type of input table (must be standard table)' ).
        endif.
        try.
          assign iv_data to <data>.
          lv_str = concat_lines_of( table = <data> sep = cl_abap_char_utilities=>newline ).
          sanity_check( lv_str ).
          rv_xstr = string_to_xstring_utf8( lv_str ).
        catch cx_root.
          zcx_ajson_error=>raise( 'Error converting input table (should be string_table)' ).
        endtry.
      when others.
        zcx_ajson_error=>raise( 'Unsupported type of input (must be char, string, string_table, or xstring)' ).
    endcase.

  endmethod.

  method any_to_string.
    " supports xstring, char, string, or string_table as input

    data lo_type type ref to cl_abap_typedescr.
    data lo_table_type type ref to cl_abap_tabledescr.

    field-symbols: <data> type standard table.

    lo_type = cl_abap_typedescr=>describe_by_data( iv_data ).

    case lo_type->type_kind.
      when lif_kind=>binary-xstring.
        rv_str = xstring_to_string_utf8( iv_data ).
      when lif_kind=>texts-string or lif_kind=>texts-char.
        rv_str = iv_data.
      when lif_kind=>table.
        lo_table_type ?= lo_type.
        if lo_table_type->table_kind <> cl_abap_tabledescr=>tablekind_std.
          zcx_ajson_error=>raise( 'Unsupported type of input table (must be standard table)' ).
        endif.
        try.
          assign iv_data to <data>.
          rv_str = concat_lines_of( table = <data> sep = cl_abap_char_utilities=>newline ).
        catch cx_root.
          zcx_ajson_error=>raise( 'Error converting input table (should be string_table)' ).
        endtry.
      when others.
        zcx_ajson_error=>raise( 'Unsupported type of input (must be char, string, string_table, or xstring)' ).
    endcase.

  endmethod.

  method sanity_check.

    " A lightweight check covering the top-level JSON value would look like this
    " ^\s*(\{.*\}|\[.*\]|"(?:\\.|[^"\\])*"|true|false|null|-?\d+(?:\.\d+)?(?:[eE][+-]?\d+)?)\s*$
    " Unfortunately, this is quite slow so we use a trivial check of the beginning of the JSON data
    find regex '^\s*(true|false|null|-?\d|"|\{|\[)' in iv_data ##REGEX_POSIX.
    if sy-subrc <> 0.
      zcx_ajson_error=>raise(
        iv_msg      = |Json parsing error: Not JSON|
        iv_location = 'Line 1, Offset 1' ).
    endif.

  endmethod.

endclass.


**********************************************************************
* PARSER
**********************************************************************

class lcl_json_parser definition final.
  public section.

    methods parse
      importing
        iv_json type any
        iv_keep_item_order type abap_bool default abap_false
      returning
        value(rt_json_tree) type zif_ajson_types=>ty_nodes_tt
      raising
        zcx_ajson_error.

  private section.

    types:
      ty_stack_tt type standard table of ref to zif_ajson_types=>ty_node.

    data mt_stack type ty_stack_tt.
    data mv_stack_path type string.
    data mv_keep_item_order type abap_bool.

    methods raise
      importing
        iv_error type string
      raising
        zcx_ajson_error.

    methods _parse
      importing
        iv_json type xstring
      returning
        value(rt_json_tree) type zif_ajson_types=>ty_nodes_tt
      raising
        zcx_ajson_error cx_dynamic_check. " cx_sxml_error is not released on Steampunk #153

    methods _get_location
      importing
        iv_json            type string
        iv_offset          type i
      returning
        value(rv_location) type string.

endclass.

class lcl_json_parser implementation.

  method parse.
    data lx_sxml_parse type ref to cx_sxml_parse_error.
    data lx_sxml type ref to cx_dynamic_check.
    data lv_location type string.
    data lv_json type xstring.

    mv_keep_item_order = iv_keep_item_order.

    " Includes lightweight sanity check (unless input is binary)
    lv_json = lcl_utils=>any_to_xstring( iv_json ).

    try.
      rt_json_tree = _parse( lv_json ).
    catch cx_sxml_parse_error into lx_sxml_parse.
      lv_location = _get_location(
        iv_json   = lcl_utils=>any_to_string( iv_json )
        iv_offset = lx_sxml_parse->xml_offset ).
      zcx_ajson_error=>raise(
        iv_msg      = |Json parsing error (SXML): { lx_sxml_parse->get_text( ) }|
        iv_location = lv_location ).
    catch cx_dynamic_check into lx_sxml. " cx_sxml_error
      zcx_ajson_error=>raise(
        iv_msg      = |Json parsing error (SXML): { lx_sxml->get_text( ) }|
        iv_location = '@PARSER' ).
    endtry.

  endmethod.

  method _get_location.

    data lv_json type string.
    data lv_offset type i.
    data lt_text type table of string.
    data lv_text type string.
    data lv_line type i.
    data lv_pos type i.

    lv_offset = iv_offset.
    if lv_offset < 0.
      lv_offset = 0.
    endif.
    if lv_offset > strlen( iv_json ).
      lv_offset = strlen( iv_json ).
    endif.

    lv_json = iv_json(lv_offset).

    replace all occurrences of cl_abap_char_utilities=>cr_lf
      in lv_json with cl_abap_char_utilities=>newline.

    split lv_json at cl_abap_char_utilities=>newline into table lt_text.

    lv_line = lines( lt_text ).
    if lv_line = 0.
      lv_line = 1.
      lv_pos = 1.
    else.
      read table lt_text index lv_line into lv_text.
      lv_pos = strlen( lv_text ) + 1.
    endif.

    rv_location = |Line { lv_line }, Offset { lv_pos }|.

  endmethod.

  method _parse.

    data lo_reader type ref to if_sxml_reader.
    data lr_stack_top like line of mt_stack.
    data lo_node type ref to if_sxml_node.
    field-symbols <item> like line of rt_json_tree.

    clear mt_stack.
    clear mv_stack_path.
    if iv_json is initial.
      return.
    endif.
    lo_reader = cl_sxml_string_reader=>create( iv_json ).

    " TODO: self protection, check non-empty, check starting from object ...

    do.
      lo_node = lo_reader->read_next_node( ).
      if lo_node is not bound.
        exit.
      endif.


      case lo_node->type.
        when if_sxml_node=>co_nt_element_open.
          data lt_attributes type if_sxml_attribute=>attributes.
          data lo_attr like line of lt_attributes.
          data lo_open type ref to if_sxml_open_element.
          lo_open ?= lo_node.

          append initial line to rt_json_tree assigning <item>.

          <item>-type = lo_open->qname-name.

          read table mt_stack index 1 into lr_stack_top.
          if sy-subrc = 0.
            " Using string is faster than rebuilding path from stack
            <item>-path = mv_stack_path.
            lr_stack_top->children = lr_stack_top->children + 1.

            if lr_stack_top->type = `array`. " This is parser type not ajson type
              <item>-name = |{ lr_stack_top->children }|.
              <item>-index = lr_stack_top->children.
            else.
              lt_attributes = lo_open->get_attributes( ).
              " JSON nodes always have one "name" attribute
              read table lt_attributes into lo_attr index 1.
              assert sy-subrc = 0 and lo_attr->qname-name = 'name'.
              <item>-name = lo_attr->get_value( ).
              if mv_keep_item_order = abap_true.
                <item>-order = lr_stack_top->children.
              endif.
            endif.
            if <item>-name is initial.
              raise( 'Node without name (maybe not JSON)' ).
            endif.
          endif.

          get reference of <item> into lr_stack_top.
          insert lr_stack_top into mt_stack index 1.
          " add path component (avoid issues with names containing slashes)
          mv_stack_path = mv_stack_path && replace(
            val  = <item>-name
            sub  = '/'
            with = cl_abap_char_utilities=>horizontal_tab
            occ  = 0 )
            && '/'.

        when if_sxml_node=>co_nt_element_close.
          data lo_close type ref to if_sxml_close_element.
          lo_close ?= lo_node.

          read table mt_stack index 1 into lr_stack_top.
          delete mt_stack index 1.
          if lo_close->qname-name <> lr_stack_top->type.
            raise( 'Unexpected closing node type' ).
          endif.

          " remove last path component
          mv_stack_path = substring( val = mv_stack_path len = find( val = mv_stack_path sub = '/' occ = -2 ) + 1 ).
        when if_sxml_node=>co_nt_value.
          data lo_value type ref to if_sxml_value_node.
          lo_value ?= lo_node.

          <item>-value = lo_value->get_value( ).

        when others.
          raise( 'Unexpected node type' ).
      endcase.
    enddo.

    if lines( mt_stack ) > 0.
      raise( 'Unexpected end of data' ).
    endif.

  endmethod.

  method raise.

    zcx_ajson_error=>raise(
      iv_location = mv_stack_path
      iv_msg      = |JSON PARSER: { iv_error } @ { mv_stack_path }| ).

  endmethod.

endclass.

**********************************************************************
* SERIALIZER
**********************************************************************

class lcl_json_serializer definition final create private.
  public section.

    class-methods stringify
      importing
        it_json_tree type zif_ajson_types=>ty_nodes_ts
        iv_indent type i default 0
        iv_keep_item_order type abap_bool default abap_false
      returning
        value(rv_json_string) type string
      raising
        zcx_ajson_error.

    class-methods class_constructor.

  private section.

    types:
      begin of ty_control_char,
        char type string,
        escaped type string,
      end of ty_control_char.

    class-data gv_comma_with_lf type string.
    " U+0000 - U+001F other than LF: JSON allows them only escaped
    class-data gt_control_chars type standard table of ty_control_char with default key.
    class-data gv_control_chars type string.

    data mt_json_tree type zif_ajson_types=>ty_nodes_ts.
    data mv_keep_item_order type abap_bool.
    data mt_buffer type string_table.
    data mv_indent_step type i.
    data mv_level type i.

    class-methods escape_string
      importing
        iv_unescaped type string
      returning
        value(rv_escaped) type string.

    methods _stringify
      returning
        value(rv_json_string) type string
      raising
        zcx_ajson_error.

    methods stringify_node
      importing
        is_node type zif_ajson_types=>ty_node
      raising
        zcx_ajson_error.

    methods stringify_set
      importing
        iv_parent_path type string
        iv_array type abap_bool
      raising
        zcx_ajson_error.

endclass.

class lcl_json_serializer implementation.

  method class_constructor.

    data lv_code type x length 1.
    data lv_xstr type xstring.
    data ls_control_char like line of gt_control_chars.

    gv_comma_with_lf = ',' && cl_abap_char_utilities=>newline.

    do 32 times.
      lv_code = sy-index - 1.
      if lv_code = '0A'.
        continue. " \n is common, it is escaped on its own
      endif.
      lv_xstr = lv_code.
      ls_control_char-char = lcl_utils=>xstring_to_string_utf8( lv_xstr ).
      case lv_code.
        when '08'.
          ls_control_char-escaped = '\b'.
        when '09'.
          ls_control_char-escaped = '\t'.
        when '0C'.
          ls_control_char-escaped = '\f'.
        when '0D'.
          ls_control_char-escaped = '\r'.
        when others.
          ls_control_char-escaped = to_lower( |\\u00{ lv_code }| ).
      endcase.
      append ls_control_char to gt_control_chars.
      gv_control_chars = gv_control_chars && ls_control_char-char.
    enddo.

  endmethod.

  method stringify.

    data lo type ref to lcl_json_serializer.
    create object lo.
    lo->mt_json_tree = it_json_tree.
    lo->mv_indent_step = iv_indent.
    lo->mv_keep_item_order = iv_keep_item_order.
    rv_json_string = lo->_stringify( ).

  endmethod.

  method _stringify.

    field-symbols <n> like line of mt_json_tree.
    read table mt_json_tree assigning <n>
      with key
        path = ''
        name = ''. " Root
    if sy-subrc <> 0.
      return.
    endif.

    stringify_node( <n> ).

    rv_json_string = concat_lines_of( table = mt_buffer ).

  endmethod.

  method stringify_node.

    data lv_item type string.
    data lv_indent_prefix type string.

    if mv_indent_step > 0.
      lv_indent_prefix = repeat( val = ` ` occ = mv_indent_step * mv_level ).
      lv_item = lv_indent_prefix.
    endif.

    if is_node-name is not initial and is_node-index is initial. " Not root, not array item
      if mv_indent_step > 0.
        lv_item = lv_item && |"{ is_node-name }": |.
      else.
        lv_item = |"{ is_node-name }":|.
      endif.
    endif.

    case is_node-type.
      when zif_ajson_types=>node_type-array.
        lv_item = lv_item && '['.
      when zif_ajson_types=>node_type-object.
        lv_item = lv_item && '{'.
      when zif_ajson_types=>node_type-string.
        lv_item = lv_item && |"{ escape_string( is_node-value ) }"|.
      when zif_ajson_types=>node_type-boolean or zif_ajson_types=>node_type-number.
        lv_item = lv_item && is_node-value.
      when zif_ajson_types=>node_type-null.
        lv_item = lv_item && 'null'.
      when others.
        zcx_ajson_error=>raise(
          iv_msg = |Unexpected type [{ is_node-type }]|
          iv_location = is_node-path && is_node-name ).
    endcase.

    if mv_indent_step > 0
      and ( is_node-type = zif_ajson_types=>node_type-array or is_node-type = zif_ajson_types=>node_type-object )
      and is_node-children > 0.
      mv_level = mv_level + 1.
      lv_item = lv_item && cl_abap_char_utilities=>newline.
    endif.

    append lv_item to mt_buffer.

    " finish complex item

    if is_node-type = zif_ajson_types=>node_type-array or is_node-type = zif_ajson_types=>node_type-object.
      data lv_children_path type string.
      data lv_tail type string.

      lv_children_path = is_node-name.
      if lv_children_path cs '/'.
        lv_children_path = replace(
          val = lv_children_path sub = '/' with = cl_abap_char_utilities=>horizontal_tab occ = 0 ).
      endif.
      lv_children_path = is_node-path && lv_children_path && '/'. " root has empty path and name

      case is_node-type.
        when zif_ajson_types=>node_type-array.
          if is_node-children > 0.
            stringify_set(
              iv_parent_path = lv_children_path
              iv_array       = abap_true ).
          endif.
          lv_tail = ']'.
        when zif_ajson_types=>node_type-object.
          if is_node-children > 0.
            stringify_set(
              iv_parent_path = lv_children_path
              iv_array       = abap_false ).
          endif.
          lv_tail = '}'.
      endcase.

      if mv_indent_step > 0 and is_node-children > 0.
        lv_tail = lv_indent_prefix && lv_tail.
        mv_level = mv_level - 1.
      endif.
      append lv_tail to mt_buffer.
    endif.

  endmethod.

  method stringify_set.

    data lv_tab_key type string.
    data lv_first_done type abap_bool.
    field-symbols <n> like line of mt_json_tree.

    if iv_array = abap_true.
      lv_tab_key = 'array_index'. " path + index
    elseif mv_keep_item_order = abap_true.
      lv_tab_key = 'item_order'. " path + order
    else.
      lv_tab_key = 'primary_key'. " path + name
    endif.

    loop at mt_json_tree assigning <n> using key (lv_tab_key) where path = iv_parent_path.
      if lv_first_done = abap_false.
        lv_first_done = abap_true.
      elseif mv_indent_step > 0.
        append gv_comma_with_lf to mt_buffer.
      else.
        append ',' to mt_buffer.
      endif.
      stringify_node( <n> ).
    endloop.

    if mv_indent_step > 0 and lv_first_done = abap_true. " only of items were in the list
      append cl_abap_char_utilities=>newline to mt_buffer.
    endif.

  endmethod.

  method escape_string.

    data ls_control_char like line of gt_control_chars.

    " see also https://www.json.org/json-en.html
    rv_escaped = iv_unescaped.
    if rv_escaped ca |"\\\n|.
      rv_escaped = replace(
        val = rv_escaped
        sub = '\'
        with = '\\'
        occ = 0 ).
      rv_escaped = replace(
        val = rv_escaped
        sub = |\n|
        with = '\n'
        occ = 0 ).
      rv_escaped = replace(
        val = rv_escaped
        sub = '"'
        with = '\"'
        occ = 0 ).
    endif.

    " only after the backslash replace: these escapes bring their own backslash
    if rv_escaped ca gv_control_chars.
      loop at gt_control_chars into ls_control_char.
        rv_escaped = replace(
          val = rv_escaped
          sub = ls_control_char-char
          with = ls_control_char-escaped
          occ = 0 ).
      endloop.
    endif.

  endmethod.

endclass.


**********************************************************************
* JSON_TO_ABAP
**********************************************************************

class lcl_json_to_abap definition final.
  public section.

    methods constructor
      importing
        !iv_corresponding  type abap_bool default abap_false
        !ii_refs_initiator type ref to zif_ajson_ref_initializer optional.

    methods to_abap
      importing
        it_nodes    type zif_ajson_types=>ty_nodes_ts
      changing
        c_container type any
      raising
        zcx_ajson_error.

    methods to_timestamp
      importing
        iv_value         type zif_ajson_types=>ty_node-value
      returning
        value(rv_result) type timestamp
      raising
        zcx_ajson_error.

    methods to_timestampl
      importing
        iv_value         type zif_ajson_types=>ty_node-value
      returning
        value(rv_result) type timestampl
      raising
        zcx_ajson_error.

    methods to_date
      importing
        iv_value         type zif_ajson_types=>ty_node-value
      returning
        value(rv_result) type d
      raising
        zcx_ajson_error.

    methods to_time
      importing
        iv_value         type zif_ajson_types=>ty_node-value
      returning
        value(rv_result) type t
      raising
        zcx_ajson_error.

  private section.

    types:
      begin of ty_type_cache,
        type_path         type string,
        target_field_name type string,
        dd                type ref to cl_abap_datadescr,
        type_kind         like lif_kind=>any,
        tab_item_buf      type ref to data,
      end of ty_type_cache.
    data mt_node_type_cache type hashed table of ty_type_cache with unique key type_path.

    data mr_nodes type ref to zif_ajson_types=>ty_nodes_ts.
    data mi_refs_initiator type ref to zif_ajson_ref_initializer.
    data mv_corresponding type abap_bool.

    methods any_to_abap
      importing
        iv_path        type string
        is_parent_type type ty_type_cache optional
        i_container_ref type ref to data
      raising
        zcx_ajson_error.

    methods value_to_abap
      importing
        is_node      type zif_ajson_types=>ty_node
        is_node_type type ty_type_cache
        i_container_ref type ref to data
      raising
        zcx_ajson_error
        cx_sy_conversion_no_number.

    methods get_node_type
      importing
        is_node            type zif_ajson_types=>ty_node optional " Empty for root
        is_parent_type     type ty_type_cache optional
        i_container_ref    type ref to data optional
      returning
        value(rs_node_type) type ty_type_cache
      raising
        zcx_ajson_error.

    methods get_data_ref
      importing
        is_node       type zif_ajson_types=>ty_node
      returning
        value(ro_ref) type ref to data
      raising
        zcx_ajson_error.

endclass.

class lcl_json_to_abap implementation.

  method constructor.
    mi_refs_initiator = ii_refs_initiator.
    mv_corresponding  = iv_corresponding.
  endmethod.

  method to_abap.

    data lr_ref type ref to data.

    clear c_container.

    clear mt_node_type_cache.

    get reference of c_container into lr_ref.
    get reference of it_nodes into mr_nodes.

    get_node_type( i_container_ref = lr_ref ). " Pre-cache root node type

    any_to_abap(
      iv_path         = ''
      i_container_ref = lr_ref ).

  endmethod.

  method get_node_type.

    data lv_node_type_path type string.
    data lo_sdescr type ref to cl_abap_structdescr.
    data lo_tdescr type ref to cl_abap_tabledescr.
    data lo_ddescr type ref to cl_abap_datadescr.

    " Calculate type path
    if is_parent_type-type_kind = lif_kind=>table.
      lv_node_type_path = is_parent_type-type_path && '/-'. " table item type
    elseif is_parent_type-type_kind = lif_kind=>data_ref.
      lv_node_type_path = is_parent_type-type_path && '/+'. " data reference
    elseif is_parent_type-type_kind is not initial.
      lv_node_type_path = is_parent_type-type_path && '/' && is_node-name.
    endif. " For root node lv_node_type_path remains ''

    " Get or create cached
    read table mt_node_type_cache into rs_node_type with key type_path = lv_node_type_path.
    if sy-subrc <> 0.

      rs_node_type-type_path         = lv_node_type_path.
      rs_node_type-target_field_name = to_upper( is_node-name ).

      case is_parent_type-type_kind.
        when lif_kind=>table.
          lo_tdescr ?= is_parent_type-dd.
          rs_node_type-dd = lo_tdescr->get_table_line_type( ).

        when lif_kind=>struct_flat or lif_kind=>struct_deep.
          lo_sdescr ?= is_parent_type-dd.
          lo_sdescr->get_component_type(
            exporting
              p_name      = rs_node_type-target_field_name
            receiving
              p_descr_ref = rs_node_type-dd
            exceptions
              component_not_found = 4 ).
          if sy-subrc <> 0.
            if mv_corresponding = abap_false.
              zcx_ajson_error=>raise( |Path not found| ).
            else.
              clear rs_node_type.
              return.
            endif.
          endif.

        when '' or lif_kind=>data_ref. " Root node or ref to data
          rs_node_type-dd ?= cl_abap_typedescr=>describe_by_data_ref( i_container_ref ).

        when others.
          zcx_ajson_error=>raise( |Unexpected parent type| ).
      endcase.

      rs_node_type-type_kind         = rs_node_type-dd->type_kind. " for caching and cleaner uninitialized access
      if rs_node_type-type_kind = lif_kind=>table.
        lo_tdescr ?= rs_node_type-dd.
        if lo_tdescr->table_kind <> cl_abap_tabledescr=>tablekind_std.
          lo_ddescr = lo_tdescr->get_table_line_type( ).
          create data rs_node_type-tab_item_buf type handle lo_ddescr.
        endif.
      endif.

      insert rs_node_type into table mt_node_type_cache.
    endif.

  endmethod.

  method get_data_ref.

    if mi_refs_initiator is initial.
      zcx_ajson_error=>raise( 'Missing ref initiator' ).
    endif.

    ro_ref = mi_refs_initiator->get_data_ref( is_node ).

    if ro_ref is initial.
      zcx_ajson_error=>raise( 'Cannot use initial data ref' ).
    endif.

  endmethod.

  method any_to_abap.

    data ls_node_type like line of mt_node_type_cache.
    data lx_ajson type ref to zcx_ajson_error.
    data lx_root type ref to cx_root.
    data lr_target_field type ref to data.

    field-symbols <n> type zif_ajson_types=>ty_node.
    field-symbols <parent_stdtab> type standard table.
    field-symbols <parent_anytab> type any table.
    field-symbols <parent_struc> type any.
    field-symbols <tab_item> type any.
    field-symbols <field> type any.

    " Assign container
    case is_parent_type-type_kind.
      when lif_kind=>table.
        if is_parent_type-tab_item_buf is bound. " Indirect hint that table was sorted/hashed, see get_node_type.
          assign i_container_ref->* to <parent_anytab>.
          assert sy-subrc = 0.

          lr_target_field = is_parent_type-tab_item_buf. " For hashed/sorted table - same buffer for all children
          assign is_parent_type-tab_item_buf->* to <tab_item>.
          assert sy-subrc = 0.

        else.
          assign i_container_ref->* to <parent_stdtab>.
          assert sy-subrc = 0.
        endif.

      when lif_kind=>struct_flat or lif_kind=>struct_deep.
        assign i_container_ref->* to <parent_struc>.
        assert sy-subrc = 0.
    endcase.

    try.

      " array_index because stringified index goes in wrong order [1, 10, 2 ...]
      loop at mr_nodes->* assigning <n> using key array_index where path = iv_path.

        " Get or create type cache record
        if is_parent_type-type_kind <> lif_kind=>table or ls_node_type-type_kind is initial.
          " table records are the same, no need to refetch twice

          ls_node_type = get_node_type(
            is_node        = <n>
            is_parent_type = is_parent_type ).

          if mv_corresponding = abap_true and ls_node_type is initial.
            continue.
          endif.

        endif.

        " Validate node type
        if ls_node_type-type_kind = lif_kind=>object_ref.
          " TODO maybe in future
          zcx_ajson_error=>raise( 'Cannot assign to ref' ).
        endif.

        " Find target field reference
        case is_parent_type-type_kind.
          when lif_kind=>table.
            if not ls_node_type-target_field_name co '0123456789'.
              " Does not affect anything actually but for integrity
              zcx_ajson_error=>raise( 'Need index to access tables' ).
            endif.

            if is_parent_type-tab_item_buf is not bound. " Indirect hint that table was srt/hsh, see get_node_type
              append initial line to <parent_stdtab> reference into lr_target_field.
              assert sy-subrc = 0.
            else.
              clear <tab_item>.
            endif.

          when lif_kind=>struct_flat or lif_kind=>struct_deep.
            assign component ls_node_type-target_field_name of structure <parent_struc> to <field>.
            assert sy-subrc = 0.
            get reference of <field> into lr_target_field.

          when ''. " Root node
            lr_target_field = i_container_ref.

          when others.
            zcx_ajson_error=>raise( 'Unexpected parent type' ).
        endcase.

        " For data refs, get the type it is pointing to
        if ls_node_type-type_kind = lif_kind=>data_ref.
          lr_target_field = get_data_ref( <n> ).

          ls_node_type = get_node_type(
            i_container_ref = lr_target_field
            is_node         = <n>
            is_parent_type  = ls_node_type ).
        endif.

        " Process value assignment
        case <n>-type.
          when zif_ajson_types=>node_type-object.
            if ls_node_type-type_kind <> lif_kind=>struct_flat and
               ls_node_type-type_kind <> lif_kind=>struct_deep.
              zcx_ajson_error=>raise( 'Expected structure' ).
            endif.
            any_to_abap(
              iv_path         = <n>-path && <n>-name && '/'
              is_parent_type  = ls_node_type
              i_container_ref = lr_target_field ).

          when zif_ajson_types=>node_type-array.
            if not ls_node_type-type_kind = lif_kind=>table.
              zcx_ajson_error=>raise( 'Expected table' ).
            endif.
            any_to_abap(
              iv_path         = <n>-path && <n>-name && '/'
              is_parent_type  = ls_node_type
              i_container_ref = lr_target_field ).

          when others.
            value_to_abap(
              is_node         = <n>
              is_node_type    = ls_node_type
              i_container_ref = lr_target_field ).
        endcase.

        if is_parent_type-tab_item_buf is bound. " Indirect hint that table was sorted/hashed, see get_node_type.
          try.
            insert <tab_item> into table <parent_anytab>.
            if sy-subrc <> 0.
              zcx_ajson_error=>raise( 'Duplicate insertion' ).
            endif.
          catch cx_sy_itab_duplicate_key.
            zcx_ajson_error=>raise( 'Duplicate insertion' ).
          endtry.
        endif.

      endloop.

    catch zcx_ajson_error into lx_ajson.
      if lx_ajson->location is initial.
        lx_ajson->set_location( <n>-path && <n>-name ).
      endif.
      raise exception lx_ajson.
    catch cx_sy_conversion_no_number.
      zcx_ajson_error=>raise(
        iv_msg = 'Source is not a number'
        iv_location = <n>-path && <n>-name ).
    catch cx_root into lx_root.
      zcx_ajson_error=>raise(
        iv_msg = lx_root->get_text( )
        iv_location = <n>-path && <n>-name ).
    endtry.

  endmethod.

  method value_to_abap.

    field-symbols <container> type any.

    if is_node_type-type_kind ca lif_kind=>deep_targets.
      zcx_ajson_error=>raise( |Unsupported target for value [{ is_node_type-type_kind }]| ).
    endif.

    assign i_container_ref->* to <container>.
    assert sy-subrc = 0.

    case is_node-type.
      when zif_ajson_types=>node_type-null.
        " Do nothing
      when zif_ajson_types=>node_type-boolean.
        " TODO: check type ?
        <container> = boolc( is_node-value = 'true' ).
      when zif_ajson_types=>node_type-number.
        " TODO: check type ?
        <container> = is_node-value.

      when zif_ajson_types=>node_type-string.
        " TODO: check type ?
        if is_node-value is not initial.
          if is_node_type-type_kind = lif_kind=>date.
            <container> = to_date( is_node-value ).
          elseif is_node_type-type_kind = lif_kind=>time.
            <container> = to_time( is_node-value ).
          elseif is_node_type-dd->absolute_name = '\TYPE=TIMESTAMP'.
            <container> = to_timestamp( is_node-value ).
          elseif is_node_type-dd->absolute_name = '\TYPE=TIMESTAMPL'.
            <container> = to_timestampl( is_node-value ).
          elseif is_node_type-type_kind = lif_kind=>packed. " Number as a string, but not a timestamp
            <container> = is_node-value.
          else.
            <container> = is_node-value.
          endif.
        else.
          <container> = is_node-value.
        endif.
      when others.
        zcx_ajson_error=>raise( |Unexpected JSON type [{ is_node-type }]| ).
    endcase.

  endmethod.

  method to_date.

    data lv_y type c length 4.
    data lv_m type c length 2.
    data lv_d type c length 2.

    find first occurrence of regex '^(\d{4})-(\d{2})-(\d{2})(T|$)' "#EC NOTEXT
      in iv_value
      submatches lv_y lv_m lv_d ##REGEX_POSIX.
    if sy-subrc <> 0.
      zcx_ajson_error=>raise( 'Unexpected date format' ).
    endif.
    concatenate lv_y lv_m lv_d into rv_result.

  endmethod.

  method to_timestamp.

    data lv_timestampl type timestampl.
    data lv_int_part type string.
    data lv_frac_part type string.

    lv_timestampl = to_timestampl( iv_value ).
    split |{ lv_timestampl }| at '.' into lv_int_part lv_frac_part.

    " short timestamp must not have any fraction (.000 is acceptable)
    if lv_frac_part ca '123456789'.
      zcx_ajson_error=>raise( 'Unexpected timestamp format' ).
    endif.

    rv_result = lv_int_part.

  endmethod.

  method to_timestampl.

    constants lc_utc type c length 6 value 'UTC'.
    constants lc_regex_ts_with_hour type string
      value `^(\d{4})-(\d{2})-(\d{2})(T)(\d{2}):(\d{2}):(\d{2})(\+)(\d{2}):(\d{2})`. "#EC NOTEXT
    constants lc_regex_ts_utc type string
      value `^(\d{4})-(\d{2})-(\d{2})(T)(\d{2}):(\d{2}):(\d{2})(\.\d+)?(Z|$)`. "#EC NOTEXT

    data:
      begin of ls_timestamp,
        year         type c length 4,
        month        type c length 2,
        day          type c length 2,
        t            type c length 1,
        hour         type c length 2,
        minute       type c length 2,
        second       type c length 2,
        frac         type c length 8,
        local_sign   type c length 1,
        local_hour   type c length 2,
        local_minute type c length 2,
      end of ls_timestamp.

    data lv_date type d.
    data lv_time type t.
    data lv_seconds_conv type i.
    data lv_timestamp type timestampl.

    find first occurrence of regex lc_regex_ts_with_hour
      in iv_value submatches
        ls_timestamp-year ls_timestamp-month ls_timestamp-day ls_timestamp-t
        ls_timestamp-hour ls_timestamp-minute ls_timestamp-second
        ls_timestamp-local_sign ls_timestamp-local_hour ls_timestamp-local_minute ##REGEX_POSIX.

    if sy-subrc = 0.

      lv_seconds_conv = ( ls_timestamp-local_hour * 3600 ) + ( ls_timestamp-local_minute * 60 ).

    else.

      find first occurrence of regex lc_regex_ts_utc
        in iv_value submatches
          ls_timestamp-year ls_timestamp-month ls_timestamp-day ls_timestamp-t
          ls_timestamp-hour ls_timestamp-minute ls_timestamp-second ls_timestamp-frac ##REGEX_POSIX.

      if sy-subrc <> 0.
        zcx_ajson_error=>raise( 'Unexpected timestamp format' ).
      endif.

    endif.

    concatenate ls_timestamp-year ls_timestamp-month ls_timestamp-day into lv_date.
    concatenate ls_timestamp-hour ls_timestamp-minute ls_timestamp-second into lv_time.

    convert date lv_date time lv_time into time stamp lv_timestamp time zone lc_utc.

    " add fraction
    if ls_timestamp-frac is not initial.
      ls_timestamp-frac = '0' && ls_timestamp-frac.
      lv_timestamp = lv_timestamp + ls_timestamp-frac.
    endif.

    try.

      case ls_timestamp-local_sign.
        when '-'.
          lv_timestamp = cl_abap_tstmp=>add(
            tstmp = lv_timestamp
            secs  = lv_seconds_conv ).
        when '+'.
          lv_timestamp = cl_abap_tstmp=>subtractsecs(
            tstmp = lv_timestamp
            secs  = lv_seconds_conv ).
      endcase.

    catch cx_parameter_invalid_range cx_parameter_invalid_type.
      zcx_ajson_error=>raise( 'Unexpected error calculating timestamp' ).
    endtry.

    if lv_timestamp is not initial.
      cl_abap_tstmp=>move(
        exporting
          tstmp_src = lv_timestamp
        importing
          tstmp_tgt = rv_result ).
    endif.

  endmethod.

  method to_time.

    data lv_h type c length 2.
    data lv_m type c length 2.
    data lv_s type c length 2.

    find first occurrence of regex '^(\d{2}):(\d{2}):(\d{2})(T|$)' "#EC NOTEXT
      in iv_value
      submatches lv_h lv_m lv_s ##REGEX_POSIX.
    if sy-subrc <> 0.
      zcx_ajson_error=>raise( 'Unexpected time format' ).
    endif.
    concatenate lv_h lv_m lv_s into rv_result.

  endmethod.

endclass.

**********************************************************************
* ABAP_TO_JSON
**********************************************************************

class lcl_abap_to_json definition final.
  public section.

    class-methods convert
      importing
        iv_data            type any
        is_prefix          type zif_ajson_types=>ty_path_name optional
        iv_array_index     type i default 0
        is_opts            type zif_ajson=>ty_opts optional
        iv_item_order      type i default 0
      returning
        value(rt_nodes)   type zif_ajson_types=>ty_nodes_tt
      raising
        zcx_ajson_error.

    class-methods insert_with_type
      importing
        iv_data            type any
        iv_type            type zif_ajson_types=>ty_node_type
        is_prefix          type zif_ajson_types=>ty_path_name optional
        iv_array_index     type i default 0
        is_opts            type zif_ajson=>ty_opts optional
        iv_item_order      type i default 0
      returning
        value(rt_nodes)   type zif_ajson_types=>ty_nodes_tt
      raising
        zcx_ajson_error.

    class-methods format_date
      importing
        iv_date type d
      returning
        value(rv_str) type string.
    class-methods format_time
      importing
        iv_time type t
      returning
        value(rv_str) type string.
    class-methods format_timestamp
      importing
        iv_ts type timestamp
      returning
        value(rv_str) type string.
    class-methods format_timestampl
      importing
        iv_ts type timestampl
      returning
        value(rv_str) type string.

    class-methods class_constructor.

  private section.

    class-data gv_ajson_absolute_type_name type string.
    data mv_keep_item_order type abap_bool.
    data mv_format_datetime type abap_bool.

    methods convert_any
      importing
        iv_data type any
        io_type type ref to cl_abap_typedescr
        is_prefix type zif_ajson_types=>ty_path_name
        iv_index type i default 0
        iv_item_order type i default 0
      changing
        ct_nodes type zif_ajson_types=>ty_nodes_tt
      raising
        zcx_ajson_error.

    methods convert_ajson
      importing
        io_json type ref to zif_ajson
        is_prefix type zif_ajson_types=>ty_path_name
        iv_index type i default 0
        iv_item_order type i default 0
      changing
        ct_nodes type zif_ajson_types=>ty_nodes_tt
      raising
        zcx_ajson_error.

    methods convert_value
      importing
        iv_data type any
        io_type type ref to cl_abap_typedescr
        is_prefix type zif_ajson_types=>ty_path_name
        iv_index type i default 0
        iv_item_order type i default 0
      changing
        ct_nodes type zif_ajson_types=>ty_nodes_tt
      raising
        zcx_ajson_error.

    methods convert_ref
      importing
        iv_data type any
        is_prefix type zif_ajson_types=>ty_path_name
        iv_index type i default 0
        iv_item_order type i default 0
      changing
        ct_nodes type zif_ajson_types=>ty_nodes_tt
      raising
        zcx_ajson_error.

    methods convert_struc
      importing
        iv_data type any
        io_type type ref to cl_abap_typedescr
        is_prefix type zif_ajson_types=>ty_path_name
        iv_index type i default 0
        iv_item_order type i default 0
      changing
        ct_nodes type zif_ajson_types=>ty_nodes_tt
      raising
        zcx_ajson_error.

    methods convert_table
      importing
        iv_data type any
        io_type type ref to cl_abap_typedescr
        is_prefix type zif_ajson_types=>ty_path_name
        iv_index type i default 0
        iv_item_order type i default 0
      changing
        ct_nodes type zif_ajson_types=>ty_nodes_tt
      raising
        zcx_ajson_error.

    methods insert_value_with_type
      importing
        iv_data type any
        iv_type type zif_ajson_types=>ty_node_type
        io_type type ref to cl_abap_typedescr
        is_prefix type zif_ajson_types=>ty_path_name
        iv_index type i default 0
        iv_item_order type i default 0
      changing
        ct_nodes type zif_ajson_types=>ty_nodes_tt
      raising
        zcx_ajson_error.

endclass.

class lcl_abap_to_json implementation.

  method class_constructor.

    data lo_dummy type ref to zcl_ajson.
    data lo_type type ref to cl_abap_refdescr.
    lo_type ?= cl_abap_typedescr=>describe_by_data( lo_dummy ).
    gv_ajson_absolute_type_name = lo_type->get_referenced_type( )->absolute_name.

  endmethod.

  method convert.

    data lo_type type ref to cl_abap_typedescr.
    data lo_converter type ref to lcl_abap_to_json.

    lo_type = cl_abap_typedescr=>describe_by_data( iv_data ).

    create object lo_converter.
    lo_converter->mv_keep_item_order = is_opts-keep_item_order.
    lo_converter->mv_format_datetime = is_opts-format_datetime.

    lo_converter->convert_any(
      exporting
        iv_data       = iv_data
        io_type       = lo_type
        is_prefix     = is_prefix
        iv_index      = iv_array_index
        iv_item_order = iv_item_order
      changing
        ct_nodes = rt_nodes ).

  endmethod.

  method convert_any.

    case io_type->kind.
      when cl_abap_typedescr=>kind_elem.
        convert_value(
          exporting
            iv_data   = iv_data
            io_type   = io_type
            is_prefix = is_prefix
            iv_index  = iv_index
            iv_item_order = iv_item_order
          changing
            ct_nodes = ct_nodes ).

      when cl_abap_typedescr=>kind_struct.
        convert_struc(
          exporting
            iv_data   = iv_data
            io_type   = io_type
            is_prefix = is_prefix
            iv_index  = iv_index
            iv_item_order = iv_item_order
          changing
            ct_nodes = ct_nodes ).

      when cl_abap_typedescr=>kind_table.
        convert_table(
          exporting
            iv_data   = iv_data
            io_type   = io_type
            is_prefix = is_prefix
            iv_index  = iv_index
            iv_item_order = iv_item_order
          changing
            ct_nodes = ct_nodes ).

      when others.

        if io_type->type_kind = lif_kind=>data_ref or iv_data is initial.
          " Convert data references and initial references to other types (like ref to class or interface)
          " Initial references will result in "null"
          convert_ref(
            exporting
              iv_data   = iv_data
              is_prefix = is_prefix
              iv_index  = iv_index
              iv_item_order = iv_item_order
            changing
              ct_nodes = ct_nodes ).

        elseif io_type->type_kind = lif_kind=>object_ref
          and cl_abap_typedescr=>describe_by_object_ref( iv_data )->absolute_name = gv_ajson_absolute_type_name.
          convert_ajson(
            exporting
              io_json   = iv_data
              is_prefix = is_prefix
              iv_index  = iv_index
              iv_item_order = iv_item_order
            changing
              ct_nodes = ct_nodes ).
        else.
          zcx_ajson_error=>raise( |Unsupported type [{ io_type->type_kind
            }] @{ is_prefix-path && is_prefix-name }| ).
        endif.

    endcase.

  endmethod.

  method convert_ajson.

    data li_nodes type ref to zif_ajson_node_iterator.
    data ls_node type zif_ajson_types=>ty_node.
    field-symbols <dst> like line of ct_nodes.

    if io_json is not bound.
      return.
    endif.

    li_nodes = io_json->iterate_nodes( ).
    while li_nodes->has_next( ) = abap_true.
      ls_node = li_nodes->next( ).
      append ls_node to ct_nodes assigning <dst>.

      if <dst>-path is initial and <dst>-name is initial. " root node
        <dst>-path  = is_prefix-path.
        <dst>-name  = is_prefix-name.
        <dst>-index = iv_index.
        <dst>-order = iv_item_order.
      else.
        <dst>-path = is_prefix-path && is_prefix-name && <dst>-path.
      endif.
    endwhile.

  endmethod.

  method format_date.
    if iv_date is not initial.
      rv_str = iv_date+0(4) && '-' && iv_date+4(2) && '-' && iv_date+6(2).
    endif.
  endmethod.

  method format_time.
    if iv_time is not initial.
      rv_str = iv_time+0(2) && ':' && iv_time+2(2) && ':' && iv_time+4(2).
    endif.
  endmethod.

  method format_timestamp.

    constants lc_utc type c length 6 value 'UTC'.

    data lv_date type d.
    data lv_time type t.

    convert time stamp iv_ts time zone lc_utc
      into date lv_date time lv_time.

    rv_str =
      lv_date+0(4) && '-' && lv_date+4(2) && '-' && lv_date+6(2) &&
      'T' &&
      lv_time+0(2) && ':' && lv_time+2(2) && ':' && lv_time+4(2) &&
      'Z'.

  endmethod.

  method format_timestampl.

    constants lc_utc type c length 6 value 'UTC'.

    data lv_date type d.
    data lv_time type t.
    data lv_frac type string.
    data lv_int type string.

    convert time stamp iv_ts time zone lc_utc
      into date lv_date time lv_time.

    split |{ iv_ts }| at '.' into lv_int lv_frac.
    shift lv_frac right deleting trailing '0'.
    shift lv_frac left deleting leading space.
    if lv_frac is initial.
      lv_frac = '0'.
    endif.

    rv_str =
      lv_date+0(4) && '-' && lv_date+4(2) && '-' && lv_date+6(2) &&
      'T' &&
      lv_time+0(2) && ':' && lv_time+2(2) && ':' && lv_time+4(2) &&
      '.' && lv_frac &&
      'Z'.

  endmethod.

  method convert_value.

    data ls_node like line of ct_nodes.
    data lv_timestamp type string.

    ls_node-path  = is_prefix-path.
    ls_node-name  = is_prefix-name.
    ls_node-index = iv_index.
    ls_node-order = iv_item_order.

    if ls_node-name is initial.
      ls_node-name  = is_prefix-name.
    endif.

    if io_type->absolute_name = '\TYPE-POOL=ABAP\TYPE=ABAP_BOOL'
        or io_type->absolute_name = '\TYPE=ABAP_BOOLEAN'
        or io_type->absolute_name = '\TYPE=XSDBOOLEAN'
        or io_type->absolute_name = '\TYPE=FLAG'
        or io_type->absolute_name = '\TYPE=XFELD'.
      ls_node-type = zif_ajson_types=>node_type-boolean.
      if iv_data is not initial.
        ls_node-value = 'true'.
      else.
        ls_node-value = 'false'.
      endif.
    elseif io_type->absolute_name = '\TYPE=TIMESTAMP'.
      if mv_format_datetime = abap_true.
        ls_node-type  = zif_ajson_types=>node_type-string.
        ls_node-value = format_timestamp( iv_data ).
      else.
        ls_node-type  = zif_ajson_types=>node_type-number.
        ls_node-value = |{ iv_data }|.
      endif.
    elseif io_type->absolute_name = '\TYPE=TIMESTAMPL'.
      if mv_format_datetime = abap_true.
        ls_node-type  = zif_ajson_types=>node_type-string.
        ls_node-value = format_timestampl( iv_data ).
      else.
        ls_node-type  = zif_ajson_types=>node_type-number.
        ls_node-value = |{ iv_data }|.
      endif.
    elseif io_type->type_kind = lif_kind=>utclong.
      lv_timestamp  = replace(
        val  = iv_data
        sub  = ` `
        with = `T` ) && 'Z'.
      ls_node-type  = zif_ajson_types=>node_type-string.
      ls_node-value = lv_timestamp.
    elseif io_type->type_kind co lif_kind=>texts or
           io_type->type_kind co lif_kind=>binary or
           io_type->type_kind co lif_kind=>enum.
      ls_node-type = zif_ajson_types=>node_type-string.
      ls_node-value = |{ iv_data }|.
    elseif io_type->type_kind = lif_kind=>date.
      ls_node-type = zif_ajson_types=>node_type-string.
      if mv_format_datetime = abap_true.
        ls_node-value = format_date( iv_data ).
      else.
        ls_node-value = |{ iv_data }|.
      endif.
    elseif io_type->type_kind = lif_kind=>time.
      ls_node-type = zif_ajson_types=>node_type-string.
      if mv_format_datetime = abap_true.
        ls_node-value = format_time( iv_data ).
      else.
        ls_node-value = |{ iv_data }|.
      endif.
    elseif io_type->type_kind co lif_kind=>numeric.
      ls_node-type = zif_ajson_types=>node_type-number.
      ls_node-value = |{ iv_data }|.
    else.
      zcx_ajson_error=>raise( |Unexpected elementary type [{
        io_type->type_kind }] @{ is_prefix-path && is_prefix-name }| ).
    endif.

    append ls_node to ct_nodes.

  endmethod.

  method convert_ref.

    data ls_node like line of ct_nodes.
    data lo_type type ref to cl_abap_typedescr.

    field-symbols <data> type any.

    ls_node-path  = is_prefix-path.
    ls_node-name  = is_prefix-name.
    ls_node-index = iv_index.
    ls_node-order = iv_item_order.

    if ls_node-name is initial.
      ls_node-name  = is_prefix-name.
    endif.

    if iv_data is initial.
      ls_node-type  = zif_ajson_types=>node_type-null.
      ls_node-value = 'null'.
      append ls_node to ct_nodes.
    else.
      assign iv_data->* to <data>.
      lo_type = cl_abap_typedescr=>describe_by_data( <data> ).

      convert_any(
        exporting
          iv_data       = <data>
          io_type       = lo_type
          is_prefix     = is_prefix
          iv_index      = iv_index
          iv_item_order = iv_item_order
        changing
          ct_nodes      = ct_nodes ).
    endif.

  endmethod.

  method convert_struc.

    data lo_struc type ref to cl_abap_structdescr.
    data lt_comps type cl_abap_structdescr=>included_view.
    data ls_next_prefix like is_prefix.
    data lv_item_order type i.
    data ls_root like line of ct_nodes.

    field-symbols <root> like ls_root.
    field-symbols <c> like line of lt_comps.
    field-symbols <val> type any.

    " Object root

    ls_root-path  = is_prefix-path.
    ls_root-name  = is_prefix-name.
    ls_root-type  = zif_ajson_types=>node_type-object.
    ls_root-index = iv_index.

    if ls_root-name is initial.
      ls_root-name  = is_prefix-name.
    endif.

    ls_root-order = iv_item_order.

    append ls_root to ct_nodes assigning <root>.

    " Object attributes

    lo_struc ?= io_type.
    lt_comps = lo_struc->get_included_view( ).
    " replaced call to get_components() with get_included_view() to avoid problems with suffixes in includes.
    " get_components is potentially much slower than lo_struc->components
    " but ! we still need it to identify booleans
    " and rtti seems to cache type descriptions really well (https://github.com/sbcgua/benchmarks.git)
    " the structures will be repeated in real life

    ls_next_prefix-path = is_prefix-path && <root>-name && '/'.

    loop at lt_comps assigning <c>.

      <root>-children = <root>-children + 1.
      ls_next_prefix-name = to_lower( <c>-name ).
      assign component <c>-name of structure iv_data to <val>.
      assert sy-subrc = 0.

      if mv_keep_item_order = abap_true.
        lv_item_order = <root>-children.
      endif.

      convert_any(
        exporting
          iv_data   = <val>
          io_type   = <c>-type
          is_prefix = ls_next_prefix
          iv_item_order = lv_item_order
        changing
          ct_nodes = ct_nodes ).

    endloop.

  endmethod.

  method convert_table.

    data lo_table type ref to cl_abap_tabledescr.
    data lo_ltype type ref to cl_abap_typedescr.
    data ls_next_prefix like is_prefix.
    data lv_tabix type sy-tabix.
    data ls_root like line of ct_nodes.

    field-symbols <root> like ls_root.
    field-symbols <tab> type any table.
    field-symbols <val> type any.

    " Array root

    ls_root-path  = is_prefix-path.
    ls_root-name  = is_prefix-name.
    ls_root-type  = zif_ajson_types=>node_type-array.
    ls_root-index = iv_index.
    ls_root-order = iv_item_order.

    if ls_root-name is initial.
      ls_root-name  = is_prefix-name.
    endif.

    append ls_root to ct_nodes assigning <root>.

    " Array items

    lo_table ?= io_type.
    lo_ltype  = lo_table->get_table_line_type( ).

    ls_next_prefix-path = is_prefix-path && <root>-name && '/'.
    assign iv_data to <tab>.

    lv_tabix = 1.
    loop at <tab> assigning <val>.
      ls_next_prefix-name = to_lower( |{ lv_tabix }| ).

      convert_any(
        exporting
          iv_data   = <val>
          io_type   = lo_ltype
          is_prefix = ls_next_prefix
          iv_index  = <root>-children + 1
        changing
          ct_nodes = ct_nodes ).

      <root>-children = <root>-children + 1.
      lv_tabix = lv_tabix + 1.
    endloop.

  endmethod.

  method insert_with_type.

    data lo_type type ref to cl_abap_typedescr.
    data lo_converter type ref to lcl_abap_to_json.

    lo_type = cl_abap_typedescr=>describe_by_data( iv_data ).

    create object lo_converter.
    lo_converter->mv_keep_item_order = is_opts-keep_item_order.
    lo_converter->mv_format_datetime = is_opts-format_datetime.

    lo_converter->insert_value_with_type(
      exporting
        iv_data       = iv_data
        iv_type       = iv_type
        io_type       = lo_type
        is_prefix     = is_prefix
        iv_index      = iv_array_index
        iv_item_order = iv_item_order
      changing
        ct_nodes = rt_nodes ).

  endmethod.

  method insert_value_with_type.

    data lv_prefix type string.
    data ls_node like line of ct_nodes.

    lv_prefix = is_prefix-path && is_prefix-name.
    if io_type->type_kind co lif_kind=>texts or
       io_type->type_kind co lif_kind=>date or
       io_type->type_kind co lif_kind=>time.
      if iv_type = zif_ajson_types=>node_type-boolean and iv_data <> 'true' and iv_data <> 'false'.
        zcx_ajson_error=>raise( |Unexpected boolean value [{ iv_data }] @{ lv_prefix }| ).
      elseif iv_type = zif_ajson_types=>node_type-null and iv_data is not initial.
        zcx_ajson_error=>raise( |Unexpected null value [{ iv_data }] @{ lv_prefix }| ).
      elseif iv_type = zif_ajson_types=>node_type-number and iv_data cn '0123456789. E+-'.
        zcx_ajson_error=>raise( |Unexpected numeric value [{ iv_data }] @{ lv_prefix }| ).
      elseif iv_type <> zif_ajson_types=>node_type-string and iv_type <> zif_ajson_types=>node_type-boolean
        and iv_type <> zif_ajson_types=>node_type-null and iv_type <> zif_ajson_types=>node_type-number.
        zcx_ajson_error=>raise( |Unexpected type for value [{ iv_type },{ iv_data }] @{ lv_prefix }| ).
      endif.
    elseif io_type->type_kind co lif_kind=>numeric.
      if iv_type <> zif_ajson_types=>node_type-number.
        zcx_ajson_error=>raise( |Unexpected value for numeric [{ iv_data }] @{ lv_prefix }| ).
      endif.
    else.
      zcx_ajson_error=>raise( |Unexpected type [{ io_type->type_kind }] @{ lv_prefix }| ).
    endif.

    ls_node-path  = is_prefix-path.
    ls_node-name  = is_prefix-name.
    ls_node-index = iv_index.
    ls_node-value = iv_data.
    ls_node-type  = iv_type.
    ls_node-order = iv_item_order.

    if ls_node-name is initial.
      ls_node-name  = is_prefix-name.
    endif.

    append ls_node to ct_nodes.

  endmethod.

endclass.

**********************************************************************
* MUTATOR INTERFACE
**********************************************************************

interface lif_mutator_runner.
  methods run
    importing
      it_source_tree type zif_ajson_types=>ty_nodes_ts
    exporting
      et_dest_tree type zif_ajson_types=>ty_nodes_ts
    raising
      zcx_ajson_error.
endinterface.

**********************************************************************
* FILTER RUNNER
**********************************************************************

class lcl_filter_runner definition final.
  public section.
    interfaces lif_mutator_runner.
    class-methods new
      importing
        ii_filter type ref to zif_ajson_filter
      returning
        value(ro_instance) type ref to lcl_filter_runner.
    methods constructor
      importing
        ii_filter type ref to zif_ajson_filter.

  private section.
    data mi_filter type ref to zif_ajson_filter.
    data mr_source_tree type ref to zif_ajson_types=>ty_nodes_ts.
    data mr_dest_tree type ref to zif_ajson_types=>ty_nodes_ts.

    methods walk
      importing
        iv_path type string
      changing
        cs_parent type zif_ajson_types=>ty_node optional
      raising
        zcx_ajson_error.

endclass.

class lcl_filter_runner implementation.

  method new.
    create object ro_instance exporting ii_filter = ii_filter.
  endmethod.

  method constructor.
    assert ii_filter is bound.
    mi_filter = ii_filter.
  endmethod.

  method lif_mutator_runner~run.

    clear et_dest_tree.
    get reference of it_source_tree into mr_source_tree.
    get reference of et_dest_tree into mr_dest_tree.

    walk( iv_path = '' ).

  endmethod.

  method walk.

    data ls_node type zif_ajson_types=>ty_node.
    data lv_tab_key type string.

    if cs_parent-type = zif_ajson_types=>node_type-array.
      lv_tab_key = 'array_index'. " path + index
    endif.

    loop at mr_source_tree->* into ls_node using key (lv_tab_key) where path = iv_path.
      case ls_node-type.
        when zif_ajson_types=>node_type-boolean or zif_ajson_types=>node_type-null
          or zif_ajson_types=>node_type-number or zif_ajson_types=>node_type-string.

          if mi_filter->keep_node( ls_node ) = abap_false.
            continue.
          endif.

        when zif_ajson_types=>node_type-array or zif_ajson_types=>node_type-object.

          if mi_filter->keep_node(
              is_node  = ls_node
              iv_visit = zif_ajson_filter=>visit_type-open ) = abap_false.
            continue.
          endif.

          " Intentionally clear AFTER "open"
          clear ls_node-children.

          walk(
            exporting
              iv_path = iv_path && ls_node-name && `/`
            changing
              cs_parent    = ls_node ).

          if mi_filter->keep_node(
              is_node  = ls_node
              iv_visit = zif_ajson_filter=>visit_type-close ) = abap_false.
            continue.
          endif.

        when others.
          zcx_ajson_error=>raise( |Unexpected node type { ls_node-type }| ).
      endcase.

      if cs_parent is supplied.
        cs_parent-children = cs_parent-children + 1.
        if cs_parent-type = zif_ajson_types=>node_type-array.
          ls_node-name  = |{ cs_parent-children }|.
          ls_node-index = cs_parent-children.
        endif.
      endif.
      insert ls_node into table mr_dest_tree->*.

    endloop.

  endmethod.

endclass.

**********************************************************************
* MAPPER RUNNER
**********************************************************************

class lcl_mapper_runner definition final.
  public section.
    interfaces lif_mutator_runner.
    class-methods new
      importing
        ii_mapper type ref to zif_ajson_mapper
      returning
        value(ro_instance) type ref to lcl_mapper_runner.
    methods constructor
      importing
        ii_mapper type ref to zif_ajson_mapper.

  private section.
    data mi_mapper type ref to zif_ajson_mapper.
    data mr_source_tree type ref to zif_ajson_types=>ty_nodes_ts.
    data mr_dest_tree type ref to zif_ajson_types=>ty_nodes_ts.

    methods process_deep_node
      importing
        iv_path         type string
        iv_renamed_path type string
        iv_node_type    type zif_ajson_types=>ty_node-type
      raising
        zcx_ajson_error.

endclass.

class lcl_mapper_runner implementation.

  method new.
    create object ro_instance exporting ii_mapper = ii_mapper.
  endmethod.

  method constructor.
    assert ii_mapper is bound.
    mi_mapper = ii_mapper.
  endmethod.

  method lif_mutator_runner~run.

    field-symbols <root> like line of it_source_tree.

    read table it_source_tree with key path = `` name = `` assigning <root>.
    if sy-subrc <> 0
      or not ( <root>-type = zif_ajson_types=>node_type-array or <root>-type = zif_ajson_types=>node_type-object ).
      " empty or one-value-only tree
      et_dest_tree = it_source_tree.
      return.
    endif.

    clear et_dest_tree.
    get reference of it_source_tree into mr_source_tree.
    get reference of et_dest_tree into mr_dest_tree.
    insert <root> into table et_dest_tree.

    process_deep_node(
      iv_path         = `/`
      iv_renamed_path = `/`
      iv_node_type    = <root>-type ).

  endmethod.

  method process_deep_node.


    field-symbols <item> like line of mr_source_tree->*.
    data ls_renamed_node like <item>.

    loop at mr_source_tree->* assigning <item> where path = iv_path.
      ls_renamed_node = <item>.
      if iv_node_type <> zif_ajson_types=>node_type-array.
        " don't rename array item names -> they are numeric index
        mi_mapper->rename_node(
          exporting
            is_node = <item>
          changing
            cv_name = ls_renamed_node-name ).
        if ls_renamed_node-name is initial.
          zcx_ajson_error=>raise(
            iv_msg  = 'Renamed node name cannot be empty'
            is_node = <item> ).
        endif.
      endif.
      ls_renamed_node-path = iv_renamed_path.

      insert ls_renamed_node into table mr_dest_tree->*.
      if sy-subrc <> 0. " = 4 ?
        zcx_ajson_error=>raise(
          iv_msg  = 'Renamed node has a duplicate'
          is_node = ls_renamed_node ).
      endif.

      " maybe also catch CX_SY_ITAB_DUPLICATE_KEY but secondary keys are not changed here, so not for now

      if <item>-type = zif_ajson_types=>node_type-array or <item>-type = zif_ajson_types=>node_type-object.
        process_deep_node(
          iv_path         = iv_path && <item>-name && `/`
          iv_renamed_path = iv_renamed_path && ls_renamed_node-name && `/`
          iv_node_type    = <item>-type ).
      endif.

    endloop.

  endmethod.

endclass.

**********************************************************************
* MUTATOR QUEUE
**********************************************************************

class lcl_mutator_queue definition final.
  public section.
    interfaces lif_mutator_runner.
    class-methods new
      returning
        value(ro_instance) type ref to lcl_mutator_queue.
    methods add
      importing
        ii_mutator type ref to lif_mutator_runner
      returning
        value(ro_self) type ref to lcl_mutator_queue.

  private section.
    data mt_queue type standard table of ref to lif_mutator_runner.

endclass.

class lcl_mutator_queue implementation.

  method add.
    if ii_mutator is bound.
      append ii_mutator to mt_queue.
    endif.
    ro_self = me.
  endmethod.

  method new.
    create object ro_instance.
  endmethod.

  method lif_mutator_runner~run.

    data li_mutator type ref to lif_mutator_runner.
    data lv_qsize type i.
    field-symbols <from> like it_source_tree.
    field-symbols <to> like it_source_tree.
    data lr_buf type ref to zif_ajson_types=>ty_nodes_ts.

    lv_qsize = lines( mt_queue ).

    if lv_qsize = 0.
      et_dest_tree = it_source_tree.
      return.
    endif.

    loop at mt_queue into li_mutator.
      if sy-tabix = 1.
        assign it_source_tree to <from>.
      else.
        assign lr_buf->* to <from>.
      endif.

      if sy-tabix = lv_qsize.
        assign et_dest_tree to <to>.
      else.
        create data lr_buf.
        assign lr_buf->* to <to>.
      endif.

      li_mutator->run(
        exporting
          it_source_tree = <from>
        importing
          et_dest_tree = <to> ).
    endloop.

  endmethod.

endclass.

**********************************************************************
* NODE ITERATOR
**********************************************************************

class lcl_tree_iterator definition final.
  public section.
    interfaces zif_ajson_node_iterator.
    methods constructor
      importing
        ir_tree type ref to zif_ajson_types=>ty_nodes_ts
        ir_revision type ref to i
        iv_base_path type string
        iv_path type string
        iv_children_only type abap_bool.
  private section.
    data mr_tree type ref to zif_ajson_types=>ty_nodes_ts.
    data mr_revision type ref to i.
    data mv_revision type i.
    data mv_scope_path type string.
    data mv_base_path type string.
    data ms_base_root type zif_ajson_types=>ty_path_name.
    data ms_next type zif_ajson_types=>ty_node.
    data mv_index type i.
    data mv_has_next type abap_bool.
    data mv_children_only type abap_bool.
    data mv_array type abap_bool.
    data mv_root_pending type abap_bool.
    methods find_children.
    methods advance.
endclass.

class lcl_tree_iterator implementation.
  method constructor.
    data ls_root type zif_ajson_types=>ty_path_name.

    mr_tree = ir_tree.
    mr_revision = ir_revision.
    mv_revision = mr_revision->*.
    mv_base_path = zcl_ajson=>normalize_path( iv_base_path ).
    mv_scope_path = zcl_ajson=>normalize_path( iv_path ).
    mv_children_only = iv_children_only.
    ms_base_root = lcl_utils=>split_path( mv_base_path ).
    ls_root = lcl_utils=>split_path( iv_path ).
    read table mr_tree->* into ms_next
      with table key path = ls_root-path name = ls_root-name.
    if sy-subrc <> 0.
      return.
    endif.
    mv_array = boolc( ms_next-type = zif_ajson_types=>node_type-array ).
    if mv_children_only = abap_true.
      find_children( ).
    else.
      mv_root_pending = abap_true.
      mv_has_next = abap_true.
    endif.
  endmethod.

  method find_children.
    clear mv_has_next.
    if mv_children_only = abap_true and mv_array = abap_true.
      loop at mr_tree->* into ms_next using key array_index where path = mv_scope_path.
        mv_index = sy-tabix.
        mv_has_next = abap_true.
        exit.
      endloop.
    else.
      read table mr_tree->* into ms_next with key path = mv_scope_path.
      if sy-subrc = 0.
        mv_index = sy-tabix.
        mv_has_next = abap_true.
      endif.
    endif.
  endmethod.

  method advance.
    if mv_root_pending = abap_true.
      clear mv_root_pending.
      find_children( ).
      return.
    endif.

    mv_index = mv_index + 1.
    if mv_children_only = abap_true and mv_array = abap_true.
      clear mv_has_next.
      loop at mr_tree->* into ms_next using key array_index from mv_index to mv_index.
        mv_has_next = boolc( ms_next-path = mv_scope_path ).
      endloop.
      return.
    endif.
    read table mr_tree->* index mv_index into ms_next.
    if sy-subrc <> 0.
      clear mv_has_next.
    elseif mv_children_only = abap_true.
      mv_has_next = boolc( ms_next-path = mv_scope_path ).
    elseif strlen( ms_next-path ) < strlen( mv_scope_path ).
      clear mv_has_next.
    else.
      mv_has_next = boolc( substring( val = ms_next-path len = strlen( mv_scope_path ) ) = mv_scope_path ).
    endif.
  endmethod.

  method zif_ajson_node_iterator~has_next.
    rv_yes = mv_has_next.
  endmethod.

  method zif_ajson_node_iterator~next.
    if mr_revision->* <> mv_revision.
      zcx_ajson_error=>raise( 'JSON changed during node iteration' ).
    endif.
    if mv_has_next = abap_false.
      return.
    endif.
    rs_node = ms_next.
    if rs_node-path = ms_base_root-path and rs_node-name = ms_base_root-name.
      clear: rs_node-path, rs_node-name, rs_node-order.
    else.
      rs_node-path = substring( val = rs_node-path off = strlen( mv_base_path ) - 1 ).
    endif.
    advance( ).
  endmethod.
endclass.
