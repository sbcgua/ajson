interface zif_ajson_node_iterator
  public.

  methods has_next
    returning
      value(rv_yes) type abap_bool.

  " Records are values; changing one never changes the source JSON.
  " Raises if the owner was modified after this iterator was created.
  methods next
    returning
      value(rs_node) type zif_ajson_types=>ty_node
    raising
      zcx_ajson_error.

endinterface.
