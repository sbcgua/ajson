# Follow-up after the performance fixes

Fix `stringify()` for object and array keys containing `/` in a separate change.

Reproduce with `ltcl_writer_test->set_escaped_parents` in
`src/core/zcl_ajson.clas.testclasses.abap`. Both values are readable, but
serialization loses descendants. Expected compact output is
`{"a/b":{"plain":{"c/d":{"other":2,"value":1}}}}`.

In `src/core/zcl_ajson.clas.locals_imp.abap`, `lcl_json_serializer->stringify_node`
builds `lv_children_path` using the raw name. The tree stores embedded slashes
as horizontal tabs in path segments. Encode those slashes when building the
lookup path, keeping the original name in the JSON output.

Add a regression assertion for the writer case and a parse/stringify round trip
for `{"a/b":[1],"a":{"b":[2]}}` so the two paths stay distinct. Run
`bash bin/test.sh` and `npm run lint`.
