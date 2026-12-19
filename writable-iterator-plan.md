# Writable iterator: concept and implementation plan

## Agreed behavior

- Keep iterator items as `REF TO zif_ajson`.
- Add `iv_in_place TYPE abap_bool DEFAULT abap_false` to `slice`,
  `iterate_array`, and `iterate_object`. Existing calls retain independent copies.
- In-place items are live views. Relative reads and writes address a subtree of
  the original JSON immediately, without copying the subtree on item creation.
- Support nested slicing and iteration on views, including independent copies
  requested from a view. Retained items keep their own bindings after `next()`.
- Accept an empty public `mt_json_tree` on views. Interface methods must still
  work; direct table consumers need migration or explicit materialization.
- Initially support changes within items, including adding/deleting descendants
  and pushing into arrays inside an item. Reject replacing/deleting the view root
  with `set( '/' )`, `delete( '/' )`, or `clear()`.
- Options are local to a view. A frozen owner always prevents writes. Derived
  views must not bypass the read-only restrictions of their source view.
- No performance conclusions from transpiled execution. Measure on a real ABAP
  system; use the transpiler only for functional tests.

## Live views

Implement views in `zcl_ajson` itself, retaining the original owner and a base
path. Resolve paths centrally. Reuse existing typed getters through `get_item`
and typed setters through `set`. Keep fluent mutation return values bound to the
view. Avoid temporary changes to owner options; delegated writes must use the
view's effective conversion options.

Keep storage ownership separate from permission ancestry: flattening nested view
paths must not discard a source view's local freeze restriction. Check the
owner's current frozen state on every write, including freezing after view
creation.

Materialize a correctly rebased, independent subtree for bulk operations where
the existing implementation requires a concrete tree. Cover `clone`, `filter`,
`map`, `stringify`, `to_abap`, and copy-mode `slice`. Ordinary getters, writes,
and item iteration must not materialize entire item subtrees.

## Node iterator

Add a public node-iterator interface and a factory on `zif_ajson`; implementation
classes can remain local. Return `zif_ajson_types=>ty_node` records by value, not
row references. A changed returned record cannot bypass JSON validation.

Support immediate children of a path and an entire subtree including its root.
The root path covers all nodes. Return paths relative to the JSON handle, so a
view's owner path does not leak through node records. Immediate array children
use numeric index order; object children use name order. Full subtree traversal
initially uses the existing primary `path/name` table order, not serializer order.

Use revision-based invalidation rather than locks. Capture the original owner's
revision when constructing the iterator; check it before accessing the tree in
`next()`. Mutations through any alias/view change the same owner revision. Raise
`zcx_ajson_error` if the tree changed. This detects changes, without preventing or
rolling them back, and needs no explicit iterator close/unlock lifecycle.

Invalidate before the first tree modification, including writes that subsequently
fail. Do not retain row references across caller-controlled operations. The new
node iterator can declare checked exceptions without changing the existing item
iterator's `next()` signature.

## Writable item iterator

During construction, consume an immediate-children node iterator and snapshot
only each child's path, not its subtree. Complete node traversal before exposing
items to caller code. `next()` obtains either a live view or an independent copy
through `slice`, according to `iv_in_place`. Snapshot order is numeric for arrays
and alphabetical for objects. Changes inside items do not affect membership.
Structural edits to the iterated container through other aliases are outside the
initial writable-iteration contract.

## Direct tree consumers

- Use node iteration for item enumeration and subtree copying/conversion.
- Handle views passed as values to `set` and `push`, including views nested in
  converted ABAP structures/tables. `convert_ajson` currently reads the raw tree.
- Migrate utility tree walkers or document cloning as the escape hatch. Preserve
  `merge`'s existing behavior of modifying its first JSON input; do not silently
  clone away that behavior.
- Keep existing keyed tree algorithms where appropriate. A sequential iterator
  does not automatically replace random lookup or serializer recursion.
- Preserve ABAP 7.02 compatibility and existing copy-mode behavior.

## Implementation sequence

1. Add independently committable performance report scenarios. Keep them usable
   before the new API exists through dynamic feature detection. Prepare wide,
   nested array items outside timed runs. Compare copy/live reads and equivalent
   base-object updates (copy-modify-write-back versus in-place modification).
2. Add the node iterator, subtree traversal/rebasing, and owner revisions. Test
   ordering, bounds, record independence, exhaustion, and invalidation.
3. Add live views and the in-place slice flag. Cover reads, writes, chaining,
   options, freezing, root restrictions, and materialized operations.
4. Replace item cursor traversal with child-path snapshots and add the factory
   flags. Update the original writable test to request in-place behavior. Test
   nested iteration, retained views, and unchanged copy-mode isolation.
5. Cover external tree consumers and document the public API and empty-tree
   compromise. Keep the performance report's diff independent of feature files.
6. Run `abaplint` and `bash bin/test.sh`, resolve regressions, and review the final
   diff. Report any configured skipped tests and remaining limitations.

## Validation targets

- Full and child node traversal, missing/empty/scalar scopes, numeric ordering
  beyond index 9, view-relative paths, and names containing special characters.
- Invalidation by `set`, `delete`, `push`, `touch_array`, and `clear`, including
  writes through aliases and failed operations that partially modify storage.
- Writable array/object items, nested views/iterators, retained items, descendant
  deletion/replacement, array pushes, and copy-mode independence.
- Local options, option propagation to writes/conversion, local/source/owner
  freezing, restricted view-root operations, and fluent returns.
- Bulk methods and using views as JSON values without exposing empty trees to
  existing converters.
- Existing regression tests and lint, with real-system benchmarks left to the
  repository owner.

## Potential next step: utilities that accept views

Refactor `diff`, `merge`, and `is_equal` to accept live views directly, removing
the current requirement to clone view inputs first. The node iterator provides
view-relative traversal without relying on the view's empty `mt_json_tree`.

- Replace direct tree loops in the diff helpers with child-node iteration, and
  replace direct table lookups with interface reads or node iteration.
- Update `delete_empty_nodes` to collect candidate paths before deleting them,
  so its writes do not invalidate an active node iterator.
- Preserve `merge`'s behavior of modifying its first input, including when that
  input is a view. Do not implicitly clone away changes to the original owner.
- `is_equal` should gain view support through its existing use of `diff`.
- Decide how empty-root cleanup behaves for views. Proposed behavior: retain an
  empty root container, since views prohibit deleting their own root. This is a
  proposal for the follow-up, not an agreed change to the current contract.
- Test utilities on views and nested views, confirm merge updates the owner
  without changing siblings, cover empty-root handling, and retain regression
  coverage for ordinary JSON instances.
