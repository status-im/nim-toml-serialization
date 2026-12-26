.. title:: Dynamic Values

.. importdoc:: ../api/toml_serialization.nim, ../api/toml_serialization/types.nim, ../api/toml_serialization/value_ops.nim

[decode] with [TomlValueRef] accepts any valid TOML and keeps it as a dynamic tree. Use it when the document's shape is not known at compile time, or when a field must accept heterogeneous values. It costs more memory than decoding into fixed types, so prefer typed fields where you can.

.. include:: ../../examples/dynamic_values.nim
  :code:

```sh
nim c -r examples/dynamic_values.nim
```

```text
TOML Example
Tom Preston-Werner
8002
Hammer
true
true
  title="TOML Example"
  database.ports=[8001,8002,8003]
  database.enabled=false
  owner.name="Tom Preston-Werner"
[[products]]
  sku=738594937
  name="Hammer"
[[products]]
  sku=284758393
  name="Nail"
```

Each node is a [TomlValueRef] whose `kind` discriminant ([TomlKind]) tells you what it holds: `Int`, `Float`, `Bool`, `DateTime`, `String`, `Array`, `Tables` (array of tables), `Table`, or `InlineTable`. The `toml_serialization/value_ops` module adds JSON-like access:

- `node["key"]` and `node[i]` index tables and arrays and return a [TomlValueRef].
- The typed forms `node["key", T]` and `node[i, T]` call the typed [`[]`] overloads and return the value as `T`.
- `node{"a", "b"}` traverses safely, returning `nil` when a key is missing.
- [hasKey], [contains], [len], [getOrDefault], [delete], and [copy] cover the other table operations.
- `node["key"] = value` and `{}=` mutate the tree; [encode] writes it back as full-spec TOML.

An array of tables is a [TomlKind] `Tables` node holding `tablesVal: seq[TomlTableRef]`; index that sequence to reach each table.

## Mixing dynamic and typed fields

An object field typed [TomlValueRef] captures just that value dynamically while the rest of the object stays typed. Use it for one irregular field without giving up type safety elsewhere. See [Objects and Values](./objects.html).

## Ordered tables

By default [TomlTable] is a `Table[string, TomlValueRef]`. Compile with `-d:tomlOrderedTable` ([tomlOrderedTable]) to use `OrderedTable` instead, which preserves the document's key order when you re-encode.
