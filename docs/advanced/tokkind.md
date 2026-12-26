.. title:: Runtime Value Inspection

.. importdoc:: ../api/toml_serialization/reader.nim, ../api/toml_serialization/types.nim

When a field can hold more than one kind of TOML value, [tokKind] peeks at the next value's category without consuming it. Branch on the result and call the matching parser helper.

.. include:: ../../examples/tokkind.nim
  :code:

```sh
nim c -r examples/tokkind.nim
```

```text
127
true
hello toml
["toml", "test"]
```

Here one `Fat` type accepts an integer, a boolean, a string, or an array, depending on what the document supplies. [TomlTokKind] has five cases:

- `NumberOrDate` — an integer, float, or date/time literal.
- `Bool` — `true` or `false`.
- `String` — a basic or literal string.
- `Array` — a TOML array.
- `Table` — an inline table.

[tokKind] only looks at the first character, so it is cheap. After choosing a branch, consume the value with [parseInt], [parseBool], [parseAsString], [parseList], [parseTable], or [parseValue]. For a fully dynamic result, [parseValue] returns a [TomlValueRef] you can inspect later; see [Dynamic Values](../decoding/dynamic_values.html).
