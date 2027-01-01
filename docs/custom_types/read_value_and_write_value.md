.. title:: readValue and writeValue

.. importdoc:: ../api/toml_serialization.nim, ../api/toml_serialization/reader.nim, ../api/toml_serialization/writer.nim, ../api/toml_serialization/types.nim

To serialize your own type, overload [readValue] and [writeValue]:

```nim
proc readValue*(r: var TomlReader, value: var T)
proc writeValue*(w: var TomlWriter, value: T)
```

The reader overload fills `value` from the parser's current position; the writer overload appends the TOML representation of `value`. Define them in the same module as the call to [decode]/[encode], or import them from another module.

Generic hooks that delegate to another hook, such as `Option[T]`, need `mixin readValue` or `mixin writeValue` inside the body so Nim considers overloads defined at the call site. Concrete hooks that call parser helpers directly do not need a `mixin`.

.. include:: ../../examples/custom_types.nim
  :code:

```sh
nim c -r examples/custom_types.nim
```

```text
8005
512
[10, 20, 30]
{TIG, MMA}
```

This example covers the common shapes:

- A `distinct` type (`Port`) validated on read and written as its base integer.
- A `Table[string, int]` read with the [parseTable] template, which iterates keys of a regular or inline table.
- A fixed `array` read with the indexed [parseList(r, idx, body)] template.
- A `set` read with the non-indexed [parseList(r, body)] template.

Built-in hooks cover `seq`, `array`, objects, tuples, and the primitive types. For `Table` or `set`, write a [readValue] tailored to your element type.

## Reader helpers

Inside [readValue] you can call the parser helpers directly instead of recursing through [readValue]:

- [parseInt], [parseBool], [parseEnum] — typed scalars.
- [parseNumber] — integer text plus its [Sign] and [NumberBase], for big numbers.
- [parseFloat] — float text plus its [Sign].
- [parseString] — string text plus whether it is multi-line and literal.
- [parseAsString] — any valid TOML value rendered as a string.
- [parseDate], [parseTime], [parseDateTime] — structured date/time values.
- [parseValue] — a dynamic [TomlValueRef].
- [parseTable] and [parseList] — table and array iteration.

Report invalid input with [raiseUnexpectedValue] so the error carries the parser's line and column.

## Writer helpers

[writeValue] dispatches to the right overload, [writeArray] writes a TOML array, and [writeArrayOfTable] writes `[[name]]` sections. Append raw text to `w.stream` when you need full control.
