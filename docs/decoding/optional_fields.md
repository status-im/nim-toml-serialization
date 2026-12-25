.. title:: Optional Fields

.. importdoc:: ../api/toml_serialization/types.nim

A field typed `Option[T]` may be absent from the document. When the key is missing the field stays `none`; when present it is decoded as `T`. The encoder writes an optional field only when it holds a value.

.. include:: ../../examples/optional_fields.nim
  :code:

```sh
nim c -r examples/optional_fields.nim
```

```text
al 30
true true
name = "beta"
```

## results.Opt

The [results](https://github.com/arnetheduck/nim-results) library's `Opt[T]` works the same way. Import `toml_serialization/pkg/results` to add the reader and writer hooks; it re-exports `results`, so one import gives you both `Opt` and its serialization support. `Opt` fields are treated as optional exactly like `Option`: absent keys leave them empty, and empty fields are not written.
