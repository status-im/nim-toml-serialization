.. title:: Standard Library Types

.. importdoc:: ../api/toml_serialization/std/net.nim, ../api/toml_serialization/std/uri.nim, ../api/toml_serialization/types.nim, ../api/toml_serialization/reader.nim, ../api/toml_serialization/writer.nim

The library ships serialization hooks for a few standard library types in dedicated modules. Import the module instead of (or alongside) the `std` module to make the type usable as a field.

.. include:: ../../examples/stdlib_types.nim
  :code:

```sh
nim c -r examples/stdlib_types.nim
```

```text
127.0.0.1:8005
https://example.com/docs
```

- `toml_serialization/std/net` adds `IpAddress` (read and written as its string form) and `Port` (serialized as its base integer). It re-exports `std/net`.
- `toml_serialization/std/uri` adds `Uri`, read and written as its string form. It re-exports `std/uri`.

Each module defines [readValue] and [writeValue] for its types, so the hooks are available as soon as you import it. Invalid input raises [TomlError] with the parser's location.

For any other type, write your own hooks as shown in [readValue and writeValue](./read_value_and_write_value.html).
