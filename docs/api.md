.. title:: API Reference

The API reference is generated from the library source. Start with the main module, then follow the module that defines the type or helper you need.

## Core API

- [TOML Serialization](api/toml_serialization.html) — the main module: `Toml` and `Toml_v100` flavors and entry points.
- [Types](api/toml_serialization/types.html) — core types such as `TomlValueRef`, `TomlError`, and `TomlFlag`.
- [Reader](api/toml_serialization/reader.html) — `TomlReader`, `readValue`, and parsing helpers.
- [Writer](api/toml_serialization/writer.html) — `TomlWriter`, `writeValue`, and array writers.
- [Decoder](api/toml_serialization/decoder.html) — `decode`, `loadFile`, `encode`, and `saveFile`.
- [Format](api/toml_serialization/format.html) — flavor definitions, flags, and spec versions.
- [Descriptor](api/toml_serialization/desc.html) — the default `Toml` format declaration.
- [Value Operations](api/toml_serialization/value_ops.html) — indexing, traversal, and mutation of `TomlValueRef`.
- [Lexer](api/toml_serialization/lexer.html) — lexer internals and parser error helpers.

## Standard Library Integrations

- [Net](api/toml_serialization/std/net.html) — `IpAddress` and `Port` hooks.
- [URI](api/toml_serialization/std/uri.html) — `Uri` hooks.

## Internal Modules

- [array_reader](api/toml_serialization/private/array_reader.html) — array reader internals.
- [utf8_validate](api/toml_serialization/private/utf8_validate.html) — UTF-8 validation internals.
- [utils](api/toml_serialization/private/utils.html) — shared parser internals.

- [API Index](api/theindex.html) — alphabetical index of API symbols.
