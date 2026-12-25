.. title:: Keyed Mode

.. importdoc:: ../api/toml_serialization.nim, ../api/toml_serialization/types.nim

Only objects, tuples, and [TomlValueRef] are allowed at the top level of a TOML document. Keyed mode lifts that restriction: pass a key to [decode] or [loadFile] and the parser moves to that key before reading the value. The parser skips non-matching key-value pairs in a single pass, validating their syntax as it goes.

.. include:: ../../examples/keyed_mode.nim
  :code:

```sh
nim c -r examples/keyed_mode.nim
```

```text
TOML Server
8005
Toml
Toml
```

The key must be a valid TOML basic key, quoted key, or dotted key. The target type can be any Nim type, including `int`, `string`, `seq`, or an object. A `seq` or `array` of objects reads an array of tables (`[[key]]`).

## Key matching

TOML keys are case sensitive by default. Pass a [TomlCase] value to change the matching:

- [TomlCaseSensitive](../api/toml_serialization/types.html#TomlCase) — exact match, the default.
- [TomlCaseInsensitive](../api/toml_serialization/types.html#TomlCase) — ASCII case is ignored.
- [TomlCaseNim](../api/toml_serialization/types.html#TomlCase) — Nim identifier rules: only the first character is case sensitive, underscores are ignored.

Keys may contain Unicode, but matching only folds ASCII case: `TomlCaseInsensitive` and `TomlCaseNim` ignore case for ASCII letters `A`–`Z` only. Non-ASCII characters must match exactly, so `ПоЛе` does not match `поле` even with `TomlCaseInsensitive`.

.. warning::
  Keyed mode cannot reach into an inline table. Given `server = { name = "x" }`, the key `"server.name"` will not work: the TOML grammar makes it hard to exit the inline table parser cleanly. Use a regular table, or decode the inline table into an object or [TomlValueRef] instead.
