.. title:: Flags and Spec Versions

.. importdoc:: ../api/toml_serialization.nim, ../api/toml_serialization/desc.nim, ../api/toml_serialization/types.nim, ../api/toml_serialization/format.nim

The default [Toml] flavor enables the TOML v1.1.0 syntax extensions. The [Toml_v100] flavor disables them. Several v1.1.0 relaxations are available as opt-in flags on [Toml_v100], and are enabled by default on [Toml].

.. include:: ../../examples/flags.nim
  :code:

```sh
nim c -r examples/flags.nim
```

```text
TOML Server
8005
[sub]
  inner = {
    ip = "127.0.0.1",
    port = 8005,
    name = "TOML Server"
  }
```

Pass flags as `flags = {...}` to [decode], [loadFile], [encode], or [saveFile]. The [TomlFlag] values are:

- [TomlInlineTableNewline](../api/toml_serialization/types.html#TomlFlag) — allow newlines inside inline tables, and make the writer break them across lines.
- [TomlInlineTableTrailingComma](../api/toml_serialization/types.html#TomlFlag) — allow a trailing comma in an inline table.
- [TomlHexEscape](../api/toml_serialization/types.html#TomlFlag) — allow `\xHH` escape sequences in strings (the spec only defines `\uHHHH` and `\UHHHHHHHH`).
- [TomlHourMinute](../api/toml_serialization/types.html#TomlFlag) — allow `HH:MM` times without seconds.
- [TomlStrictComma](../api/toml_serialization/types.html#TomlFlag) — require commas between array and inline-table elements; without it, whitespace also separates elements.
- [TomlUnknownFields](../api/toml_serialization/types.html#TomlFlag) — skip keys with no matching field; see [Unknown Fields](../decoding/unknown_fields.html).

The first five are the [Toml_v110_Flags] set, active by default on [Toml]. [TomlUnknownFields](../api/toml_serialization/types.html#TomlFlag) is always opt-in.

## Compile-time switches

Two `booldefine`/`intdefine` switches change library-wide behavior:

- `-d:tomlOrderedTable` ([tomlOrderedTable]) — use `OrderedTable` for [TomlTable], preserving key order.
- `-d:tomlSubsecondPrecision=N` ([tomlSubsecondPrecision]) — keep `N` subsecond digits when parsing times (default 6).
