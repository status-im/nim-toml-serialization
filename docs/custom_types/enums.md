.. title:: Enums

.. importdoc:: ../api/toml_serialization/reader.nim, ../api/toml_serialization/writer.nim

TOML has no enum type of its own. By default, the reader matches a TOML string against the enum member names, and the writer emits the member name as a TOML string: `Level.Debug` becomes `"Debug"`. With `allowNumericRepr` enabled, the reader also accepts a TOML integer equal to the enum's ordinal value, such as `2` for `Level.Warn`. The example below uses both forms.

.. include:: ../../examples/enums.nim
  :code:

```sh
nim c -r examples/enums.nim
```

```text
Debug Warn
level = "Debug"
fallback = "Warn"
```

A string value may be a basic string (`"Debug"`) or a literal string (`'Debug'`); multi-line strings are not allowed for enums. An ordinal value is a TOML integer equal to the enum's ordinal.

## Configuring enum reading

Tune how a specific enum is read with [configureTomlDeserialization]:

```nim
configureTomlDeserialization(
  T: type[enum],
  allowNumericRepr: static[bool] = false,
  stringNormalizer: static[proc(s: string): string] = strictNormalize)
```

- `allowNumericRepr` accepts integer ordinals. It requires a numerically-valued enum (not one with associated strings).
- `stringNormalizer` transforms the input before matching. The default `strictNormalize` matches exactly; pass `toLowerAscii` for case-insensitive matching or `nimIdentNormalize` for Nim identifier rules.

The template generates a [readValue] overload for the enum, so call it once at module scope.

## Writing enums

The built-in writer emits `$value`. Override [writeValue] to produce a different representation, such as the ordinal:

```nim
proc writeValue*(w: var TomlWriter, value: Level) {.raises: [IOError].} =
  w.writeValue(ord value)
```
