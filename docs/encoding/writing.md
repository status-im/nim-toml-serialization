.. title:: Writing TOML

.. importdoc:: ../api/toml_serialization.nim, ../api/toml_serialization/types.nim, ../api/toml_serialization/writer.nim

[encode] returns a TOML string. Objects become tables, nested objects become `[table]` sections, and a `seq` or `array` of objects becomes an array of tables (`[[name]]`).

.. include:: ../../examples/encoding.nim
  :code:

```sh
nim c -r examples/encoding.nim
```

```text
title = "TOML Example"
[database]
  server = "192.168.1.1"
  ports = [8001, 8002, 8003]
  enabled = true
```

The encoder writes a subset of TOML sufficient to round-trip Nim values: decoding the output reproduces the original object. Optional fields are written only when present (see [Optional Fields](../decoding/optional_fields.html)).

## Encoding dynamic values

A [TomlValueRef] encodes to full-spec TOML, including dotted keys and arrays of tables. Use it to write documents whose shape you build at run time; see [Dynamic Values](../decoding/dynamic_values.html).

## Writer flags

The same [flags](../advanced/flags.html) that steer the reader also steer the writer. [TomlInlineTableNewline](../api/toml_serialization/types.html#TomlFlag) breaks inline tables across lines, and [TomlHourMinute](../api/toml_serialization/types.html#TomlFlag) writes a time without seconds when they are zero. Pass them as `flags = {...}` to [encode].

## Custom output

Override [writeValue] to control how a type is written — for example, to emit an enum as a string or a number as text. See [readValue and writeValue](../custom_types/read_value_and_write_value.html).
