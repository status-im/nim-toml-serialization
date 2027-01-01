.. title:: Unknown Fields

.. importdoc:: ../api/toml_serialization/types.nim

By default the decoder rejects a key that has no matching field, raising [TomlError]. Two mechanisms let you accept documents that carry extra data.

.. include:: ../../examples/unknown_fields.nim
  :code:

```sh
nim c -r examples/unknown_fields.nim
```

```text
rejected: (2, 6) Unexpected field 'dob' while deserializing 'Owner'
Tom Preston-Werner
Tom Preston-Werner 42
```

## Skipping unknown fields

Pass `flags = {TomlUnknownFields}` ([TomlFlag]) to skip every key without a matching field. Skipping happens in a single validating pass: the skipped value must still be valid TOML, or the parser raises. Use it when reading a document that may grow new keys over time.

## Skipping a known field

Type a field [TomlVoid] to skip that one known key without storing it. The value is parsed and validated, then discarded. Use it when you know a key exists but don't need its contents.

.. note::
  Because of an internal optimization, unknown keys that appear *after* all known fields may be accepted even without the flag. Don't rely on that; set [TomlUnknownFields](../api/toml_serialization/types.html#TomlFlag) explicitly when you want to tolerate extra keys.
