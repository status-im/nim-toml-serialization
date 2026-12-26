.. title:: Flavors

.. importdoc:: ../api/toml_serialization.nim, ../api/toml_serialization/desc.nim, ../api/toml_serialization/format.nim, ../api/toml_serialization/reader.nim, ../api/toml_serialization/writer.nim

A *flavor* is a named serialization style: its own MIME type, reader/writer hooks, and default flags. The built-in [Toml] and [Toml_v100] are flavors. Define your own with [createTomlFlavor] when a type needs a different wire representation than the default — for example, integers encoded as strings.

.. include:: ../../examples/flavors.nim
  :code:

```sh
nim c -r examples/flavors.nim
```

```text
color = "yellow"
quantity = "12"

color = "yellow"
quantity = 12
```

`StringyToml` writes integers as quoted strings and reads them back, while the default [Toml] flavor still writes plain integers. The hooks are typed [TomlWriter] and [TomlReader] parameterized by `StringyToml`, so they apply only to that flavor.

## Creating a flavor

```nim
createTomlFlavor MyToml,
  mimeTypeValue = "application/toml",
  automaticObjectSerialization = false,
  automaticPrimitivesSerialization = true,
  runtimeFlags = Toml_v110_Flags,
  version = TomlVersion_v110
```

- `automaticObjectSerialization` generates object/tuple hooks automatically. With it off, call `T.useDefaultSerializationIn MyToml` for each object you want serialized, or write [readValue]/[writeValue] yourself.
- `automaticPrimitivesSerialization` does the same for primitive types. Turn it off and opt individual types back in with [setAutoSerialization] (or the read/write-only variants, [setAutoSerializationRead] and [setAutoSerializationWrite]) when you want to override most primitives but keep a few.
- `runtimeFlags` and `version` set the flavor's default flags and TOML version ([TomlVersion]); a flavor with version at or above `TomlVersion_v110` always includes [Toml_v110_Flags].

`useDefaultSerializationIn` wires the standard object hooks into the flavor; the example uses it for `Banana`. All the usual entry points ([decode], [encode], [loadFile], [saveFile], and keyed mode) work on any flavor.
