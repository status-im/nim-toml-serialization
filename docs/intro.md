.. title:: Welcome to toml_serialization!

.. importdoc:: api/toml_serialization.nim, api/toml_serialization/desc.nim, api/toml_serialization/types.nim

toml_serialization reads and writes [TOML](https://toml.io) for Nim programs. Write your Nim types, and the library parses TOML text directly into them: keys map to object fields and values convert to their declared types. toml_serialization is a member of the [nim-serialization](https://github.com/status-im/nim-serialization) family.

The default [Toml] format enables the TOML v1.1.0 syntax extensions by default, and a stricter [Toml_v100] flavor turns them off. Full conformance with the final TOML v1.0.0 and v1.1.0 specs is still in progress: the `toml-test` runner includes known failing cases in its skip list.

## Install

You need Nim 2.2.14 or newer and a C compiler. Add the package to your project:

```sh
nimble install toml_serialization
```

For a Nimble package, add `requires "toml_serialization >= 0.3.0"` to its `.nimble` file.

## Your first decode

Save this as `hello.nim`, or run `examples/hello.nim` from this repository:

.. include:: ../examples/hello.nim
  :code:

[decode] parses the text and populates the object in one step. Field names match TOML keys.

```sh
nim c -r hello.nim
```

```text
TOML Server listening on port 8005
```

Encoding works the same way in reverse: [encode] returns a TOML string, and [loadFile] / [saveFile] work with files.

## Choosing a decoding mode

The library offers several ways to read TOML, from strict to fully dynamic:

1. [Objects and values](./decoding/objects.html) — decode straight into Nim types. The fastest mode; parses a subset of TOML.
2. [Keyed mode](./decoding/keyed_mode.html) — extract a single value or subtree by dotted key.
3. [Dynamic values](./decoding/dynamic_values.html) — decode any valid TOML into [TomlValueRef] and inspect it at run time.

Mix the modes freely: an object field can itself be a [TomlValueRef] or a plain `string` when a value's shape varies.

Continue with [Objects and Values](./decoding/objects.html), or see [Writing TOML](./encoding/writing.html) for the encoder.

.. note::
  On Windows, deeply nested objects may need a larger stack. Add `--passL:"-Wl,--stack,8388608"` to the compiler command line if you hit stack overflows.
