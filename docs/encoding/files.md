.. title:: Files

.. importdoc:: ../api/toml_serialization.nim, ../api/toml_serialization/types.nim

[loadFile] reads and decodes a file; [saveFile] encodes and writes one. Both accept the same keyed and flag arguments as [decode] and [encode].

.. include:: ../../examples/files.nim
  :code:

The input file `examples/server.toml`:

.. include:: ../../examples/server.toml
  :code: toml

```sh
nim c -r examples/files.nim
```

```text
TOML Server:8005
8005
```

[loadFile] accepts a key to extract one value or subtree, and a [TomlCase] matching mode (see [Keyed Mode](../decoding/keyed_mode.html)), exactly like keyed [decode]. At compile time [loadFile] reads the file with `staticRead`, so it can initialize a `const`; see [Compile-Time Decoding](../advanced/compile_time.html).

[saveFile] writes an object or a [TomlValueRef]. Like [encode], it takes a record at the top level: an object, a tuple, or a [TomlValueRef].

.. note::
  File errors surface as `IOError`; decoding errors as [TomlError]. The stream is closed even when decoding fails.
