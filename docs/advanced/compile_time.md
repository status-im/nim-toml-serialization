.. title:: Compile-Time Decoding

.. importdoc:: ../api/toml_serialization.nim

[decode] and [loadFile] run in the Nim VM, so you can initialize a `const` straight from TOML. At compile time [loadFile] reads the file with `staticRead`; [decode] works on any constant string or byte sequence.

.. include:: ../../examples/compile_time.nim
  :code:

```sh
nim c -r examples/compile_time.nim
```

```text
TOML Server
8005
8005
```

The `static` block prints during compilation; the final `echo` runs at run time. Both see the same decoded value.

Use this to bake configuration into a binary, to validate a TOML file at build time, or to build lookup tables from TOML data. The same type rules apply as at run time: a record at the top level, or a key for a basic value. TOML errors become compile-time errors.
