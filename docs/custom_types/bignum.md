.. title:: Big Numbers

.. importdoc:: ../api/toml_serialization/reader.nim, ../api/toml_serialization/types.nim, ../api/toml_serialization/lexer.nim

TOML integers are 64-bit signed. To read arbitrary-precision integers, use the [parseNumber] helper, which returns the digit text together with its [Sign] and [NumberBase], then hand that text to a big-integer library such as [stint](https://github.com/status-im/nim-stint).

.. include:: ../../examples/bignum.nim
  :code:

```sh
nimble install stint
nim c -r examples/bignum.nim
```

```text
12345678901234567890
```

[parseNumber] strips TOML's `_` digit separators and reports the base ([NumberBase]: [base10](../api/toml_serialization/types.html#NumberBase), [base16](../api/toml_serialization/types.html#NumberBase), [base8](../api/toml_serialization/types.html#NumberBase), or [base2](../api/toml_serialization/types.html#NumberBase)), so the same hook handles decimal, hex, octal, and binary literals. Reject a negative sign for unsigned targets with [raiseTomlErr] and the `errNegateUint` value of [TomlErrorKind], and convert `ValueError` from the big-integer parser into a reader error with `r.raiseUnexpectedValue` so the error keeps its source location.
