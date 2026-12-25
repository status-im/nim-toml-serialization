.. title:: Objects and Values

.. importdoc:: ../api/toml_serialization.nim, ../api/toml_serialization/types.nim

[decode] parses TOML text into a value of the requested type. Objects, tuples, and [TomlValueRef] are allowed at the top level; basic types such as `int` or `string` must be reached through a key (see [Keyed Mode](./keyed_mode.html)).

.. include:: ../../examples/decoding_objects.nim
  :code:

```sh
nim c -r examples/decoding_objects.nim
```

```text
TOML Example
Tom Preston-Werner born 1979
192.168.1.1 ports [8001, 8002, 8003]
hosts: @["alpha", "omega"]
```

TOML tables map to nested object fields, arrays map to `array` and `seq`, and the parser converts each value directly into its Nim type. Unknown keys raise [TomlError] unless you opt out; see [Unknown Fields](./unknown_fields.html).

[decode] also accepts `openArray[byte]`, so bytes read from a socket or a file work without a string copy.

## Which Nim type for which TOML value

Most TOML values have an obvious Nim counterpart: integers map to Nim's built-in `SomeInteger` type class (any signed or unsigned integer), floats to the built-in `SomeFloat` type class, booleans to `bool`, strings to `string`, and arrays to `seq` or `array`. A few values need a deliberate choice:

- **Date and time.** TOML date-times follow [RFC 3339](https://tools.ietf.org/html/rfc3339). Use [TomlDateTime], [TomlDate], or [TomlTime] for structured access, or `string` to keep the raw text.
- **Heterogeneous arrays.** A mixed array such as `[1, "two", true]` has no single Nim element type. Read it as `string` or [TomlValueRef].
- **Dotted keys.** When decoding into an object, keys must not be dotted. Use [Keyed Mode](./keyed_mode.html) or [TomlValueRef] for dotted keys.
- **Arrays of tables.** A `seq` of objects reads `[[table]]` sections; keyed mode can also extract them directly.

Every value can also be read as a `string`, which keeps the raw TOML text, or as a [TomlValueRef], which keeps it dynamic. A field can be typed strictly, kept as text, or left dynamic:

.. include:: ../../examples/value_types.nim
  :code:

```text
1979
7
8
1979-05-27T07:32:00-08:00
DateTime
27
```

[TomlDateTime] splits into optional `date`, `time`, and `zone` parts, so it can represent a local date, a local time, a local date-time, or an offset date-time. [TomlTime] carries a `subsecond` field; the parser keeps 6 digits by default and truncates longer precision. Override it with `-d:tomlSubsecondPrecision=numDigits` ([tomlSubsecondPrecision]).

## Errors

Invalid TOML or a value that doesn't fit its field raises a [TomlError] (a `SerializationError`) carrying the line and column of the problem. Catch it at the boundary where you accept external input.
