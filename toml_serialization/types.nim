# toml-serialization
# Copyright (c) 2020-2026 Status Research & Development GmbH
# Licensed and distributed under either of
#   * MIT license: [LICENSE-MIT](LICENSE-MIT) or http://opensource.org/licenses/MIT
#   * Apache License, Version 2.0, ([LICENSE-APACHE](LICENSE-APACHE) or http://www.apache.org/licenses/LICENSE-2.0)
# at your option. This file may not be copied, modified, or distributed except according to those terms.

## Core TOML value and option types shared by the reader, writer, and value API.

{.push raises: [], gcsafe.}

import
  std/[tables, options, math],
  serialization/errors,
  faststreams/inputs,
  ./desc

export
  errors

const
  defaultStringCapacity* = 256
    ## Initial capacity, in characters, of temporary key and string buffers.
  tomlSubsecondPrecision* {.intdefine.} = 6
    ## Number of fractional-second digits parsed; set with `-d:tomlSubsecondPrecision=N`.
  tomlOrderedTable* {.booldefine.} = false
    ## Use `OrderedTable` instead of `Table` for `TomlTable`; set with `-d:tomlOrderedTable=true`.

template TableForToml(A, B: type): type =
  when tomlOrderedTable:
    OrderedTable[A, B]
  else:
    Table[A, B]

type
  TomlError* = object of SerializationError
    ## Invalid TOML syntax or a value that cannot be converted to the requested Nim type.

  Sign* {.pure.} = enum
    ## Sign parsed before a numeric TOML value.
    None ## No sign prefix.
    Pos  ## Leading `+`.
    Neg  ## Leading `-`.

  NumberBase* = enum
    ## Base of an integer literal.
    base10 ## Decimal (no prefix or `0d`).
    base16 ## Hexadecimal (`0x`).
    base8  ## Octal (`0o`).
    base2  ## Binary (`0b`).

  StringType* {.pure.} = enum
    ## Quoting style of a TOML string.
    Basic   ## Double-quoted (`"..."`).
    Literal ## Single-quoted (`'...'`).

  TomlVoid* = object
    ## Target that parses and discards a TOML value.

  TomlCase* = enum
    ## Key matching mode for object fields and table names.
    TomlCaseSensitive   ## Exact byte match.
    TomlCaseInsensitive ## Ignore ASCII case.
    TomlCaseNim         ## Nim identifier rules: first character case-sensitive, underscores ignored.

  TomlFlag* = enum
    ## Optional TOML syntax or decoding behavior.
    TomlInlineTableNewline       ## Allow newlines in inline tables; the writer breaks them across lines.
    TomlInlineTableTrailingComma ## Allow a trailing comma in inline tables.
    TomlHexEscape                ## Allow `\xHH` escapes in strings.
    TomlHourMinute               ## Allow `HH:MM` times without seconds; the writer omits zero seconds.
    TomlUnknownFields            ## Skip keys with no matching field instead of raising.
    TomlStrictComma              ## Require commas between array and inline-table elements; without it, whitespace also separates elements.

  TomlFlags* = set[TomlFlag]
    ## Set of `TomlFlag` values.

  TomlKind* {.pure.} = enum
    ## Kind of a TOML value; selects the active field of `TomlValue`.
    Int         ## Signed integer (`intVal`).
    Float       ## Floating-point number (`floatVal`).
    Bool        ## Boolean (`boolVal`).
    DateTime    ## Date, time, or date-time (`dateTime`).
    String      ## String (`stringVal`).
    Array       ## Array (`arrayVal`).
    Tables      ## Array of tables (`tablesVal`).
    Table       ## Table (`tableVal`).
    InlineTable ## Inline table (`tableVal`).

  TomlTokKind* {.pure.} = enum
    ## Coarse category of the next TOML token.
    NumberOrDate ## Number or date/time.
    Bool         ## Boolean.
    String       ## String.
    Array        ## Array.
    Table        ## Inline table.

  TomlDate* = object
    ## Calendar date in a TOML date-time.
    year*: int  ## Four-digit year.
    month*: int ## Month, 1 to 12.
    day*: int   ## Day of month, 1 to 31.

  TomlTime* = object
    ## Time of day in a TOML date-time.
    hour*: int      ## Hour, 0 to 23.
    minute*: int    ## Minute, 0 to 59.
    second*: int    ## Second, 0 to 60.
    subsecond*: int ## Fractional seconds from up to `tomlSubsecondPrecision` digits.

  TomlTimeZone* = object
    ## UTC offset in a TOML date-time.
    positiveShift*: bool ## True for `+` and `Z`, false for `-`.
    hourShift*: int      ## Offset hours.
    minuteShift*: int    ## Offset minutes.

  TomlDateTime* = object
    ## TOML date-time; each component is present only if written in the input.
    date*: Option[TomlDate]     ## Date part, if present.
    time*: Option[TomlTime]     ## Time part, if present.
    zone*: Option[TomlTimeZone] ## UTC offset, if present.

  TomlTable* = TableForToml(string, TomlValueRef)
    ## Table keyed by string; `OrderedTable` when `tomlOrderedTable` is true.
  TomlTableRef* = ref TomlTable
    ## Reference to a `TomlTable`.

  TomlValueRef* = ref TomlValue
    ## Dynamically typed TOML value. Use it to decode arbitrary TOML, to type a
    ## field that can hold any value, or as the target when writing values
    ## without a fixed Nim type. `kind` selects the active value field.
  TomlValue* = object
    ## Dynamically typed TOML value; `kind` selects which field is active.
    case kind*: TomlKind
    of TomlKind.Int:
      intVal*: int64 ## Integer value when `kind` is `TomlKind.Int`.
    of TomlKind.Float:
      floatVal*: float64 ## Floating-point value when `kind` is `TomlKind.Float`.
    of TomlKind.Bool:
      boolVal*: bool ## Boolean value when `kind` is `TomlKind.Bool`.
    of TomlKind.DateTime:
      dateTime*: TomlDateTime ## Date-time when `kind` is `TomlKind.DateTime`.
    of TomlKind.String:
      stringVal*: string ## String value when `kind` is `TomlKind.String`.
    # Array: immutable
    of TomlKind.Array:
      arrayVal*: seq[TomlValueRef] ## Elements when `kind` is `TomlKind.Array`.
    # Array of Tables: mutable
    of TomlKind.Tables:
      tablesVal*: seq[TomlTableRef] ## Tables when `kind` is `TomlKind.Tables`.
    # Table: mutable
    # Inline Table: immutable
    of TomlKind.Table, TomlKind.InlineTable:
      tableVal*: TomlTableRef ## Table when `kind` is `TomlKind.Table` or `TomlKind.InlineTable`.

template isOptional*(_: type Toml, T: distinct type): bool =
  ## Whether `T` is treated as an optional field type; false for non-`Option` types.
  false
template isOptional*[X](_: type Toml, T: distinct type Option[X]): bool =
  ## Whether `T` is an optional field type; true for `Option[X]`.
  true

template baseType*[X](_: type Toml, T: distinct type Option[X]): type =
  ## The underlying type `X` of `Option[X]`.
  X

template shouldWriteField*[T](_: type Toml, field: Option[T]): bool =
  ## Whether an optional field should be written; true when it is `some`.
  field.isSome

func isFieldExpected*(_: type Toml, T: distinct type): bool {.compileTime.} =
  ## Whether a field of type `T` counts toward `totalExpectedFields`; true for non-`Option` types.
  true
func isFieldExpected*[X](_: type Toml, T: distinct type Option[X]): bool {.compileTime.} =
  ## Optional fields do not count toward `totalExpectedFields`.
  false

func totalExpectedFields*(T: type): int {.compileTime.} =
  ## Number of non-optional fields serialized for `T`.
  mixin isFieldExpected,
        enumAllSerializedFields

  enumAllSerializedFields(T):
    if isFieldExpected(Toml, FieldType):
      inc result

template isArrayLike*(T: type): bool =
  ## Whether `T`, or `Option[T]`, is a `seq` or `array`.
  mixin isOptional, baseType

  when T is seq|array:
    true
  elif isOptional(Toml, T):
    baseType(Toml, T) is seq|array
  else:
    false

when tomlOrderedTable:
  template withValue*(x: TomlTable, key: string,
                      value, body1, body2: untyped) =
    ## Looks up `key` in `x`; runs `body1` with `value` bound to the entry, or `body2` if missing.
    var valx = x.getOrDefault(key, nil)
    if valx.isNil:
      body2
    else:
      let value {.inject.} = addr(valx)
      body1

func `==`*(a, b: TomlValueRef): bool

func `==`*(a, b: TomlTableRef): bool =
  ## Returns true when both tables have the same keys and equal values.
  result = true
  if a.len != b.len:
    return false

  result = a[] == b[]

func `==`*(a, b: TomlValueRef): bool =
  ## Compares two TOML values structurally. Floats are equal within `1e-7`;
  ## non-finite floats compare by classification.
  const
    tableKind = {TomlKind.Table, TomlKind.InlineTable}

  if a.isNil:
    if b.isNil: return true
    return false

  if b.isNil or a.kind != b.kind:
    if not(a.kind in tableKind and b.kind in tableKind):
      return false

  case a.kind:
  of TomlKind.Int:
    result = a.intVal == b.intVal
  of TomlKind.Float:
    let fc = classify(a.floatVal)
    if fc != fcNormal:
      result = classify(b.floatVal) == fc
    else:
      result = (abs(a.floatVal - b.floatVal) < 1E-7)
  of TomlKind.Bool:
    result = a.boolVal == b.boolVal
  of TomlKind.DateTime:
    result = a.dateTime == b.dateTime
  of TomlKind.String:
    result = a.stringVal == b.stringVal
  of TomlKind.Array:
    result = a.arrayVal == b.arrayVal
  of TomlKind.Tables:
    if a.tablesVal.len != b.tablesVal.len:
      return false
    for i, val in a.tablesVal:
      if b.tablesVal[i] != val:
        return false
    return true
  of TomlKind.Table, TomlKind.InlineTable:
    result = a.tableVal == b.tableVal

method formatMsg*(err: ref TomlError, filename: string): string
                 {.gcsafe, raises: [].} =
  ## Formats `err` with the `filename` prefix.
  filename & err.msg

proc `$`*(p: TomlDateTime): string =
  ## Formats the present date, time, and zone components in TOML syntax.
  if p.date.isSome: result.add $p.date.get()
  if p.time.isSome: result.add $p.time.get()
  if p.zone.isSome: result.add $p.zone.get()

proc toUgly*(result: var string, p: TomlValueRef)
  ## Appends a compact debug representation of `p` to `result`.

proc toUgly*(result: var string, p: TomlTableRef) =
  ## Appends a compact debug representation of `p` to `result`.
  var comma = false
  result.add "{"
  for key, val in p:
    if comma: result.add ","
    else: comma = true
    result.add key
    result.add ":"
    result.toUgly val
  result.add "}"

proc toUgly(result: var string, p: TomlValueRef) =
  var comma = false
  case p.kind
  of TomlKind.String:
    result.add p.stringVal
  of TomlKind.Int:
    result.add $p.intVal
  of TomlKind.Float:
    result.add $p.floatVal
  of TomlKind.Bool:
    result.add $p.boolVal
  of TomlKind.Table, TomlKind.InlineTable:
    result.toUgly p.tableVal
  of TomlKind.Array:
    result.add "["
    for child in p.arrayVal:
      if comma: result.add ","
      else: comma = true
      result.toUgly child
    result.add "]"
  of TomlKind.DateTime:
    result.add $p.dateTime
  of TomlKind.Tables:
    result.add "[["
    for child in p.tablesVal:
      if comma: result.add ","
      else: comma = true
      result.toUgly child
    result.add "]]"

proc `$`*(p: TomlValueRef): string =
  ## Returns a compact debug representation of `p`.
  toUgly(result, p)

template toVMString*(x: openArray[byte]): string {.deprecated.} =
  var z = newString(x.len)
  for i, c in x: z[i] = char(c)
  z

template toVMString*(x: string): string {.deprecated.} =
  x

template memInputStream*(input: untyped): auto {.deprecated: "use unsafeMemoryInput".} =
  unsafeMemoryInput(input)
