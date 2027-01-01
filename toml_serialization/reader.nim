# toml-serialization
# Copyright (c) 2020-2026 Status Research & Development GmbH
# Licensed and distributed under either of
#   * MIT license: [LICENSE-MIT](LICENSE-MIT) or http://opensource.org/licenses/MIT
#   * Apache License, Version 2.0, ([LICENSE-APACHE](LICENSE-APACHE) or http://www.apache.org/licenses/LICENSE-2.0)
# at your option. This file may not be copied, modified, or distributed except according to those terms.

## Streaming TOML reader, type-directed decoding hooks, and parse helpers for
## custom `readValue` implementations.

{.push raises: [], gcsafe.}

import
  std/[enumutils, tables, strutils, typetraits, options],
  stew/[enums, objects],
  faststreams/inputs,
  serialization/[object_serialization, errors],
  ./private/[utils, array_reader],
  ./types,
  ./lexer,
  ./desc,
  ./format

export
  errors, TomlReaderError, TomlFieldReadingError, desc,
  format

type
  TomlReader*[Flavor = Toml] = object
    ## Reads TOML tokens from a stream and decodes them into Nim values.
    lex*: TomlLexer
    state: CodecState
    tomlCase: TomlCase

  GenericTomlReaderError* = object of TomlReaderError
    ## Reader error carrying the field being decoded and the underlying exception.
    deserializedField*: string ## Name of the field whose decoding failed.
    innerException*: ref CatchableError ## Original error raised while decoding.

proc assignLineNumber*(ex: ref TomlReaderError, r: TomlReader) =
  ## Copies the current source line and column from `r` into `ex`.
  ex.line = r.lex.line
  ex.col = r.lex.col

proc handleReadException*(r: TomlReader,
                          Record: type,
                          fieldName: string,
                          field: auto,
                          err: ref CatchableError) {.raises: [TomlError].} =
  ## Wraps `err` as a `GenericTomlReaderError` carrying `fieldName` and the
  ## current source location.
  var ex = new GenericTomlReaderError
  ex.assignLineNumber(r)
  ex.deserializedField = fieldName
  ex.innerException = err
  raise ex

template raiseUnexpectedValue*(r: TomlReader, msg: string) =
  ## Raises a `TomlError` reporting `msg` at the reader's current position.
  raiseUnexpectedValue(r.lex, msg)

proc init*(T: type TomlReader,
           stream: InputStream,
           tomlCase: TomlCase,
           flags: TomlFlags = {}): T =
  ## Creates a reader for `stream` that matches keys with `tomlCase` and adds
  ## `flags` to the flavor's default flags.
  mixin flavorRuntimeFlags

  type
    Flavor = T.Flavor

  T(lex: TomlLexer.init(
      stream,
      flags + flavorRuntimeFlags(Flavor)
    ),
    state: TopLevel,
    tomlCase: tomlCase)

proc init*(T: type TomlReader,
           stream: InputStream,
           flags: TomlFlags = {}): T =
  ## Creates a reader for `stream` with case-sensitive key matching and the
  ## given `flags`.
  T.init(stream, TomlCaseSensitive, flags)

proc moveToKey*(r: var TomlReader, key: string, tomlCase: TomlCase) {.raises: [IOError, TomlError].} =
  ## Moves the reader to the value at dotted `key`, matching key segments with
  ## `tomlCase`.
  if key.len > 0:
    r.state = r.lex.parseToml(key, tomlCase)

const
  signedDigits = strutils.Digits + {'+', '-'}

template eatChar() =
  discard next(r.lex)

template expectChar(c: char, skip = skipLf) =
  if nonws(r.lex, skip) != c:
    raiseExpectChar(r.lex, c)
  eatChar

template expectChars(c: set[char], err: untyped, skip = skipLf) =
  if nonws(r.lex, skipLf) notin c:
    raiseTomlErr(r.lex, err)

template expectChars(c: set[char], skip = skipLf) =
  let next = nonws(r.lex, skipLf)
  if next notin c:
    raiseIllegalChar(r.lex, next)

proc scanInt[T](r: var TomlReader, value: var T) {.raises: [IOError, TomlError].} =
  var x: uint64
  let (sign, _) = scanInt(r.lex, x)
  if sign == Neg:
    when value is SomeUnsignedInt:
      raiseTomlErr(r.lex, errNegateUint)
    else:
      value = toSigned[T](r.lex, x)
  else:
    value = T(x)

proc parseStringEnum(
    r: var TomlReader, T: type enum, next: char,
    stringNormalizer: static[proc(s: string): string]): T {.raises: [IOError, TomlError].} =
  eatChar
  var s: string
  case next
  of '\"':
    if scanString(r.lex, s, StringType.Basic):
      raiseTomlErr(r.lex, errMLStringEnum)
  of '\'':
    if scanString(r.lex, s, StringType.Literal):
      raiseTomlErr(r.lex, errMLStringEnum)
  else:
    raiseIllegalChar(r.lex, next)
  try:
    result = genEnumCaseStmt(
      T, s,
      default = nil, ord(T.low), ord(T.high), stringNormalizer)
  except ValueError:
    const typeName = typetraits.name(T)
    raiseUnexpectedValue(r.lex, typeName)

func strictNormalize(s: string): string =  # Match enum value exactly
  s

proc parseEnum*(
    r: var TomlReader, T: type enum, allowNumericRepr: static[bool] = false,
    stringNormalizer: static[proc(s: string): string] = strictNormalize): T {.raises: [IOError, TomlError].} =
  ## Parses an enum value from a quoted string. With `allowNumericRepr`, numeric
  ## enums also accept integers; `stringNormalizer` transforms quoted names
  ## before lookup.
  var next = nonws(r.lex, skipLf)
  case next
  of '\"', '\'':
    result = r.parseStringEnum(T, next, stringNormalizer)
  of signedDigits:
    when allowNumericRepr:
      const style = T.enumStyle
      case style
      of EnumStyle.Numeric:
        var n: uint64
        r.scanInt(n)
        if not result.checkedEnumAssign(n):
          const typeName = typetraits.name(T)
          raiseUnexpectedValue(r.lex, typeName)
      of EnumStyle.AssociatedStrings:
        raiseIllegalChar(r.lex, next)
    else:
      raiseIllegalChar(r.lex, next)
  else:
    raiseIllegalChar(r.lex, next)

proc parseValue*(r: var TomlReader): TomlValueRef {.raises: [IOError, TomlError].} =
  ## Parses one TOML value into a dynamic `TomlValueRef`; at top level it parses
  ## a whole TOML document.
  try:
    if r.state == TopLevel:
      result = parseToml(r.lex)
    else:
      parseValue(r.lex, result)
  except ValueError:
    const typeName = typetraits.name(type result)
    raiseUnexpectedValue(r.lex, typeName)

template parseInlineTable(r: var TomlReader, key: untyped, body: untyped) =
  parseInlineTableImpl(r.lex):
    # initial action
    let prevState = r.state
    expectChar('{')
  do: discard # closing action
  do: discard # comma action
  do:
    # key action
    key.setLen(0)
    scanKey(r.lex, key)
  do:
    # value action
    r.state = ExpectValue
    body
    r.state = prevState

template parseRecord(r: var TomlReader, key: untyped, body: untyped) =
  let prevState = r.state
  while true:
    var next = nonws(r.lex, skipLf)
    case next
    of '[', EOF:
      break
    of '#', '.', ']', '=':
      raiseIllegalChar(r.lex, next)
    else:
      key.setLen(0)
      scanKey(r.lex, key)
      expectChar('=')
      r.state = ExpectValue
      body
      r.state = prevState

template parseTable*(r: var TomlReader, key: untyped, body: untyped) =
  var `key` {.inject.}: string
  if r.state == ExpectValue:
    parseInlineTable(r, `key`, body)
  else:
    parseRecord(r, `key`, body)

template parseList*(r: var TomlReader, body: untyped) =
  parseArrayImpl(r.lex, idx):
    # initial action
    expectChar('[')
  do: discard # closing action
  do: discard # comma action
  do: body    # value action

template parseList*(r: var TomlReader, idx, body: untyped) =
  parseArrayImpl(r.lex, idx):
    # initial action
    expectChar('[')
  do: discard # closing action
  do: discard # comma action
  do: body    # value action

proc skipTableBody(r: var TomlReader) {.raises: [IOError, TomlError].} =
  var skipValue: TomlVoid
  r.parseTable(key):
    discard key
    parseValue(r.lex, skipValue)

proc readValue*[T](r: var TomlReader, value: var T, numRead: int)
                  {.raises: [SerializationError, IOError].} =
  ## Reads the next array element into `value[numRead]`, growing a `seq` as needed.
  mixin readValue

  when T is seq:
    value.setLen(numRead + 1)
    readValue(r, value[numRead])
  elif T is array:
    readValue(r, value[numRead])
  elif T is Option:
    if value.isNone:
      value = some default(typeof(value.get))
    readValue(r, value.get, numRead)
  else:
    const typeName = typetraits.name(T)
    {.error: "Failed to convert from TOML an unsupported type: " & typeName.}

proc decodeRecord[T](r: var TomlReader, value: var T) {.raises: [IOError, SerializationError].} =
  mixin readValue

  const
    totalFields = T.totalSerializedFields

  when  totalFields > 0:
    const
      fields = T.fieldReadersTable(TomlReader)
      arrayFields = T.totalArrayFields

    when arrayFields > 0:
      const arrayReaders = T.arrayReadersTable(TomlReader)
      var numRead: array[arrayReaders.len, int]

    var
      expectedFieldPos = 0
      fieldsDone = 0
      fieldName = newStringOfCap(defaultStringCapacity)
      next: char
      prevState = r.state
      line = r.lex.line

    while true:
      fieldName.setLen(0)
      next = nonws(r.lex, skipLf)
      case next
      of '[':
        case r.state
        of TopLevel:
          r.state = InsideRecord
        of InsideRecord, ArrayOfTable:
          r.state = prevState
          break
        else:
          raiseIllegalChar(r.lex, next)
        eatChar
        let bracket = scanTableName(r.lex, fieldName)

        when arrayFields > 0:
          if bracket == BracketType.double:
            r.state = ArrayOfTable
        else:
          if bracket == BracketType.double:
            raiseTomlErr(r.lex, errDoubleBracket)

      of '=': raiseTomlErr(r.lex, errKeyNameMissing)
      of '#', '.', ']':
        raiseIllegalChar(r.lex, next)
      of EOF:
        break
      else:
        # Everything else marks the presence of a key
        if r.state notin {TopLevel, InsideRecord, ArrayOfTable}:
          raiseIllegalChar(r.lex, next)
        r.state = ExpectValue
        scanKey(r.lex, fieldName)
        expectChar('=')

      when arrayFields > 0:
        if r.state == ArrayOfTable:
          let reader = findArrayReader(arrayReaders, fieldName, r.tomlCase)
          if reader != BadArrayReader:
            reader.readArray(arrayReaders, numRead, value, r)
          elif TomlUnknownFields in r.lex.flags:
            r.skipTableBody
          else:
            const typeName = typetraits.name(T)
            raiseUnexpectedField(r.lex, fieldName, typeName)
          r.state = prevState
          continue

      when value is tuple:
        var reader = fields[expectedFieldPos].reader
        expectedFieldPos += 1
      else:
        var reader = findFieldReader(fields,
                      fieldName, expectedFieldPos, r.tomlCase)

      if reader != nil:
        try:
          reader(value, r)
        except TomlError as err:
          raise (ref TomlFieldReadingError)(field: fieldName, error: err)
        checkEol(r.lex, line)
        r.state = prevState
        inc fieldsDone
      elif TomlUnknownFields in r.lex.flags:
        # efficient skip, it doesn't produce any tokens
        var skipValue: TomlVoid
        parseValue(r.lex, skipValue)
        checkEol(r.lex, line)
        r.state = prevState
      else:
        const typeName = typetraits.name(T)
        raiseUnexpectedField(r.lex, fieldName, typeName)

      if fieldsDone >= totalFields:
        break

proc decodeInlineTable[T](r: var TomlReader, value: var T) {.raises: [IOError, SerializationError].} =
  mixin readValue

  const totalFields = T.totalSerializedFields
  when  totalFields > 0:
    parseInlineTableImpl(r.lex):
      # initial action
      const fields = T.fieldReadersTable(TomlReader)
      var
        expectedFieldPos = 0
        fieldName = newStringOfCap(defaultStringCapacity)
      expectChar('{', skipNoLf)
    do: discard # closing action
    do: discard # comma action
    do:
      # key action
      fieldName.setLen(0)
      scanKey(r.lex, fieldName)
    do:
      # value action
      when value is tuple:
        var reader = fields[expectedFieldPos].reader
        expectedFieldPos += 1
      else:
        var reader = findFieldReader(fields,
                      fieldName, expectedFieldPos, r.tomlCase)

      if reader != nil:
        reader(value, r)
      elif TomlUnknownFields in r.lex.flags:
        # efficient skip, it doesn't produce any tokens
        var skipValue: TomlVoid
        parseValue(r.lex, skipValue)
      else:
        const typeName = typetraits.name(T)
        raiseUnexpectedField(r.lex, fieldName, typeName)

template readRecordValue*[T](r: var TomlReader, value: var T) =
  ## Decodes a table into `value`, using inline-table syntax when a value is expected.
  if r.state == ExpectValue:
    r.decodeInlineTable(value)
  else:
    r.decodeRecord(value)

template readValueObjectOrTuple(Flavor, r, value) =
  mixin flavorUsesAutomaticObjectSerialization

  const isAutomatic =
    flavorUsesAutomaticObjectSerialization(Flavor)

  when not isAutomatic:
    const
      flavor =
        "TomlReader[" & typetraits.name(typeof(r).Flavor) & "], " &
        typetraits.name(T)
    {.error:
      "Missing TOML serialization import or implementation for readValue(" &
      flavor & ")".}

  readRecordValue(r, value)

proc skipValue*(r: var TomlReader) {.raises: [IOError, TomlError].} =
  ## Parses and discards the next TOML value.
  var val: TomlVoid
  parseValue(r.lex, val)

template checkAutoSerialization(Flavor: type, TypeClass: distinct type, value: typed, body: typed) =
  mixin flavorUsesAutomaticPrimitivesSerialization, flavorAutoSerializationRead

  const
    autoSer = flavorUsesAutomaticPrimitivesSerialization(Flavor) or
              flavorAutoSerializationRead(Flavor, TypeClass) or
              flavorAutoSerializationRead(Flavor, typeof(value))

  when not autoSer:
    const
      typeName = typetraits.name(T)
      flavorName = typetraits.name(Flavor)
    {.error: flavorName & ": Please enable automatic serialization to read: " & typeName.}
  else:
    body

proc readValue*[T](r: var TomlReader, value: var T)
                  {.raises: [SerializationError, IOError].} =
  ## Reads one TOML value into `value`, dispatching on its Nim type. Override
  ## this hook for custom types; use `decode` to decode whole documents.
  mixin readValue

  type
    Flavor = TomlReader.Flavor

  when value is Option:
    checkAutoSerialization(Flavor, typeof(value), value):
      # `readValue` from nim-serialization will suppress
      # compiler error when the underlying type
      # has `requiresInit` pragma.
      value = some(r.readValue(baseType(Toml, T)))

  elif value is TomlValueRef:
    checkAutoSerialization(Flavor, TomlValueRef, value):
      value = r.parseValue

  elif value is string:
    checkAutoSerialization(Flavor, string, value):
      # every value can be deserialized as string
      parseValue(r.lex, value)

  elif value is TomlVoid:
    checkAutoSerialization(Flavor, TomlVoid, value):
      r.skipValue()

  elif value is TomlTime:
    checkAutoSerialization(Flavor, TomlTime, value):
      expectChars(strutils.Digits, errInvalidDateTime)
      scanTime(r.lex, value)

  elif value is TomlDate:
    checkAutoSerialization(Flavor, TomlDate, value):
      expectChars(strutils.Digits, errInvalidDateTime)
      scanDate(r.lex, value)

  elif value is TomlDateTime:
    checkAutoSerialization(Flavor, TomlDateTime, value):
      expectChars(strutils.Digits, errInvalidDateTime)
      scanDateTime(r.lex, value)

  elif value is SomeInteger:
    checkAutoSerialization(Flavor, SomeInteger, value):
      expectChars(signedDigits)
      r.scanInt(value)

  elif value is SomeFloat:
    checkAutoSerialization(Flavor, SomeFloat, value):
      expectChars(signedDigits)
      discard scanFloat(r.lex, value)

  elif value is bool:
    checkAutoSerialization(Flavor, bool, value):
      value = scanBool(r.lex)

  elif value is enum:
    checkAutoSerialization(Flavor, typeof(value), value):
      value = r.parseEnum(T)

  elif value is seq:
    checkAutoSerialization(Flavor, typeof(value), value):
      r.parseList:
        let lastPos = value.len
        value.setLen(lastPos + 1)
        readValue(r, value[lastPos])

  elif value is array:
    checkAutoSerialization(Flavor, typeof(value), value):
      type IDX = typeof low(value)
      r.parseList(idx):
        let i = IDX(idx + low(value).int)
        if i <= high(value):
          readValue(r, value[i])

  elif value is (object or tuple):
    readValueObjectOrTuple(Flavor, r, value)

  else:
    const
      typeName = typetraits.name(T)
      flavorName = typetraits.name(Flavor)
    {.error: flavorName & ": Failed to convert from TOML an unsupported type: " &
      typeName.}

proc readTableArray*(r: var TomlReader, T: type, key: string, tomlCase: TomlCase): T
                        {.raises: [SerializationError, IOError].} =
  ## Reads the array of tables named by dotted `key` into `T`, matching key
  ## segments with `tomlCase`. Raises `TomlError` when the key is missing or
  ## is not written with `[[...]]`.
  mixin readValue

  var
    next: char
    names: seq[string]
    keyList = parseKey(key, tomlCase)
    found = false

  when T is array:
    var i = 0

  while true:
    next = nonws(r.lex, skipLf)
    case next
    of '[':
      eatChar
      names.setLen(0)
      let bracket = scanTableName(r.lex, names)
      if not compare(keyList, names, tomlCase):
        continue

      if bracket == BracketType.single:
        raiseTomlErr(r.lex, errExpectDoubleBracket)

      found = true
      r.state = InsideRecord
      when T is array:
        if i < result.len:
          r.readValue(result[i])
          inc i
        else:
          break
      else:
        let lastPos = result.len
        result.setLen(lastPos + 1)
        r.readValue(result[lastPos])

    of '=':
      raiseTomlErr(r.lex, errKeyNameMissing)
    of '#', '.', ']':
      raiseIllegalChar(r.lex, next)
    of EOF:
      break
    else:
      # Everything else marks the presence of a "key = value" pattern
      if parseKeyValue(r.lex, names, keyList, tomlCase):
        raiseTomlErr(r.lex, errExpectDoubleBracket)

  if not found:
    raiseKeyNotFound(r.lex, key)

# these are helpers functions

proc parseNumber*(r: var TomlReader, value: var string): (Sign, NumberBase) {.raises: [IOError, TomlError].} =
  ## Parses a TOML integer token, stores its digits in `value`, and returns its
  ## sign and base.
  expectChars(signedDigits)
  scanInt(r.lex, value)

proc parseInt*(r: var TomlReader, T: type SomeInteger): T {.raises: [IOError, TomlError].} =
  ## Parses a TOML integer into `T`. Raises `TomlError` on overflow or when a
  ## negative value is read into an unsigned type.
  expectChars(signedDigits)
  r.scanInt(result)

proc parseDateTime*(r: var TomlReader): TomlDateTime {.raises: [IOError, TomlError].} =
  ## Parses a TOML date-time, date, or time token into `TomlDateTime`.
  expectChars(strutils.Digits, errInvalidDateTime)
  scanDateTime(r.lex, result)

proc parseTime*(r: var TomlReader): TomlTime {.raises: [IOError, TomlError].} =
  ## Parses a TOML local time token into `TomlTime`.
  expectChars(strutils.Digits, errInvalidDateTime)
  scanTime(r.lex, result)

proc parseDate*(r: var TomlReader): TomlDate {.raises: [IOError, TomlError].} =
  ## Parses a TOML local date token into `TomlDate`.
  expectChars(strutils.Digits, errInvalidDateTime)
  scanDate(r.lex, result)

proc parseString*(r: var TomlReader, value: var string): (bool, bool) {.raises: [IOError, TomlError].} =
  ## Parses a quoted TOML string into `value` and returns
  ## `(isMultiline, isLiteral)`.
  var next = nonws(r.lex, skipLf)
  if next == '\"':
    eatChar
    let ml = scanString(r.lex, value, StringType.Basic)
    return (ml, false)
  elif next == '\'':
    eatChar
    let ml = scanString(r.lex, value, StringType.Literal)
    return (ml, true)
  else:
    raiseIllegalChar(r.lex, next)

proc parseAsString*(r: var TomlReader): string {.raises: [IOError, TomlError].} =
  ## Parses any TOML value and returns its raw text, including mixed arrays and
  ## inline tables.
  parseValue(r.lex, result)

proc parseFloat*(r: var TomlReader, value: var string): Sign {.raises: [IOError, TomlError].} =
  ## Parses a TOML float token, stores its text in `value`, and returns its sign.
  expectChars(signedDigits)
  scanFloat(r.lex, value)

proc parseBool*(r: var TomlReader): bool {.raises: [IOError, TomlError].} =
  ## Parses a TOML boolean.
  scanBool(r.lex)

template configureTomlDeserialization*(
    T: type[enum], allowNumericRepr: static[bool] = false,
    stringNormalizer: static[proc(s: string): string] = strictNormalize) =
  ## Generates a `readValue` hook for enum `T` backed by `parseEnum`.
  proc readValue*(r: var TomlReader, value: var T) {.
      raises: [IOError, SerializationError].} =
    static: doAssert not allowNumericRepr or enumStyle(T) == EnumStyle.Numeric
    value = r.parseEnum(T, allowNumericRepr, stringNormalizer)

proc tokKind*(r: var TomlReader): TomlTokKind {.raises: [IOError, TomlError].} =
  ## Returns the category of the next TOML token.
  let next = r.lex.nonws(skipNoLf)
  case next
  of strutils.Digits, '+', '-', 'i', 'n':
    return TomlTokKind.NumberOrDate
  of 't', 'f':
    return TomlTokKind.Bool
  of '\"', '\'':
    return TomlTokKind.String
  of '[':
    return TomlTokKind.Array
  of '{':
    return TomlTokKind.Table
  else:
    raiseIllegalChar(r.lex, next)
