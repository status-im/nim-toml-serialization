import
  std/strutils,
  toml_serialization

type Banana = object
  color: string
  quantity: int

# A flavor with its own name, MIME type, and reader/writer hooks
createTomlFlavor StringyToml

proc writeValue*(w: var TomlWriter[StringyToml], value: SomeInteger) {.raises: [IOError].} =
  w.writeValue($value)

proc readValue*(r: var TomlReader[StringyToml], value: var SomeSignedInt) =
  try:
    value = type(value) parseBiggestInt readValue(r, string)
  except ValueError as err:
    r.raiseUnexpectedValue("an integer encoded as string: " & err.msg)

Banana.useDefaultSerializationIn StringyToml

let b = Banana(color: "yellow", quantity: 12)
let encoded = StringyToml.encode(b)
echo encoded
assert StringyToml.decode(encoded, Banana) == b

# The default flavor still writes integers as TOML integers
echo Toml.encode(b)
