import toml_serialization

type
  Fat = object
    number: int
    boolean: bool
    strVal: string
    arrayVal: array[2, string]

  Text = object
    one: Fat
    two: Fat
    three: Fat
    four: Fat

proc readValue*(r: var TomlReader, value: var Fat) {.raises: [IOError, SerializationError].} =
  case r.tokKind
  of TomlTokKind.NumberOrDate:
    value.number = r.parseInt(int)
  of TomlTokKind.Bool:
    value.boolean = r.parseBool()
  of TomlTokKind.String:
    value.strVal = r.parseAsString()
  of TomlTokKind.Array:
    r.parseList(i):
      value.arrayVal[i] = r.parseAsString()
  of TomlTokKind.Table:
    r.raiseUnexpectedValue("a table is not supported here")

const rawToml = """
one = 127
two = true
three = "hello toml"
four = ["toml", "test"]
"""

let x = Toml.decode(rawToml, Text)
echo x.one.number
echo x.two.boolean
echo x.three.strVal
echo x.four.arrayVal
