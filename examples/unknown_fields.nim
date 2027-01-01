import toml_serialization

type Owner = object
  name: string
  age: int

const rawToml = """
name = "Tom Preston-Werner"
dob = 1979-05-27T07:32:00-08:00
age = 42
"""

# Unknown fields raise by default
try:
  discard Toml.decode(rawToml, Owner)
except TomlError as err:
  echo "rejected: ", err.msg

# TomlUnknownFields skips them efficiently, still validating the syntax
let owner = Toml.decode(rawToml, Owner, flags = {TomlUnknownFields})
echo owner.name

# TomlVoid skips one known field without storing it
type Partial = object
  name: string
  dob: TomlVoid
  age: int

let partial = Toml.decode(rawToml, Partial)
echo partial.name, " ", partial.age
