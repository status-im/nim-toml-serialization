import toml_serialization

type
  Owner = object
    name: string
    dob: TomlDateTime
    cap: float64
    dobString: string
    dobToml: TomlValueRef

const rawToml = """
name = "Tom Preston-Werner"
dob = 1979-05-27T07:32:00-08:00
cap = -123.123
dobString = 1979-05-27T07:32:00-08:00
dobToml = 1979-05-27T07:32:00-08:00
"""

let owner = Toml.decode(rawToml, Owner)

# A structured date-time: date, time, and zone are optional parts
echo owner.dob.date.get().year    # 1979
echo owner.dob.time.get().hour    # 7
echo owner.dob.zone.get().hourShift

# Any TOML value can also be read as its raw text
echo owner.dobString

# Or kept dynamic as a TomlValueRef
echo owner.dobToml.kind           # DateTime
echo owner.dobToml.dateTime.date.get().day
