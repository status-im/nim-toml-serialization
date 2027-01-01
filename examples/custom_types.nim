import
  std/tables,
  toml_serialization

type
  Port = distinct int

  HoldArray = object
    data: array[3, int]

  WelderFlag = enum
    TIG
    MIG
    MMA

  Welder = object
    flags: set[WelderFlag]

  Config = object
    port: Port
    limits: Table[string, int]
    readings: HoldArray
    welder: Welder

proc writeValue*(w: var TomlWriter, value: Port) {.raises: [IOError].} =
  w.writeValue(int value)

proc readValue*(r: var TomlReader, value: var Port) {.raises: [IOError, SerializationError].} =
  let n = r.parseInt(int)
  if n notin 1 .. 65535:
    r.raiseUnexpectedValue("a port number in 1..65535")
  value = Port(n)

proc readValue*(r: var TomlReader, value: var Table[string, int]) =
  r.parseTable(key):
    value[key] = r.parseInt(int)

proc readValue*(r: var TomlReader, value: var HoldArray) =
  r.parseList(i):
    value.data[i] = r.parseInt(int)

proc readValue*(r: var TomlReader, value: var Welder) =
  r.parseList:
    value.flags.incl r.parseEnum(WelderFlag)

const rawToml = """
port = 8005
limits = { cpu = 4, memory = 512 }
readings = [10, 20, 30]
welder = ["TIG", "MMA"]
"""

let config = Toml.decode(rawToml, Config)
echo int config.port
echo config.limits["memory"]
echo config.readings.data
echo config.welder.flags
