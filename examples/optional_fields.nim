import
  std/options,
  toml_serialization,
  toml_serialization/pkg/results

type Settings = object
  name: string
  nickname: Option[string]
  timeout: Opt[int]

let full = Toml.decode("""
name = "alpha"
nickname = "al"
timeout = 30
""", Settings)
echo full.nickname.get(), " ", full.timeout.get()

let minimal = Toml.decode("name = \"beta\"\n", Settings)
echo minimal.nickname.isNone, " ", minimal.timeout.isNone

# Absent optional fields are not written
echo Toml.encode(minimal)
