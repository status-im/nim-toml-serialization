import toml_serialization

type Config = object
  name: string
  port: int

# Decoding works at compile time, so constants can be initialized
# straight from TOML text or from a file via staticRead
const
  rawToml = "name = \"TOML Server\"\nport = 8005\n"
  config = Toml.decode(rawToml, Config)
  port = Toml.decode(rawToml, int, "port")

static:
  echo config.name
  echo port

echo config.port
