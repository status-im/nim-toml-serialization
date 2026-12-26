import toml_serialization

const rawToml = """
[server]
name = "TOML Server"
port = 8005
"""

# Extract a single value with a dotted key
let name = Toml.decode(rawToml, string, "server.name")
echo name

# Extract a whole table as an object
type Server = object
  name: string
  port: int

let server = Toml.decode(rawToml, Server, "server")
echo server.port

# Key matching modes
let upper = Toml.decode("[SeRveR]\nnAmE = \"Toml\"\n",
                        string, "server.name", TomlCaseInsensitive)
echo upper

let nimStyle = Toml.decode("[SeRveR]\nnAmE = \"Toml\"\n",
                           string, "Server.name", TomlCaseNim)
echo nimStyle
