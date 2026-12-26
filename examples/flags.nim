import toml_serialization

type Server = object
  ip: string
  port: int
  name: string

const rawToml = """
server = {
  ip = "127.0.0.1",
  port = 8005,
  name = "TOML Server"
}
"""

# The default Toml flavor enables the TOML v1.1.0 syntax extensions,
# where newlines inside inline tables are allowed
let server = Toml.decode(rawToml, Server, "server")
echo server.name

# Toml_v100 disables the v1.1.0 extensions; opt in to one explicitly
let strict = Toml_v100.decode(rawToml, Server, "server", flags = {TomlInlineTableNewline})
echo strict.port

# The same flag makes the writer break inline tables across lines
type
  Wrapper = object
    inner: Server
  Top = object
    sub: Wrapper

let top = Top(sub: Wrapper(inner: server))
echo Toml_v100.encode(top, flags = {TomlInlineTableNewline})
