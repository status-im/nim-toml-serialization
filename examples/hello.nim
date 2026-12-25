import toml_serialization

type Server = object
  name: string
  port: int

const rawToml = """
name = "TOML Server"
port = 8005
"""

let server = Toml.decode(rawToml, Server)
echo server.name, " listening on port ", server.port
