import
  toml_serialization,
  toml_serialization/std/net,
  toml_serialization/std/uri

type Endpoint = object
  address: IpAddress
  port: Port
  location: Uri

const rawToml = """
address = "127.0.0.1"
port = 8005
location = "https://example.com/docs"
"""

let endpoint = Toml.decode(rawToml, Endpoint)
echo endpoint.address, ":", uint16 endpoint.port
echo endpoint.location
