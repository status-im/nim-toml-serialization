import toml_serialization

type
  Database = object
    server: string
    ports: seq[int]
    enabled: bool

  Config = object
    title: string
    database: Database

let config = Config(
  title: "TOML Example",
  database: Database(
    server: "192.168.1.1",
    ports: @[8001, 8002, 8003],
    enabled: true))

let text = Toml.encode(config)
echo text

# Round trip: decoding the output reproduces the value
assert Toml.decode(text, Config) == config
