import toml_serialization

type
  Owner = object
    name: string
    dob: TomlDateTime

  Database = object
    server: string
    ports: array[3, int]
    enabled: bool

  Config = object
    title: string
    owner: Owner
    database: Database
    hosts: seq[string]

const rawToml = """
title = "TOML Example"

[owner]
name = "Tom Preston-Werner"
dob = 1979-05-27T07:32:00-08:00

[database]
server = "192.168.1.1"
ports = [8001, 8002, 8003]
enabled = true

hosts = ["alpha", "omega"]
"""

let config = Toml.decode(rawToml, Config)
echo config.title
echo config.owner.name, " born ", config.owner.dob.date.get().year
echo config.database.server, " ports ", config.database.ports
echo "hosts: ", config.hosts
