import
  std/os,
  toml_serialization

type Server = object
  name: string
  port: int

let server = Toml.loadFile("examples/server.toml", Server)
echo server.name, ":", server.port

# Keyed loading reads one value out of the file
let port = Toml.loadFile("examples/server.toml", int, "port")
echo port

# Save back to disk; the output file is removed to keep the tree clean
let outFile = getTempDir() / "toml_book_server.toml"
Toml.saveFile(outFile, server)
assert Toml.loadFile(outFile, Server) == server
removeFile(outFile)
