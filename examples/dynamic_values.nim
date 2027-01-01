import
  std/tables,
  toml_serialization,
  toml_serialization/value_ops

const rawToml = """
title = "TOML Example"

[owner]
name = "Tom Preston-Werner"

[database]
ports = [8001, 8002, 8003]
enabled = true

[[products]]
name = "Hammer"
sku = 738594937

[[products]]
name = "Nail"
sku = 284758393
"""

let doc = Toml.decode(rawToml, TomlValueRef)

# Typed access: the final argument is the Nim type to return
echo doc["title", string]
echo doc["owner"]["name", string]
echo doc["database"]["ports"][1, int]

# Untyped access returns a TomlValueRef; read the field matching its kind
echo doc["products"].tablesVal[0]["name"].stringVal


# Safe traversal: `{}` returns nil for missing keys
echo doc{"database", "missing"} == nil
echo doc{"nope", "name"} == nil

# Tables can be modified and encoded back to full TOML
doc["database"]["enabled"] = TomlValueRef(kind: TomlKind.Bool, boolVal: false)
echo Toml.encode(doc)
