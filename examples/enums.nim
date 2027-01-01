import
  std/strutils,
  toml_serialization

type
  Level = enum
    Debug
    Info
    Warn

  Settings = object
    level: Level
    fallback: Level

# Accept both the string and the ordinal representation,
# and match strings case-insensitively
Level.configureTomlDeserialization(
  allowNumericRepr = true,
  stringNormalizer = toLowerAscii)

let settings = Toml.decode("""
level = "debug"
fallback = 2
""", Settings)
echo settings.level, " ", settings.fallback

# The writer emits the string representation by default
echo Toml.encode(settings)
