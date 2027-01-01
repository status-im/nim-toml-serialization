import
  stint,
  toml_serialization,
  toml_serialization/lexer

proc readValue*(r: var TomlReader, value: var UInt256) =
  try:
    var z: string
    let (sign, base) = r.parseNumber(z)

    if sign == Sign.Neg:
      raiseTomlErr(r.lex, errNegateUint)

    case base
    of base10: value = parse(z, UInt256, 10)
    of base16: value = parse(z, UInt256, 16)
    of base8:  value = parse(z, UInt256, 8)
    of base2:  value = parse(z, UInt256, 2)
  except ValueError as ex:
    raiseUnexpectedValue(r.lex, ex.msg)

let z = Toml.decode("bignum = 1234567890_1234567890", UInt256, "bignum")
echo z
assert $z == "12345678901234567890"
