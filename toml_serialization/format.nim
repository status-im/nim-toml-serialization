# toml-serialization
# Copyright (c) 2026 Status Research & Development GmbH
# Licensed under either of
#  * Apache License, version 2.0, ([LICENSE-APACHE](LICENSE-APACHE))
#  * MIT license ([LICENSE-MIT](LICENSE-MIT))
# at your option.
# This file may not be copied, modified, or distributed except according to
# those terms.

## TOML spec versions, flavor flags, and helpers for defining custom TOML flavors.

import
  std/typetraits,
  serialization/formats,
  ./desc,
  ./types,
  ./decoder

export
  formats,
  TomlSpecial,
  TomlNotTopLevel

type
  TomlVersion* = tuple[major: int, minor: int, patch: int]
    ## TOML specification version as `(major, minor, patch)`.

const
  TomlVersion_v100* = (1,0,0)
    ## Version tuple for a TOML v1.0.0 flavor configuration.
  TomlVersion_v110* = (1,1,0)
    ## Version tuple for a TOML v1.1.0 flavor configuration.
  Toml_v110_Flags* = {
    TomlInlineTableNewline,
    TomlInlineTableTrailingComma,
    TomlHexEscape,
    TomlHourMinute,
    TomlStrictComma,
  }
    ## Flags for the TOML v1.1.0 syntax extensions.

template flavorRuntimeFlags*(_: type Toml): set[TomlFlag] =
  ## Flags applied to every `Toml` reader and writer.
  Toml_v110_Flags
template flavorUsesAutomaticObjectSerialization*(_: type Toml): bool =
  ## Whether object and tuple hooks are generated automatically for `Toml`.
  true
template flavorUsesAutomaticPrimitivesSerialization*(_: type Toml): bool =
  ## Whether primitive hooks are generated automatically for `Toml`.
  true
template flavorAutoSerializationRead*(_: type Toml, _: distinct type): bool =
  ## Whether `Toml` automatically reads a primitive type.
  true
template flavorAutoSerializationWrite*(_: type Toml, _: distinct type): bool =
  ## Whether `Toml` automatically writes a primitive type.
  true
template flavorTomlVersion*(_: type Toml): TomlVersion =
  ## TOML spec version configured for `Toml`.
  TomlVersion_v110

template createTomlFlavor*(FlavorName: untyped,
                           mimeTypeValue = "application/toml",
                           automaticObjectSerialization = false,
                           automaticPrimitivesSerialization = true,
                           runtimeFlags: set[TomlFlag] = Toml_v110_Flags,
                           version: TomlVersion = TomlVersion_v110) {.dirty.} =
  ## Defines a new TOML flavor named `FlavorName`.
  ##
  ## `automaticObjectSerialization` and `automaticPrimitivesSerialization`
  ## control which hooks are generated automatically. `runtimeFlags` and
  ## `version` set defaults for readers and writers; versions at or above
  ## `TomlVersion_v110` always include `Toml_v110_Flags`. `mimeTypeValue` is
  ## returned by `mimeType`.

  createFlavor(Toml, FlavorName, mimeTypeValue)
  template flavorRuntimeFlags*(_: type FlavorName): set[TomlFlag] =
    when version >= TomlVersion_v110: runtimeFlags + Toml_v110_Flags
    else: runtimeFlags
  template flavorUsesAutomaticObjectSerialization*(_: type FlavorName): bool = automaticObjectSerialization
  template flavorUsesAutomaticPrimitivesSerialization*(_: type FlavorName): bool = automaticPrimitivesSerialization
  template flavorAutoSerializationRead*(_: type FlavorName, _: distinct type): bool = automaticPrimitivesSerialization
  template flavorAutoSerializationWrite*(_: type FlavorName, _: distinct type): bool = automaticPrimitivesSerialization
  template flavorTomlVersion*(_: type FlavorName): TomlVersion = version

template setAutoSerializationRead*(Flavor: type Toml, TargetType: distinct type) =
  ## Opts `TargetType` into automatic reading when `Flavor` has automatic
  ## primitive serialization disabled. Fails at compile time otherwise.
  mixin flavorUsesAutomaticPrimitivesSerialization
  when flavorUsesAutomaticPrimitivesSerialization(Flavor):
    const
      flavorName = typetraits.name(Flavor)
      typeName = typetraits.name(TargetType)
    {.error: flavorName & ": please set automaticPrimitivesSerialization to false".}
  template flavorAutoSerializationRead*(_: type Flavor, _: distinct type TargetType): bool = true

template setAutoSerializationWrite*(Flavor: type Toml, TargetType: distinct type) =
  ## Opts `TargetType` into automatic writing when `Flavor` has automatic
  ## primitive serialization disabled. Fails at compile time otherwise.
  mixin flavorUsesAutomaticPrimitivesSerialization
  when flavorUsesAutomaticPrimitivesSerialization(Flavor):
    const
      flavorName = typetraits.name(Flavor)
      typeName = typetraits.name(TargetType)
    {.error: flavorName & ": please set automaticPrimitivesSerialization to false".}
  template flavorAutoSerializationWrite*(_: type Flavor, _: distinct type TargetType): bool = true

template setAutoSerialization*(Flavor: type Toml, TargetType: distinct type) =
  ## Opts `TargetType` into automatic reading and writing for `Flavor`.
  setAutoSerializationRead(Flavor, TargetType)
  setAutoSerializationWrite(Flavor, TargetType)
