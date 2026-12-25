import os, strutils
mode = ScriptMode.Verbose

packageName   = "toml_serialization"
version       = "0.3.0"
author        = "Status Research & Development GmbH"
description   = "Flexible TOML serialization [not] relying on run-time type information"
license       = "Apache License 2.0"
skipDirs      = @["tests", "assets", "docs", "examples", "htmldocs"]

requires "nim >= 2.2.14",
         "faststreams >= 0.5.0",
         "serialization >= 0.5.3",
         "stew"

let nimc = getEnv("NIMC", "nim") # Which nim compiler to use
let lang = getEnv("NIMLANG", "c") # Which backend (c/cpp/js)
let flags = getEnv("NIMFLAGS", "") # Extra flags for the compiler
let verbose = getEnv("V", "") notin ["", "0"]
let platform = getEnv("PLATFORM", "")

let cfg =
  " --styleCheck:usages --styleCheck:error" &
  (if verbose: "" else: " --verbosity:0") &
  " --outdir:build --nimcache:build/nimcache -f"

proc build(args, path: string) =
  exec nimc & " " & lang & " " & cfg & " " & flags & " " & args & " " & path

proc run(args, path: string) =
  build args & " --mm:refc -r", path
  build args & " --mm:orc -r", path

task test, "Run all tests":
  for threads in ["--threads:off", "--threads:on"]:
    run threads & " -d:release ", "tests/test_all"

task examples, "Compile the book examples":
  for path in listFiles(thisDir() / "examples"):
    if path.endsWith(".nim"):
      exec nimc & " " & lang & cfg & " " & flags &
        " --outdir:build/examples " & quoteShell(path)

task apidocs, "Generate the API docs":
  exec nimc & " doc --outdir:htmldocs/api --project toml_serialization.nim"
  exec nimc & " doc --index:on --outdir:htmldocs/api/toml_serialization toml_serialization/value_ops.nim"
  exec nimc & " doc --index:on --outdir:htmldocs/api/toml_serialization/std toml_serialization/std/net.nim"
  exec nimc & " doc --index:on --outdir:htmldocs/api/toml_serialization/std toml_serialization/std/uri.nim"

task bookIndex, "Generate the book index":
  exec nimc & " book --index:only docs"

task book, "Generate the book":
  exec nimc & " book docs"
  # Nim book leaves generated API sidebar targets relative to the book root.
  proc fixApiLinks(dir: string) =
    for path in listFiles(dir):
      if path.endsWith(".html"):
        let apiPath = relativePath("htmldocs/api", parentDir(path)).replace('\\', '/')
        writeFile(path, readFile(path).replace("href=\"api/", "href=\"" & apiPath & "/"))
    for child in listDirs(dir):
      if child != "htmldocs" / "api":
        fixApiLinks(child)
  fixApiLinks("htmldocs")
  cpFile("htmldocs/intro.html", "htmldocs/index.html")
  cpFile("LICENSE-APACHEv2", "htmldocs/LICENSE-APACHEv2")
  cpFile("LICENSE-MIT", "htmldocs/LICENSE-MIT")

task docs, "Generate the documentation":
  if dirExists("htmldocs"):
    rmDir "htmldocs"
  exec "nimble apidocs"
  exec "nimble bookIndex"
  exec "nimble book"

task test_asan, "Run all tests with ASAN":
  if platform != "x86":
    # https://clang.llvm.org/docs/AddressSanitizer.html
    putEnv("ASAN_OPTIONS", "detect_leaks=0:detect_stack_use_after_return=1")
    # https://clang.llvm.org/docs/UndefinedBehaviorSanitizer.html
    putEnv("UBSAN_OPTIONS", "print_stacktrace=1")
    let asanArgs =
      " --mm:orc -d:useMalloc --cc:clang --debugger:native" &
      " --passC:-fsanitize=address,undefined" &
      " --passL:-fsanitize=address,undefined" &
      " --passC:-fno-sanitize-recover=undefined" &
      " --passC:-fno-sanitize-merge" &
      " --passC:-fno-omit-frame-pointer"
    for threads in ["--threads:off", "--threads:on"]:
      build threads & " -d:release" & asanArgs & " -r", "tests/test_all"
