import IxTraceLean
import IxTraceLean.Snapshot

open Lean System

private def fail (message : String) : IO α :=
  throw (IO.userError message)

private def parseModule (text : String) : Except String Name := do
  let parts := text.splitOn "."
  unless parts.all (fun part =>
    match part.toList with
    | [] => false
    | first :: rest => Lean.isIdFirst first && rest.all Lean.isIdRest) do
    throw s!"invalid dotted Lake module name '{text}'"
  return parts.foldl Name.str .anonymous

private def readModules (args : List String) : Except String (Array (String × Name)) := do
  match args with
  | "export" :: rest =>
    let modules ← go rest #[]
    if modules.isEmpty then throw "select at least one module with --module"
    return modules.qsort (fun lhs rhs => lhs.1 < rhs.1)
  | _ => throw "usage: ix-trace-lean export --module Proof [--module More]"
where
  go (args : List String) (modules : Array (String × Name)) :
      Except String (Array (String × Name)) := do
    match args with
    | [] => return modules
    | "--module" :: text :: rest =>
      let name ← parseModule text
      if modules.any (·.2 == name) then throw s!"module '{text}' was selected more than once"
      go rest (modules.push (text, name))
    | _ => throw "expected --module followed by a module name"

private def runLake (root sysroot : FilePath) (args : Array String) : IO String := do
  let lake := sysroot / "bin" / (if Platform.isWindows then "lake.exe" else "lake")
  IxTraceLean.Snapshot.run root lake.toString (#["--quiet", "--no-cache", "--rehash"] ++ args)
    #[("LEAN_PATH", none), ("LEAN_SRC_PATH", none), ("LAKE_ARTIFACT_CACHE", some "false"),
      ("LAKE_NO_CACHE", some "true"), ("LAKE_PKG_URL_MAP", none),
      ("LAKE_CACHE_DIR", some (root / ".lake" / "trace-cache").toString)]

private def queryPath (root sysroot : FilePath) (target : String) : IO FilePath := do
  let output ← runLake root sysroot #["-J", "query", target]
  let path ← match (Json.parse output >>= Json.getStr?) with
    | .ok path => pure (FilePath.mk path)
    | .error message => fail s!"Lake did not return a source or artifact path for '{target}': {message}"
  return ← IO.FS.realPath (if path.isAbsolute then path else root / path)

private def setLakeSearchPath (root sysroot : FilePath) : IO Unit := do
  let output ← runLake root sysroot #["env"]
  let [paths] := (output.splitOn "\n").filterMap (·.dropPrefix? "LEAN_PATH=") |
    fail "Lake did not report one Lean search path for the committed checkout"
  Lean.searchPathRef.set (SearchPath.parse paths.toString)

private def nameJson (name : Name) : Json :=
  .arr (name.components.toArray.map fun component =>
    match component with
    | .str _ value => Json.mkObj [("kind", toJson "string"), ("value", toJson value)]
    | .num _ value => Json.mkObj [("kind", toJson "number"), ("value", toJson (toString value))]
    | .anonymous => .null)

private def bindingJson (binding : IxTraceLean.Binding) : Json :=
  Json.mkObj <| [("theorem", nameJson binding.theoremName), ("criterion_id", toJson binding.criterionId)] ++
    binding.line.toList.map (fun line => ("line", toJson line))

private def exportModule (checkout : IxTraceLean.Snapshot.Checkout) (sysroot : FilePath)
    (entry : String × Name) : IO Json := do
  let (moduleLabel, moduleName) := entry
  let root := checkout.root
  let source ← queryPath root sysroot s!"+{moduleLabel}:lean"
  let path ← checkout.sourcePath source
  let artifact ← queryPath root sysroot s!"+{moduleLabel}:olean"
  unless root.components.isPrefixOf artifact.components do
    fail s!"Lake built '{moduleLabel}' outside the committed checkout"
  let resolvedArtifact ← IO.FS.realPath (← findOLean moduleName)
  unless artifact == resolvedArtifact do
    fail s!"the compiled module '{moduleLabel}' is shadowed on the Lean search path"
  let env ← importModules #[{ module := moduleName }] {}
  let bindings ← match IxTraceLean.bindingsForModule env moduleName with
    | .ok bindings => pure bindings
    | .error message => fail message
  let bindings := bindings.qsort fun a b =>
    if a.theoremName == b.theoremName then a.criterionId < b.criterionId
    else Name.quickLt a.theoremName b.theoremName
  return Json.mkObj [("module", toJson moduleLabel), ("path", toJson path),
    ("bindings", .arr (bindings.map bindingJson))]

private def exportBindings (modules : Array (String × Name)) : IO Unit := do
  unless Lean.versionString == "4.36.0" &&
      Lean.githash == "611c117bfaf7b7ae1cfcf246ce6fba31e8f509e9" do
    fail "ix-trace-lean requires the pinned Lean 4.36.0 release"
  let root ← IO.FS.realPath (← IO.currentDir)
  let sysroot ← Lean.findSysroot
  let result ← IxTraceLean.Snapshot.withCheckout root fun checkout => do
    let expected := s!"leanprover/lean4:v{Lean.versionString}"
    let declared ← IO.FS.readFile (checkout.root / "lean-toolchain")
    unless declared.trimAscii.toString == expected do
      fail s!"the committed lean-toolchain must declare '{expected}'"
    setLakeSearchPath checkout.root sysroot
    let exports ← modules.mapM (exportModule checkout sysroot)
    return Json.mkObj [
      ("schema", toJson "ix-trace-lean.bindings/v1"),
      ("revision", toJson checkout.revision),
      ("toolchain", Json.mkObj [("version", toJson Lean.versionString), ("commit", toJson Lean.githash)]),
      ("modules", .arr exports)]
  IO.println result.compress

def main (args : List String) : IO UInt32 := do
  try
    match readModules args with
    | .ok modules => exportBindings modules
    | .error message => fail message
    return 0
  catch error =>
    IO.eprintln error.toString
    return 1
