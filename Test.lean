import Lean

open Lean System

private def fail (message : String) : IO α :=
  throw (IO.userError message)

private def expect (condition : Bool) (message : String) : IO Unit :=
  unless condition do fail message

private def checked (result : Except String α) : IO α :=
  match result with
  | .ok value => pure value
  | .error message => fail message

private def run (root : FilePath) (cmd : String) (args : Array String) : IO IO.Process.Output :=
  IO.Process.output {cmd, args, cwd := some root}

private def success (root : FilePath) (cmd : String) (args : Array String) : IO String := do
  let result ← run root cmd args
  expect (result.exitCode == 0)
    s!"{cmd} failed: {String.intercalate " " args.toList}\n{result.stderr}{result.stdout}"
  return result.stdout

private def hasText (text part : String) : Bool :=
  (text.splitOn part).length > 1

private def refusal (root : FilePath) (lake : String) (args : Array String)
    (reason : String) : IO Unit := do
  let result ← run root lake args
  expect (result.exitCode != 0 && hasText (result.stderr ++ result.stdout) reason)
    s!"expected refusal containing '{reason}', got:\n{result.stderr}{result.stdout}"
  expect (!(Json.parse result.stdout.trimAscii.toString).isOk)
    "a refused export emitted a manifest"

private def createFixture (packageRoot fixtureRoot : FilePath) (lake : String) : IO Unit := do
  let leanModules := #["Dependency", "Traced", "Generated", "Empty", "Broken", "Invalid"]
  for moduleName in leanModules do
    let name := s!"{moduleName}.lean"
    IO.FS.writeFile (fixtureRoot / name) (← IO.FS.readFile (packageRoot / "tests" / "fixture" / name))
  let source := (toJson packageRoot.toString).compress
  let declarations := leanModules.toList.map fun name => s!"[[lean_lib]]\nname = \"{name}\"\n"
  IO.FS.writeFile (fixtureRoot / "lakefile.toml")
    (s!"name = \"lean-trace-fixture\"\n\n[[require]]\nname = \"ix-trace-lean\"\npath = {source}\n\n" ++
      String.intercalate "\n" declarations)
  IO.FS.writeFile (fixtureRoot / "lean-toolchain")
    (← IO.FS.readFile (packageRoot / "lean-toolchain"))
  IO.FS.writeFile (fixtureRoot / ".gitignore") "/.lake/\n"
  let _ ← success fixtureRoot lake #["--quiet", "--keep-toolchain", "update"]
  let _ ← success fixtureRoot "git" #["-c", "init.defaultBranch=main", "init", "-q"]
  let _ ← success fixtureRoot "git" #["add", "."]
  let _ ← success fixtureRoot "git" #["-c", "user.name=Trace Bindings Test",
    "-c", "user.email=trace@example.invalid", "-c", "commit.gpgsign=false", "commit", "-qm", "fixture"]

private def get (json : Json) (field : String) : IO Json :=
  checked (json.getObjVal? field)

private def text (json : Json) (field : String) : IO String := do
  checked ((← get json field).getStr?)

private def nameComponent (value : String) : Json :=
  Json.mkObj [("kind", toJson "string"), ("value", toJson value)]

-- FR-001-AC-3, FR-001-AC-4
private def manifestChecks (fixtureRoot : FilePath) (first second : String) : IO Unit := do
  expect (first == second) "the same modules exported different bytes"
  let manifest ← checked (Json.parse first)
  expect ((← text manifest "schema") == "ix-trace-lean.bindings/v1") "wrong schema"
  let revision ← success fixtureRoot "git" #["rev-parse", "HEAD"]
  expect ((← text manifest "revision") == revision.trimAscii.toString) "wrong revision"
  let toolchain ← get manifest "toolchain"
  expect ((← text toolchain "version") == Lean.versionString) "wrong Lean version"
  expect ((← text toolchain "commit") == Lean.githash) "wrong Lean commit"
  let modules ← checked ((← get manifest "modules").getArr?)
  expect (modules.size == 3) "unexpected number of exported modules"
  let empty := modules[0]!
  let generated := modules[1]!
  let traced := modules[2]!
  expect ((← text empty "module") == "Empty") "selected empty module is missing"
  expect ((← checked ((← get empty "bindings").getArr?)).isEmpty) "unselected imports leaked"
  expect ((← text traced "path") == "Traced.lean") "wrong tracked source path"
  let tracedBindings ← checked ((← get traced "bindings").getArr?)
  expect (tracedBindings.size == 2) "wrong number of links on the quoted theorem"
  expect ((← text tracedBindings[0]! "criterion_id") == "FR-001-AC-1") "missing bare criterion"
  expect ((← text tracedBindings[1]! "criterion_id") == "ix://example/repo/FR-001-AC-2")
    "missing qualified criterion"
  let expectedName := Json.arr #[nameComponent "Example", nameComponent "name.with.dots"]
  let line ← checked ((← get tracedBindings[0]! "line").getNat?)
  expect (line == 12) "expected the one-based Lean declaration-selection line"
  expect ((← get tracedBindings[0]! "theorem") == expectedName) "quoted Lean name was split"
  let generatedBindings ← checked ((← get generated "bindings").getArr?)
  expect (generatedBindings.size == 1 &&
    (← text generatedBindings[0]! "criterion_id") == "FR-002-AC-1")
    "a custom elaborator did not register its theorem"
  let generatedName := Json.arr #[nameComponent "generatedProof"]
  expect ((← get generatedBindings[0]! "theorem") == generatedName) "wrong generated theorem name"

-- FR-001-AC-4
private def provenanceRefusals (fixtureRoot : FilePath) (lake : String)
    (cli : Array String) : IO Unit := do
  let exporter := cli ++ #["--module", "Traced"]
  let path := fixtureRoot / "Traced.lean"
  let original ← IO.FS.readFile path
  let _ ← success fixtureRoot "git" #["update-index", "--assume-unchanged", "Traced.lean"]
  let changed := original.replace "FR-001-AC-1" "FR-777-AC-1"
  expect (changed != original) "the masked fixture must change a binding"
  IO.FS.writeFile path changed
  expect ((← success fixtureRoot "git" #["status", "--porcelain"]).isEmpty)
    "the fixture did not hide its working-tree edit from normal Git status"
  refusal fixtureRoot lake exporter "skip-worktree or assume-unchanged"
  IO.FS.writeFile path original
  let _ ← success fixtureRoot "git" #["update-index", "--no-assume-unchanged", "Traced.lean"]
  let _ ← success fixtureRoot "git" #["update-index", "--skip-worktree", "Traced.lean"]
  refusal fixtureRoot lake exporter "skip-worktree or assume-unchanged"
  let _ ← success fixtureRoot "git" #["update-index", "--no-skip-worktree", "Traced.lean"]
  let head ← success fixtureRoot "git" #["rev-parse", "HEAD"]
  let replacement ← success fixtureRoot "git"
    #["-c", "user.name=Trace Bindings Test", "-c", "user.email=trace@example.invalid",
      "commit-tree", "HEAD^{tree}", "-m", "alternate commit"]
  let _ ← success fixtureRoot "git"
    #["replace", head.trimAscii.toString, replacement.trimAscii.toString]
  refusal fixtureRoot lake exporter "Git replace refs"
  let _ ← success fixtureRoot "git" #["replace", "-d", head.trimAscii.toString]
  IO.FS.writeFile (fixtureRoot / ".git" / "info" / "exclude") "Ignored.lean\n"
  IO.FS.writeFile (fixtureRoot / "Ignored.lean") (← IO.FS.readFile (fixtureRoot / "Generated.lean"))
  refusal fixtureRoot lake (cli ++ #["--module", "Ignored"]) "failed (exit"

def main : IO UInt32 := do
  let packageRoot ← IO.currentDir
  let sysroot ← Lean.findSysroot
  let lake := (sysroot / "bin" / (if Platform.isWindows then "lake.exe" else "lake")).toString
  IO.FS.withTempDir fun fixtureRoot => do
    createFixture packageRoot fixtureRoot lake
    let cli := #["--quiet", "exe", "ix-trace-lean", "export"]
    let first ← success fixtureRoot lake
      (cli ++ #["--module", "Traced", "--module", "Generated", "--module", "Empty"])
    let second ← success fixtureRoot lake
      (cli ++ #["--module", "Empty", "--module", "Traced", "--module", "Generated"])
    -- FR-001-AC-1
    manifestChecks fixtureRoot first second
    -- FR-001-AC-2
    let _ ← success fixtureRoot lake #["--quiet", "build", "+Dependency"]
    let invalid ← run fixtureRoot lake #["--quiet", "env", "lean", "Invalid.lean"]
    let diagnostics := invalid.stderr ++ invalid.stdout
    expect (invalid.exitCode != 0) "invalid attributes unexpectedly elaborated"
    for reason in #["invalid criterion ID 'bad id'", "duplicate formalizes link",
        "attribute requires a theorem", "attribute requires a public theorem", "imported module"] do
      expect (hasText diagnostics reason) s!"expected '{reason}' in:\n{diagnostics}"
    expect ((diagnostics.splitOn "duplicate formalizes link").length == 3)
      s!"expected duplicate-link refusals within and across attribute calls, got:\n{diagnostics}"
    -- FR-001-AC-4
    refusal fixtureRoot lake (cli ++ #["--module", "Missing"]) "failed (exit"
    refusal fixtureRoot lake (cli ++ #["--module", "Broken"]) "Type mismatch"
    refusal fixtureRoot lake (cli ++ #["--module", "Traced", "--module", "Traced"])
      "was selected more than once"
    IO.FS.createDir (fixtureRoot / "nested")
    let exe := packageRoot / ".lake" / "build" / "bin" /
      (if Platform.isWindows then "ix-trace-lean.exe" else "ix-trace-lean")
    refusal (fixtureRoot / "nested") exe.toString #["export", "--module", "Traced"] "Git checkout root"
    provenanceRefusals fixtureRoot lake cli
    IO.FS.writeFile (fixtureRoot / "untracked.txt") "dirty"
    refusal fixtureRoot lake (cli ++ #["--module", "Traced"]) "clean Git checkout"
    IO.FS.removeFile (fixtureRoot / "untracked.txt")
    -- FR-001-AC-4
    IO.FS.writeFile (fixtureRoot / "lean-toolchain") "leanprover/lean4:v4.35.0\n"
    let _ ← success fixtureRoot "git" #["add", "lean-toolchain"]
    let _ ← success fixtureRoot "git" #["-c", "user.name=Trace Bindings Test",
      "-c", "user.email=trace@example.invalid", "-c", "commit.gpgsign=false", "commit", "-qm",
      "Change the committed Lean release"]
    refusal fixtureRoot exe.toString #["export", "--module", "Traced"] "committed lean-toolchain"
  IO.println "Lean trace bindings tests passed"
  return 0
