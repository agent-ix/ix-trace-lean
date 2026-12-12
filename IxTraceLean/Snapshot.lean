import Lean

namespace IxTraceLean.Snapshot

open Lean System

private def fail (message : String) : IO α :=
  throw (IO.userError message)

def run (root : FilePath) (cmd : String) (args : Array String)
    (env : Array (String × Option String) := #[]) : IO String := do
  let result ← IO.Process.output { cmd, args, cwd := some root, env }
  unless result.exitCode == 0 do
    fail s!"{cmd} {String.intercalate " " args.toList} failed (exit {result.exitCode}): {result.stderr}{result.stdout}"
  return result.stdout.trimAscii.toString

private def git (root : FilePath) (args : Array String) : IO String :=
  run root "git"
    (#[ "--no-replace-objects", "-c", "core.fsmonitor=false", "-c", "core.untrackedCache=false"] ++ args)
    (#[ "GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE", "GIT_COMMON_DIR",
        "GIT_OBJECT_DIRECTORY", "GIT_ALTERNATE_OBJECT_DIRECTORIES", "GIT_NAMESPACE",
        "GIT_REPLACE_REF_BASE", "GIT_CONFIG_COUNT", "GIT_CONFIG_PARAMETERS"].map (·, none))

private def cleanRevision (root : FilePath) : IO String := do
  let gitRoot ← IO.FS.realPath (← git root #["rev-parse", "--show-toplevel"])
  unless gitRoot == root do
    fail "export must run from the Git checkout root"
  unless (← git root #["for-each-ref", "--format=%(refname)", "refs/replace/"]).isEmpty do
    fail "export does not accept Git replace refs"
  let entries ← git root #["ls-files", "-v", "-z"]
  if (entries.splitOn "\x00").any (fun row =>
      row.toList.head?.any (fun ch => ch == 'S' || ch.isLower)) then
    fail "export does not accept skip-worktree or assume-unchanged index entries"
  unless (← git root #["status", "--porcelain=v1", "--untracked-files=normal"]).isEmpty do
    fail "export requires a clean Git checkout"
  let revision ← git root #["rev-parse", "--verify", "HEAD^{commit}"]
  unless (revision.length == 40 || revision.length == 64) &&
      revision.toList.all (fun c => c.isDigit || ('a' ≤ c && c ≤ 'f')) do
    fail "Git returned an invalid commit identity"
  return revision

private structure TrackedFile where
  path : String
  hash : String
  isSymlink : Bool

private def committedFiles (root : FilePath) (revision : String) : IO (Array TrackedFile) := do
  let output ← git root #["ls-tree", "-rz", "--full-tree", revision]
  let mut files := #[]
  for row in output.splitOn "\x00" do
    if !row.isEmpty then
      let header :: parts := row.splitOn "\t" | fail "Git returned an invalid tree entry"
      let path := String.intercalate "\t" parts
      unless !path.isEmpty && (path.splitOn "/").all (fun p => p != "." && p != ".." && !p.isEmpty) do
        fail "Git returned an invalid repository path"
      match header.splitOn " " with
      | [mode, "blob", hash] =>
        files := files.push {path, hash, isSymlink := mode == "120000"}
      | [_, "commit", _] => pure ()
      | _ => fail "Git returned an unsupported tree entry"
  return files

private def inside (root path : FilePath) : Bool :=
  root.components.isPrefixOf path.components && root.components.length < path.components.length

private def verifyFiles (repo root : FilePath) (files : Array TrackedFile) : IO Unit := do
  let regular := files.filter (!·.isSymlink)
  for file in files do
    let path := root / file.path
    unless ← path.pathExists do
      fail s!"the snapshot omitted committed file '{file.path}'"
    let resolved ← IO.FS.realPath path
    unless inside root resolved do
      fail s!"committed path '{file.path}' escapes the snapshot"
    let metadata ← path.symlinkMetadata
    unless metadata.type == (if file.isSymlink then .symlink else .file) do
      fail s!"committed path '{file.path}' changed type in the snapshot"
  let mut start := 0
  while start < regular.size do
    let chunk := regular.extract start (start + 32)
    let paths := chunk.map (fun file => (root / file.path).toString)
    let output ← git repo (#[ "hash-object", "--no-filters", "--"] ++ paths)
    let hashes := (output.splitOn "\n").toArray
    unless hashes.size == chunk.size do
      fail "Git returned the wrong number of snapshot blob hashes"
    for (file, hash) in chunk.zip hashes do
      unless file.hash == hash do
        fail s!"snapshot file '{file.path}' differs from the committed Git blob"
    start := start + chunk.size

structure Checkout where
  root : FilePath
  revision : String
  private files : Array TrackedFile

/-- Resolve a module's Lake source within the exact committed Git tree. -/
def Checkout.sourcePath (checkout : Checkout) (path : FilePath) : IO String := do
  unless inside checkout.root path do
    fail s!"the source '{path}' is outside the committed checkout"
  let relative := String.intercalate "/" (path.components.drop checkout.root.components.length)
  unless relative.endsWith ".lean" &&
      checkout.files.any (fun file => !file.isSymlink && file.path == relative) do
    fail s!"'{relative}' is not a committed Lean source file"
  return relative

/-- Build against a fresh archive of the committed tree and verify it before returning. -/
def withCheckout (repo : FilePath) (action : Checkout → IO α) : IO α := do
  let revision ← cleanRevision repo
  let files ← committedFiles repo revision
  if files.any (fun file => (file.path.splitOn "/").contains ".lake") then
    fail "export requires Lake's project build directory to be absent from the committed tree"
  for path in #["lake-manifest.json", "lean-toolchain"] do
    unless files.any (fun file => !file.isSymlink && file.path == path) do
      fail s!"export requires a committed {path}"
  unless files.any (fun file => !file.isSymlink &&
      (file.path == "lakefile.toml" || file.path == "lakefile.lean")) do
    fail "export requires a committed Lake package at the Git checkout root"
  IO.FS.withTempDir fun temporary => do
    let root ← IO.FS.realPath temporary
    let archive := root / "source.tar"
    let snapshot := root / "source"
    IO.FS.createDir snapshot
    let _ ← git repo #["archive", "--format=tar", s!"--output={archive}", revision]
    let _ ← run root "tar" #["-xf", archive.toString, "-C", snapshot.toString]
    verifyFiles repo snapshot files
    let result ← action {root := snapshot, revision, files}
    verifyFiles repo snapshot files
    unless (← cleanRevision repo) == revision do
      fail "the Git revision changed during export"
    return result

end IxTraceLean.Snapshot
