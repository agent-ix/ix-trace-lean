module

public import Lean

public section

namespace IxTraceLean

open Lean

/-- A criterion link attached to one elaborated Lean theorem. -/
structure Binding where
  theoremName : Name
  criterionId : String
  line : Option Nat
  deriving Repr, Inhabited

private def asciiAlphaNumeric (c : Char) : Bool :=
  ('a' ≤ c && c ≤ 'z') || ('A' ≤ c && c ≤ 'Z') || ('0' ≤ c && c ≤ '9')

private def validBareId (id : String) : Bool :=
  match (id.splitOn "-").flatMap (·.splitOn "_") with
  | [] | [_] => false
  | first :: rest =>
    first.toList.any (fun c => ('a' ≤ c && c ≤ 'z') || ('A' ≤ c && c ≤ 'Z')) &&
      (first :: rest).all (fun part => !part.isEmpty && part.toList.all asciiAlphaNumeric) &&
      (rest.getLastD "").toList.all Char.isDigit

private def validAuthorityPart (part : String) : Bool :=
  !part.isEmpty && part != "." && part != ".." &&
    part.toList.all (fun c => asciiAlphaNumeric c || c == '-' || c == '_' || c == '.')

private def validCriterionId (id : String) : Bool :=
  match id.dropPrefix? "ix://" with
  | none => validBareId id
  | some suffix =>
    match suffix.toString.splitOn "/" with
    | [owner, repo, bare] => validAuthorityPart owner && validAuthorityPart repo && validBareId bare
    | _ => false

syntax (name := formalizes) "formalizes " str+ : attr

private initialize formalizesExt :
    PersistentEnvExtension
      (Name × Array String) (Name × Array String)
      (List Name × NameMap (Array String)) ←
  registerParametricAttributeExt `IxTraceLean.formalizesExt

initialize registerFormalizes : Unit ← do
  let _ ← registerParametricAttributeForExt {
    name := Name.mkSimple "formalizes"
    descr := "Record the criterion IDs formalized by a public theorem"
    applicationTime := .afterTypeChecking
    getParam := fun decl stx => do
      let env ← getEnv
      let some (.thmInfo _) := (env.setExporting false).find? decl |
        throwError "the `formalizes` attribute requires a theorem"
      if isPrivateName decl then
        throwError "the `formalizes` attribute requires a public theorem"
      ensureAttrDeclIsPublic `formalizes decl .global
      let previous := ParametricAttribute.getParamFromExt? formalizesExt false env decl
      let mut criterionIds := previous.getD #[]
      for arg in stx[1].getArgs do
        let some id := arg.isStrLit? | throwErrorAt arg "expected a criterion ID string"
        unless validCriterionId id do
          throwErrorAt arg "invalid criterion ID '{id}'"
        if criterionIds.contains id then
          throwErrorAt arg "duplicate formalizes link to '{id}'"
        criterionIds := criterionIds.push id
      if criterionIds.isEmpty then
        throwError "the `formalizes` attribute requires at least one criterion ID"
      return criterionIds
  } formalizesExt

/-- Read the links recorded by the selected module, excluding its imports. -/
def bindingsForModule (env : Environment) (moduleName : Name) : Except String (Array Binding) := do
  let some idx := env.header.moduleNames.idxOf? moduleName
    | throw s!"module '{moduleName}' is absent from the elaborated environment"
  let moduleIdx : ModuleIdx := idx
  let mut result := #[]
  for (theoremName, criterionIds) in formalizesExt.getModuleEntries env moduleIdx do
    unless env.getModuleIdxFor? theoremName == some moduleIdx do
      throw s!"'{theoremName}' does not belong to module '{moduleName}'"
    let ranges := declRangeExt.find? (level := .exported) env theoremName <|>
      declRangeExt.find? (level := .server) env theoremName
    let line := ranges.map (·.selectionRange.pos.line) |>.filter (· > 0)
    for criterionId in criterionIds do
      result := result.push { theoremName, criterionId, line }
  return result

end IxTraceLean
