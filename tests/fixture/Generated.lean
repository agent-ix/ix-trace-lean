import IxTraceLean

open Lean Elab Command

elab "makeTraced " name:ident : command => do
  elabCommand (← `(@[formalizes "FR-002-AC-1"]
    theorem $name:ident : True := True.intro))

-- FR-001-AC-1
makeTraced generatedProof
