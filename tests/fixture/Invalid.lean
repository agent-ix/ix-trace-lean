import IxTraceLean
import Dependency

-- FR-001-AC-2
@[formalizes "bad id"]
theorem malformed : True := True.intro

@[formalizes "FR-001-AC-1" "FR-001-AC-1"]
theorem duplicate : True := True.intro

@[formalizes "FR-001-AC-2"]
theorem duplicateAcrossCalls : True := True.intro

attribute [formalizes "FR-001-AC-2"] duplicateAcrossCalls

@[formalizes "FR-001-AC-1"]
def definition : Nat := 0

@[formalizes "FR-001-AC-1"]
axiom unsupportedAxiom : True

@[formalizes "FR-001-AC-1"]
private theorem concealed : True := True.intro

attribute [formalizes "FR-001-AC-1"] dependencyProof
