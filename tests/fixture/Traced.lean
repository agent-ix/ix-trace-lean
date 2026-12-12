module

public meta import IxTraceLean
public import Dependency

public section Scope

namespace Example

-- FR-001-AC-1
@[formalizes "FR-001-AC-1" "ix://example/repo/FR-001-AC-2"]
theorem «name.with.dots» : True := True.intro

theorem generatedSibling : True := True.intro

end Example

end Scope
