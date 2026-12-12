---
id: FR-001
type: FR
title: Export native Lean theorem trace bindings
---

# Export native Lean theorem trace bindings

`IxTraceLean` shall register `@[formalizes "FR-001-AC-1"]` after type checking. The
attribute accepts one or more quoted criterion IDs, records the exact Lean
declaration name, and persists the bindings in the defining module. A bare ID
uses ASCII alphanumeric segments separated by hyphens or underscores and ends
in a numeric segment. A qualified ID has the form
`ix://owner/repository/<bare-id>`. Quire owns resolution to the specification.

`lake exe ix-trace-lean export --module Proof [--module More]` shall read only
the bindings owned by explicitly selected modules. The command runs in a clean
Git checkout at its Lake package root. It builds and reads the selected modules
from a fresh snapshot of the committed Git tree, using the committed Lake
configuration, manifest and toolchain declaration. The committed toolchain
declaration must match the pinned Lean release. Lake resolves each source
path, and the exporter checks it against the committed tree. It refuses Git
replacement refs and index entries marked assume-unchanged or skip-worktree.
It emits no JSON on failure.

The versioned `ix-trace-lean.bindings/v1` manifest carries the full Git revision,
Lean version and commit, and a module list. Each module record contains its
name, repository-relative POSIX source path, and all its bindings. Each binding
carries the authored `criterion_id` and the theorem's nonempty structured name.
The name consists of `{kind: "string", value: "..."}` and
`{kind: "number", value: "..."}` components. Numeric values are canonical decimal
strings. A one-based `line` is emitted only when Lean recorded a declaration
range. The export records declaration links. Proof verification is separate.

## Acceptance criteria

| ID | Criterion | Verification |
| --- | --- | --- |
| FR-001-AC-1 | A public theorem gains exactly one binding per declared criterion, including theorems emitted by a custom elaborator, namespaced and public-section declarations, and quoted name components. | Test |
| FR-001-AC-2 | The attribute refuses malformed IDs, duplicate links, non-theorems, private declarations, and attempts to tag imported declarations. | Test |
| FR-001-AC-3 | The exporter returns only the bindings owned by explicit modules, includes a selected module with no bindings, and emits byte-identical JSON for the same checkout and module set regardless of input order. | Test |
| FR-001-AC-4 | The exporter rejects dirty or non-root checkouts, a mismatched committed toolchain, unknown modules, and failed builds. The manifest identifies its revision, toolchain and tracked source paths. | Test |
