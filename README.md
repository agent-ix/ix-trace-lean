# ix-trace-lean

`ix-trace-lean` records which named Lean theorems formalize Quire criteria. Add it
as a Lake Git dependency pinned to a release revision and use Lean 4.36.0.
In a file that begins with `module`, use `public meta import IxTraceLean` to
load and re-export the attribute for elaboration.

```lean
import IxTraceLean

namespace Example

@[formalizes "FR-001-AC-1"]
theorem reverse_empty : ([] : List Nat).reverse = [] := rfl

end Example
```

Commit the module, the Lake configuration, dependency manifest, and toolchain
declaration. The exporter uses Git and tar to build in a fresh snapshot of
the committed checkout.
From the clean repository root, export the selected modules to a file outside
the checkout, or use an ignored output directory.

```sh
lake exe ix-trace-lean export --module Proof > /tmp/lean-bindings.json
```

Repeat `--module` to select other modules. Each result records the checkout
revision, exact Lean toolchain, defining module, tracked source path, structured
theorem name, and authored criterion ID. A source line is included when Lean
recorded one. Pass the manifest to Quire to resolve criterion IDs.

The manifest describes declaration links only. Quoin records the separately
checked proofs.

Run the focused native checks with `lake test`.
