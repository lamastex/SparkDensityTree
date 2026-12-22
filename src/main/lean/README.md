# The Lean side: a dependency, not a copy

This directory is a thin Lake project. It carries no proofs of its own. The Lean side of the L1-MDE arithmetic --
the computable layer and the statements proved about it -- lives in ProveDog, taken here as an ordinary Lake
dependency (`lakefile.toml`, `[[require]] name = "provedog" ... rev = "v0.1.0"`), pinned to the same Lean toolchain
as the ProveDog release (`lean-toolchain`, copied from it).

## What ProveDog proves, and where

ProveDog's computable layer (its "C" layer) is the Lean twin of the Haskell reference under `src/main/haskell/`:
the same objects, written near-bijectively so each Haskell definition has a mechanical Lean counterpart, with
`Int`/`Nat`/`Rat` only and no custom type classes on the decision path. Its regular-paving development proves the
statements this library's objects satisfy, including:

- **Numbers** -- dyadics in canonical form, heap codes and root boxes, and the lemmas connecting them (the
  canonical-form uniqueness, the cell-index identity, the neighbour-label correspondence).
- **CountTables** -- the finitely-supported count map as a commutative-monoid homomorphism target: merge,
  relabel (pushforward) and coarsen as the laws a Haskell `CountTable` must satisfy.
- **Pavings** -- a regular paving by its ancestor-closed set of internal nodes, the paving union, and the
  covering-antichain (`minimalCompletion`) correspondence.
- **MergeRun** -- the merge walk's correctness: the streaming raise-and-emit walk agrees with the direct
  (non-streaming) definition, and the driver walk on collected partition outputs is safe exactly when its input
  is an antichain.

Beside the regular-paving development, ProveDog also proves cost-model statements under its AMM/PRAM development
(asymptotic work/depth efficiency on the PRAM model: governed work-depth, scheduling, and tree-reduction bounds),
which this library's distributed (Spark) counterpart is checked against.

The exe that regenerates the shared vectors from the Lean side (`lake exe vectorwriter <out dir>`, from L1 up in
the spines' level order) lives in ProveDog, not here; so do the open statements and the proof status of each claim
-- see ProveDog's own README for the current list.

## Regenerating and comparing the vectors

The shared JSON vectors under `src/test/resources/l1mde/vectors/` are the contract this library, the Haskell
reference and ProveDog's Lean all meet (see that directory's own README for the exact byte-for-byte format). To
regenerate them from the Lean side and compare:

```sh
# inside a checkout of ProveDog at the pinned release tag
lake build vectorwriter
lake exe vectorwriter <out-dir>
```

`<out-dir>` then holds `<level>/<name>.json` for every level the writer covers. Each file must be byte-equal to
the corresponding committed file under `src/test/resources/l1mde/vectors/<level>/<name>.json` (for example with
`diff` or by comparing SHA-256 digests); ProveDog's own golden check runs this same re-rendering and comparison as
part of its build.

## Licence

Apache-2.0. See the repository's top-level `LICENSE` and `NOTICE`. ProveDog is a separate project with its own
licence; see its own repository for the terms that apply to its sources.
