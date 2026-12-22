# Changes

## v0.2.0 (2026-12-22)

**2026 fixes to the original code.** Eight defect fixes to the code at c0a1837 (master, the same as
github.com/lamastex/SparkDensityTree), one per commit with its own test, plus the renaming of the Scheffe
sets to Yatracos sets (section 9). Each fix's defect, effect, what it can affect, the fix itself and its
test are described in full in `CHANGES-2026.md`, which is kept as the detailed record and is not
duplicated here. In summary: an operand swap in nested collation (1); missing input checks for the MDE
search (2); `leftRightOrd` was not a lawful total order (3); a partition's lone subtree wrongly relabelled
as the root (4); Yatracos set counts summed by Spark accumulators inside a transformation, double-counted
on task re-execution (5); a partition's first cell not checked against the count limit (6); ties between
cherries in the backtrack left to heap order (7); and a second defect in which operand of a nested
collation is finer (8).

**API note.** `scheffeSetsValidationCount` is renamed `yatracosSetsValidationCount` (section 9 of
`CHANGES-2026.md`; see also `docs/TRACEABILITY.md`). The old name is kept as a `@deprecated` alias with the
same parameters and behaviour, forwarding to the new name — see `src/main/scala/MinimumDistanceEstimation.scala`.
Existing callers compiled against the old name continue to work unchanged; new code should use
`yatracosSetsValidationCount`.

**New: the `l1mde.refined` package.** Exact, distributed L1 minimum-density-estimation algorithms on regular
pavings (exact labels, the merge walk, count tables, regular pavings, threshold pavings, partitioners,
selection by exact minimum-distance estimation, axis transforms, union search, streaming bursts), with
their ScalaTest specs at `src/main/scala/l1mde/refined` and `src/test/scala/l1mde/refined`. It sits beside
the original code without changing it: every previously published source stays byte-identical except for
the rename above. See `docs/TRACEABILITY.md` for the full file list and what each file realises, and the
"What's new in v0.2.0" section of `README.md` for an overview.

**New: a single-machine Haskell reference.** `src/main/haskell` and `src/test/haskell`, built with cabal
(`sdt-haskell.cabal` and `cabal.project` at the repository root).

**New: a Lean bridge to ProveDog.** `src/main/lean`, a Lake project requiring ProveDog v0.1.0
(<https://git.vake.works/lamastex/provedog>). ProveDog's vector writer emits the shared test vectors the
Scala and Haskell specs read unchanged, so a passing spec agrees with ProveDog's proved statements, not
merely with itself.

**New: shared test vectors.** `src/test/resources/l1mde/vectors/`, read by the Scala, Haskell and Lean
code above; see `docs/TRACEABILITY.md` for which files back which components.

**New: project documents.** `AUTHORS`, `NOTICE`, `CONTRIBUTING.md`, `CITATION.cff` (updated to 0.2.0),
`docs/TRACEABILITY.md`, and this file.

## Earlier

See `CHANGES-2026.md` for the detailed, commit-by-commit record of the 2026 fixes on top of c0a1837, and
the project's git history for everything before that.
