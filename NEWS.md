# GEModelR 0.4.0

- GTAP scenario checks now list every CIF discrepancy beyond tolerance
  and flag routes with active trade shocks. Use `strict = TRUE` to stop
  on a failed check. The optional `reconcileFreight()` helper returns a
  copy of the inputs with freight redistributed in the original mode
  shares, provided all seven accounts pass.
- Structured solvers retry weak nonzero LU pivots during elimination and
  block triangular factorization (BTF) after scaling the affected block.
  BTF diagnostics identify the equation, variable and relative pivot
  before and after the retry. Rank and full-system residual tolerances are
  unchanged.
- The Schur solvers compute column scales after applying row scales, so
  a change of units no longer scales a dominant coefficient twice. They
  also equilibrate each new regional and global preconditioner block.
- Structured GTAP solves now include matching detailed contribution and
  real factor return equations in local elimination. This reduces the
  Schur workspace while preserving those outputs through back substitution.
- `loadState()` reads checkpoints from 0.1.0, 0.1.1, 0.2.0 and 0.3.0,
  including coordinate swaps saved by 0.2.0 and 0.3.0.

# GEModelR 0.3.0

- **Breaking change.** `loadData()` now defaults to the sparse engine and
  Matrix remains its default backend. To keep the former behavior, use
  `loadData(inputs, engine = "legacy")`. See `MIGRATION.md` for closure and
  shock setup.
- `solveModel()` and `estimateMemory()` follow the loaded or restored engine.
  Explicit engine mismatches still raise an error. Version 0.3.0 restores
  checkpoints written by 0.1.0, 0.1.1 and 0.2.0, including 0.2.0 swaps.
- The introductory guides now include runnable setup. The GTAP guides
  show how to load data and check convergence against the requested tariff.

# GEModelR 0.2.0

## Numerical checks and GTAP validation

- Tiny shocks use the same relative residual test as large shocks. Both
  engines reject unresolved small pivots. Legacy now factors with Matrix.
- Invalid coordinates and numerical controls fail before replacing state.
  Nonzero shocks require labels. Detailed iterative diagnostics can be
  checkpointed. Export preserves regional names on legacy savings vectors.
- The optional GTAP helpers check scenario inputs, screen small closure
  designs and compare forward quantities and updated tariff rates.

## Closure and GTAP scenarios

- Both engines support indexed `swapClosure()`. Use whole-variable names in
  `setClosure()`. A checkpoint with active swaps uses schema version 2.
- `model$gtap()` provides a GTAP v7 closure, seven accounting checks, tariff
  scenarios, results and a reloadable database. The quota guide shows how
  to estimate a tariff equivalent.
- Matrix selects LU order 2 for two measured ranges of medium GTAP layouts.
  Diagnostics explain the selected order. Memory estimates include retry
  storage and structured solves recheck the budget after elimination.
- Both runtimes share parsed statements. Canonical batches of at least
  32 coordinates use vectorized lookup. Multistep solves keep the latest
  detailed solver result and preserve the residual history.
  Explicit LU orders still take precedence. Reusing sparse emission
  positions is opt-in.

## Upgrading from 0.1.1

- Use `setClosure()` for whole variables. For individual coordinates, supply
  paired coordinates to `swapClosure()`. Clear any nonzero shock before
  making its coordinate endogenous. Both engines enforce these rules.
- Earlier releases cannot read schema 2 checkpoints containing active swaps.
  GEModelR 0.2.0 reads schema 1 checkpoints from 0.1.0 and 0.1.1.
  Keep a copy of the original checkpoint when moving between releases.
- Check coordinate labels, the closure and solver diagnostics if stricter
  relative residual and pivot checks reject a run.

# GEModelR 0.1.1

- Corrected coefficient update order and per-step PRODUCT linearization.
  Replacing a shock clears omitted components in subsequent updates and reports.
- Improved TABLO assignment validation, mapping and index handling, ordered
  initialization, partial HAR reads, and scoped division settings.
- Fixed PostSim report coordinates and restored compatibility with checkpoints
  created by GEModelR 0.1.0. Legacy models can save a checkpoint before shocks
  are supplied.
- Added regression coverage for vectorized sparse, scalar sparse, and legacy
  solver paths. Updated the Matrix source archives tested on current Linux R.
- Corrected the declared R minimum to 4.0.0. The parser in 0.1.0 already uses
  `deparse1()`, which requires R 4.0.0.

# GEModelR 0.1.0

- Introduced the GEModelR namespace, sparse and legacy engines and portable
  logical checkpoints. See `MIGRATION.md` for the migration guide.
- Native structured acceleration remains optional.

## Provenance and release boundary

- Maros Ivanic authored the upstream `tabloToR` baseline; David Zenz authored the
  reviewed post-baseline sparse compiler, solver, and native structured-solver
  work. The predecessor baseline is credited under its reviewed
  public-domain/CC0 basis.
- The selected license is GPL-3.0-or-later; package metadata declares
  `GPL (>= 3)`.
- Before 1.0.0, minor releases may include documented breaking changes
  and patch releases carry compatible fixes. Semantic Versioning applies
  from 1.0.0 onward.

## Reviewed source attribution

Evidence-Key: R/GEModel.R::GEModel$loadTablo
Evidence-Key: R/GEModel.R::GEModel$solveModel
Evidence-Key: R/processTablo.R::processTablo
Evidence-Key: R/sparseCompiler.R::sparse_compile_spec
Evidence-Key: R/sparseSolver.R::sparse_solve_model
Evidence-Key: src/sparse-schur.cpp::GEModelR_schur_accumulate_global

Attribution-Role: David Zenz|aut,cre,cph
Attribution-Role: Maros Ivanic|aut
