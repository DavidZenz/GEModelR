# GEModelR

GEModelR parses GEMPACK-style TABLO models and solves them in R. Its sparse
engine and supported structured-R solvers target full-scale GTAP-family
workloads. The established `GEModel` API remains compatible with the legacy
in-memory engine for smaller workloads, but that engine is not a practical path
for solving the whole GTAP model and data.

GEModelR is licensed under GPL-3.0-or-later. David Zenz maintains the package
and developed its sparse and native solvers. The reviewed public-domain/CC0
[tabloToR baseline](https://github.com/mivanic/tabloToR/tree/7e063c65a19713857ed13023f8b77dad45b15c90)
was written by Maros Ivanic. See the [dependency license audit](inst/compatibility/DEPENDENCY-LICENSE-AUDIT.md).

**GEModelR 0.4.0** adds [GTAP freight checks and automatic solver retries](#gtap-checks-and-solver-retries).
Sparse execution remains the default introduced in 0.3.0. Read the
[migration guide](MIGRATION.md) for checkpoint compatibility and advice
on upgrading a legacy workflow.

## Install

R-universe builds may lag behind GitHub. Install from R-universe and check
the version before following a guide.

```r
install.packages(
  "GEModelR",
  repos = c(
    GEModelR = "https://davidzenz.r-universe.dev",
    CRAN = "https://cloud.r-project.org"
  )
)
packageVersion("GEModelR")
```

Check the [R-universe build metadata](https://davidzenz.r-universe.dev/api/packages/GEModelR)
for current platform build availability. For the source on GitHub, install
the vignette dependencies and enable guide builds. Rendering requires Pandoc.

```r
install.packages(c("remotes", "knitr", "rmarkdown"))
remotes::install_github("DavidZenz/GEModelR", ref = "main", build_vignettes = TRUE)
packageVersion("GEModelR")
```

To install from a local checkout, run
`remotes::install_local(".", build_vignettes = TRUE)` from the package root.
Restart R after upgrading a loaded package.

Source installation requires a working compiler toolchain for your R and
platform. Package dependencies are listed in `DESCRIPTION` and are installed
by standard R package installation tools. Package metadata declares R >= 4.0.0
and Matrix >= 1.6-5. Recorded Matrix support: 1.6-5 through 1.7-6,
with combinations varying by R version and platform. Linux CI uses Matrix 1.7-5
for its minimum-version jobs on R release and R-devel because R 4.6 removed C API
declarations used by the 1.6-5 archive. The R oldrel-1 jobs exercise Matrix 1.6-5.
See the [backend-selection guide](vignettes/backend-selection.Rmd)
and [current GitHub Actions checks](https://github.com/DavidZenz/GEModelR/actions)
for compatibility details.

## Start here

Try a three-region simulation using the example that ships with the
package. A tax shock of four in the south produces a response of six.

```r
source(system.file("examples", "three-region.R", package = "GEModelR", mustWork = TRUE))
fixture = makeFirstSimulationFixture()
model = GEModelR::GEModel$new()
model$loadTablo(fixture$tabloPath)
model$setClosure("tax")
model$loadData(fixture$inputData)
model$setShocks(c('tax["south"]' = 4))
model$solveModel(iter = 1, steps = 1, postsim = FALSE)
model$solution
```

The [first-simulation guide](vignettes/first-simulation.Rmd) is the quickest
way to try GEModelR. It creates a small model and input arrays locally, so it
needs no external HAR files or GTAP dataset. After installation, open the
installed guides with:

```r
browseVignettes("GEModelR")
```

For package help, use `help(package = "GEModelR")` or
`?GEModelR::GEModel`.

## Engines and solver backends

From 0.3.0, `loadData()` selects sparse execution and `solveModel()` and
`estimateMemory()` use the loaded or restored engine. To keep the old
behavior, call `model$loadData(inputs, engine = "legacy")`. To switch
engines, reload inputs and reapply coordinate swaps. On 0.2.0 specify
`engine = "sparse"` on the load, estimate and solve calls for sparse execution.

| Choice | Intended use |
| --- | --- |
| `engine = "sparse", backend = "Matrix"` | Supported general-purpose sparse solver and default sparse backend. |
| `backend = "StructuredSchur"` or `"StructuredSchurFGMRES"` | Supported structured-R methods for recognized GTAP-family layouts and the intended route for full-scale GTAP solves. |
| `engine = "legacy"` | Explicit compatibility choice for smaller models and older scripts. |
| `backend = "SparseM"` | Recognized for compatibility; not a currently supported solver choice. |
| `backend = "StructuredSchurFGMRESCpp"` | Compatibility-only identifier, not a supported solver choice. C++ sparse-kernel optimization remains development and qualification work. |

`SuiteSparse` is recognized as a backend identifier but is unavailable in the
supported installed builds. Explicit backend requests fail capability checks
rather than silently switching to a different solver. See the
[backend-selection guide](vignettes/backend-selection.Rmd) for details and
examples. The [diagnostics and memory guide](vignettes/diagnostics-memory-budgeting.Rmd)
covers memory estimates, budgets, compact output, and solve diagnostics. Native
C++ kernels support low-level sparse operations; the separate C++ FGMRES solver
remains compatibility-only. Current component measurements do not establish
package-wide or end-to-end GTAP speedups.

## Guides

- [Run a first simulation](vignettes/first-simulation.Rmd) with a self-contained fixture.
- [Migrate from `tabloToR`](MIGRATION.md) and [adapt a legacy `tabloToR` workflow to the sparse engine](vignettes/legacy-to-sparse.Rmd).
- [Swap individual closure coordinates](vignettes/closure-swaps.Rmd) in either engine.
- [Check GTAP accounts and simulate tariffs](vignettes/gtap-scenarios.Rmd) with `model$gtap()`.
- [Calibrate a bilateral quota](vignettes/gtap-quota.Rmd) with a local GTAP v7 model.
- [Choose a solver backend](vignettes/backend-selection.Rmd).
- [Estimate memory and inspect diagnostics](vignettes/diagnostics-memory-budgeting.Rmd).
- [Read the full-scale benchmarking guide](vignettes/external-full-scale-benchmarking.Rmd) for development and qualification procedures. It requires external model data; component measurements are not package-wide or end-to-end speedup claims.
- [Understand the package architecture](vignettes/architecture.Rmd).
- [Contribute changes](vignettes/contributing.Rmd).

The pkgdown site is configured but has not yet been deployed. The current
documentation workflow builds and scans the site artifact without publishing
it. Until deployment, use the installed vignettes or open the guide files above
in the repository. GTAP input files and full-scale model results are not
included with the package.

## GTAP checks and solver retries

With a freshly loaded GTAP v7 model, a closure and a named shock vector,
use `strict = TRUE` to stop before solving if an account fails.

```r
g = model$gtap()
plan = g$checkScenario(shocks, strict = TRUE)
model$setShocks(plan$shocks)
```

If the check fails, call `report = g$checkScenario(shocks)` to inspect
`report$accounts` and `report$freight`. The freight table lists routes
where CIF differs from FOB plus freight beyond tolerance and marks those
with active trade shocks. If the data justify keeping CIF and FOB fixed,
`g$reconcileFreight()` returns a copy of the inputs with freight allocated
in the original mode shares on those routes. The adjustment is optional.
[Reload and recheck the selected inputs](vignettes/gtap-scenarios.Rmd)
before solving.

The structured solvers automatically retry a weak, nonzero pivot in a
block triangular factorization (BTF) after scaling that block's rows and
columns. The pivot threshold stays the same and the solver checks the
residual against the original equations. The [diagnostics guide](vignettes/diagnostics-memory-budgeting.Rmd)
shows how to inspect the retry and the affected equation and variable.

## Citation and support

Please acknowledge and cite GEModelR when you use it in research or other
published work. `citation("GEModelR")` returns the recommended package and
predecessor citations. These citation and disclosure requests do not add
conditions to the GPL license.

<details>
<summary>Source attribution for the parser and solvers</summary>

The package credits cover the original TABLO workflow and its subsequent
extensions. The same source references appear in `DESCRIPTION`, `NEWS.md`
and the package citation file.

| Component | Source reference |
| --- | --- |
| TABLO parser | `R/processTablo.R::processTablo` |
| Model loading | `R/GEModel.R::GEModel$loadTablo` |
| Simulation | `R/GEModel.R::GEModel$solveModel` |
| Sparse compiler | `R/sparseCompiler.R::sparse_compile_spec` |
| Sparse solver | `R/sparseSolver.R::sparse_solve_model` |
| Native Schur calculation | `src/sparse-schur.cpp::GEModelR_schur_accumulate_global` |

</details>

Report bugs and request features in the
[GEModelR issue tracker](https://github.com/DavidZenz/GEModelR/issues). For
private security reports, contact the maintainer listed in `DESCRIPTION`.
