# GEModelR

GEModelR parses GEMPACK-style TABLO models and solves them in R through the
`GEModel` workflow. These guides cover the first simulation, solver choices,
diagnostics, migration, and package development.

## Full-scale models

From 0.3.0, `loadData()` defaults to sparse execution. Solves and memory
estimates use the loaded engine. Specify `engine = "legacy"` when loading
data for an older workflow. For 0.2.0, select sparse explicitly at load and
solve time. Matrix is the general sparse backend. The structured R backends
require a recognized GTAP-family layout.

GEModelR 0.4.0 adds [GTAP freight checks](articles/gtap-scenarios.html)
and [diagnostics for automatic weak pivot retries](articles/diagnostics-memory-budgeting.html).
Freight redistribution requires an explicit request and returns a copy of
the inputs for review.

Native C++ kernels optimize sparse operations. The separately named
`StructuredSchurFGMRESCpp` backend is compatibility-only, and its A/B benchmark
is development and qualification material rather than a production solver
recommendation.

## Start here

- [Run your first simulation](articles/first-simulation.html)
- [Choose a solver backend](articles/backend-selection.html)
- [Migrate from `tabloToR`](articles/legacy-to-sparse.html)

## Guides

- [Swap individual closure coordinates](articles/closure-swaps.html)
- [Check GTAP accounts and simulate a tariff](articles/gtap-scenarios.html)
- [Calibrate and replay a quota](articles/gtap-quota.html)
- [Move from legacy to sparse execution](articles/legacy-to-sparse.html)
- [Diagnostics and memory budgeting](articles/diagnostics-memory-budgeting.html)
- [External full-scale benchmarking](articles/external-full-scale-benchmarking.html)
- [Architecture](articles/architecture.html)
- [Contributing](articles/contributing.html)

Browse the [package reference](reference/index.html) for the documented API.

The GEModelR source is publicly available from the
[canonical GitHub repository](https://github.com/DavidZenz/GEModelR). Install
the package from R-universe with:

```r
install.packages(
  "GEModelR",
  repos = c(
    GEModelR = "https://davidzenz.r-universe.dev",
    CRAN = "https://cloud.r-project.org"
  )
)
```

The pkgdown site is configured for GitHub Pages but has not yet been deployed.
Check `packageVersion("GEModelR")` after installation. Closure swaps and GTAP
helpers require at least 0.2.0. For a GitHub installation, include
`build_vignettes = TRUE` to use `browseVignettes("GEModelR")`.
