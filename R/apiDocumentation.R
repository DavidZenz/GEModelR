#' GEModelR package
#'
#' GEModelR interprets GEMPACK-style TABLO models in R. The supported public
#' facade is the \code{GEModel} reference-class generator. Its integer-indexed
#' sparse runtime is the default from version 0.3.0. Select the legacy
#' in-memory engine explicitly for workflows that depend on its state.
#'
#' @section Supported workflow:
#' Choose the engine once with \code{loadData()}. Both \code{estimateMemory()}
#' and \code{solveModel()} use the loaded engine if their \code{engine}
#' argument is omitted or \code{NULL}. An explicit choice must match the
#' loaded engine. Checkpoints retain their engine. To switch engines, reload
#' the data and reapply any coordinate swaps. For older scripts that use
#' legacy state, specify \code{engine = "legacy"} when loading the data.
#'
#' \preformatted{
#' model <- GEModel$new()
#' model$loadTablo("model.tab")
#' model$setClosure(exogenous_variables)
#' model$loadData(input_data)
#' model$setShocks(shocks)
#' model$solveModel()
#' }
#'
#' @section Supported methods:
#' The supported reference-class methods are:
#' \describe{
#'   \item{\code{loadTablo(tabloPath)}}{Parse and compile a TABLO model.}
#'   \item{\code{loadData(inputData, engine = c("sparse", "legacy"))}}{Load
#'     input data and initialize the selected runtime.}
#'   \item{\code{setShocks(shocks)}}{Set explicit model shocks.}
#'   \item{\code{setClosure(exogenous_variables)}}{Set whole exogenous variables,
#'     reset coordinate swaps and invalidate dependent solve state.}
#'   \item{\code{swapClosure(makeEndogenous, makeExogenous)}}{Exchange one or
#'     more pairs of indexed coordinates after loading data. Supply equal-length
#'     character vectors, for example \code{'tax["south"]'} and \code{'q["south"]'}.
#'     Clear shocks on the first coordinates before swapping. Both engines
#'     validate the entire request before applying changes.}
#'   \item{\code{gtap()}}{Return GTAP v7 helper functions bound to this model.}
#'   \item{\code{setMemoryBudget(bytes)}}{Set this instance's sparse memory
#'     budget in bytes.}
#'   \item{\code{estimateMemory(engine = NULL, postsim = TRUE, backend = "Matrix")}}{Estimate
#'     memory requirements for the selected runtime. Pass the same sparse
#'     backend as in \code{solveModel()} to include its workspace estimates.}
#'   \item{\code{solveModel(iter = 3, steps = c(1, 3), engine = NULL, postsim = TRUE, diagnostics = FALSE, output = c("full", "compact"), variables = NULL, dimensions = NULL, backend = "Matrix", reduction = c("auto", "off", "on"), memory_budget = NULL)}}{Solve
#'     with the loaded engine. The sparse engine uses Matrix by default.}
#'   \item{\code{retryPostsim(diagnostics = FALSE)}}{Retry postsimulation from
#'     accepted numerical state without solving again.}
#'   \item{\code{saveState(file)} and \code{loadState(file)}}{Save or restore a
#'     validated logical model state. Active swaps use schema version 2.
#'     Whole-variable closures continue to use schema version 1.}
#' }
#' Use these methods for supported model changes. Compiler, source-data,
#' index, and cache fields are implementation state and are not supported
#' mutation inputs.
#'
#' @section GTAP v7 helpers:
#' Call \code{g = model$gtap()} to obtain the following functions. They use
#' the current model, including its latest successful solve or data reload.
#' \describe{
#'   \item{\code{g$setStandardClosure()}}{Apply the standard GTAP v7 exogenous
#'     variables, including the world factor price numeraire, after loading TABLO.}
#'   \item{\code{g$tariffShock(commodity, source, destination, percentagePoints)}}{
#'     Return a named numeric vector for \code{setShocks()}. Add a single
#'     percentage-point change to the rate on each selected trade flow.
#'     Selectors are character vectors whose Cartesian product is used.
#'     Both CIF and tariff-inclusive flows must be positive.}
#'   \item{\code{g$removeTariff(commodity, source, destination)}}{Return shocks
#'     that set each selected tariff power to one.}
#'   \item{\code{g$checkBalance(atol = 1e-6, rtol = 1e-6)}}{Return one row
#'     per accounting identity with residual maxima, the coordinate with
#'     greatest tolerance excess, the number of failed cells and a pass flag.
#'     Each cell has tolerance \code{atol + rtol * max(abs(lhs), abs(rhs))}.}
#'   \item{\code{g$checkScenario(shocks, strict = FALSE)}}{On fresh data, check
#'     the accounts, exogeneity, trade flows, tariff powers and active shocks
#'     after combining aliases. No active shocks means \code{passed = FALSE}.
#'     The \code{freight} table lists all CIF discrepancies beyond tolerance
#'     and marks routes with active \code{tms} or \code{qxs} shocks.
#'     With \code{strict = TRUE}, a failed report raises a
#'     \code{GEModelR_validation_error} with the report in \code{e$report}.
#'     Keep a passing result for forward replay.}
#'   \item{\code{g$reconcileFreight()}}{On fresh data, return a copy of the
#'     input \code{database}, a table of route \code{changes} and the resulting
#'     \code{accounts}. For each failed CIF cell, allocate CIF minus FOB
#'     in proportion to the original transport modes. Requires positive
#'     current and target freight on those routes and all seven accounts to
#'     pass afterwards. The loaded model and source files stay unchanged.
#'     Reload the returned database with \code{loadData()} and repeat
#'     \code{checkScenario()} before solving.}
#'   \item{\code{g$screenClosure(instruments, targets, fixed = NULL, backend = "Matrix",
#'     relativeCutoff = 1e-10, relativeTolerance = 1e-7)}}{On the unswapped
#'     baseline, supply exogenous names, equally many named endogenous targets
#'     and optional distinct fixed shocks. Uses fresh one-step sparse solves
#'     to estimate the response matrix. Returns singular values, rank, condition,
#'     feasibility, uniqueness, inferred shocks and replay error. Singular values
#'     at or below the largest times \code{relativeCutoff} are discarded.
#'     A pass requires full rank and a replay within \code{relativeTolerance}
#'     times the largest norm of targets, reference and their difference.
#'     Intended for small designs. This local test cannot certify a multistep fit.}
#'   \item{\code{g$checkReplay(scenario, targets = numeric(), tolerance = 1e-5)}}{
#'     After applying the same shocks via \code{setShocks()} and solving,
#'     compare changes in tariff rates from updated values (percentage points)
#'     and optional named endogenous \code{qxs} targets (percent).
#'     Returns a comparison table with absolute tolerance tests, account checks
#'     and a joint pass flag.}
#'   \item{\code{g$collectResults()}}{Return the current \code{ev}, \code{qgdp},
#'     \code{qo}, \code{qxs} and \code{walraslack} arrays in a named list.}
#'   \item{\code{g$updatedDatabase()}}{Return a reloadable copy of input data
#'     with updated whole-header \code{gtapdata} coefficients, including HAR
#'     header aliases and original axis order. Sliced reads are unsupported.}
#' }
#' See the installed guides \code{closure-swaps}, \code{gtap-scenarios} and
#' \code{gtap-quota} for examples.
#'
#' @section Runtime engines and sparse backends:
#' The \code{engine} argument chooses the model runtime: \code{legacy} uses the
#' established in-memory solver and \code{sparse} uses sparse execution. The
#' sparse \code{backend} argument independently chooses a solver implementation
#' and defaults to \code{"Matrix"}. The recognized backend identifiers and
#' tiers are:
#' \describe{
#'   \item{\code{Matrix}}{Supported general sparse backend and default.}
#'   \item{\code{StructuredSchur} and
#'     \code{StructuredSchurFGMRES}}{Supported structured R backends.}
#'   \item{\code{SparseM} and
#'     \code{StructuredSchurFGMRESCpp}}{Compatibility-only backend requests.}
#'   \item{\code{SuiteSparse}}{Recognized but unavailable in supported installed
#'     builds pending portable support. Explicitly select \code{backend="Matrix"}
#'     for a supported sparse solve. An explicit SuiteSparse request fails
#'     capability preflight before matrix emission or runtime compilation.}
#' }
#' Optional backends can fail capability preflight when their requirements are
#' unavailable. A requested backend is not silently replaced by another
#' backend. The legacy engine is a separate runtime choice, not a sparse
#' backend.
#'
#' @section Output modes:
#' \code{solveModel(output = "full")} materializes the compatibility output
#' structure. Compact output and variable/dimension selectors are supported
#' only by the sparse engine; the legacy engine accepts full output and no
#' selectors. \code{output = "compact"} returns a compact projection; use
#' \code{variables} and \code{dimensions} to select the requested values and
#' labels. The defaults are \code{output = c("full", "compact")},
#' \code{variables = NULL}, and \code{dimensions = NULL}.
#'
#' @section Solve diagnostics and conditions:
#' Every solve attempt stores a version-1 envelope in
#' \code{model$lastDiagnostics}. Its stable fields are:
#' \describe{
#'   \item{\code{schema_version}}{Envelope schema version, currently 1.}
#'   \item{\code{engine}, \code{requested_backend},
#'     \code{implementation}}{Requested runtime/backend and the implementation
#'     that handled the request.}
#'   \item{\code{status}, \code{condition_class}}{Stable outcome status and
#'     primary condition class, when one applies.}
#'   \item{\code{accepted_numerical_state},
#'     \code{retryable_postsim}}{Whether a numerical state was accepted and
#'     whether postsimulation can be retried without another solve.}
#'   \item{\code{failure_phase}, \code{failure_reason}}{Failure location and
#'     reason for failed attempts.}
#'   \item{\code{cleanup_status}}{Solve-scoped cleanup outcome.}
#' }
#' Stable statuses are \code{running}, \code{succeeded},
#' \code{validation_failed}, \code{capability_failed},
#' \code{numerical_failed}, \code{postsim_failed}, and
#' \code{committed_state_failed}. Each attempt replaces the previous envelope
#' before validation or dispatch and stores its final success or ordinary
#' error outcome before returning or rethrowing, so an error does not leave a
#' stale success record. A postsimulation failure can report that its accepted
#' numerical state is retained and retryable through \code{retryPostsim()}.
#'
#' Stable primary condition classes are
#' \code{GEModelR_validation_error}, \code{GEModelR_capability_error},
#' \code{GEModelR_numerical_error}, \code{GEModelR_postsim_error},
#' \code{GEModelR_retryable_postsim_error}, and
#' \code{GEModelR_committed_state_error}. The retryable postsimulation class
#' also inherits from \code{GEModelR_postsim_error}. Set
#' \code{diagnostics = TRUE} in \code{solveModel()} or
#' \code{retryPostsim()} to add residual history, timings, allocation and
#' capability evidence, detailed cleanup, and memory estimates.
#' Both engines check the Euclidean residual relative to the actual right
#' hand side before updating the database. A zero right hand side requires
#' a zero residual. The maximum relative tolerance is \code{2e-7}.
#' Suspicious Matrix LU pivots trigger a second factorization with balanced
#' equations and columns. If the risk persists, check for dependent constraints
#' and inconsistent units. For a small proposed swap, use \code{g$screenClosure()}
#' on the original closure to inspect rank and feasibility.
#'
#' @section Supported high-level options:
#' These options are read by the solver or logical-state serializer. They do
#' not change numerical defaults when unset.
#' \describe{
#'   \item{\code{GEModelR.sparse.lu_order}}{Integer from 0 through 3.
#'     An explicit setting takes precedence over automatic ordering.}
#'   \item{\code{GEModelR.sparse.auto_order}}{Default \code{TRUE}. Matrix
#'     uses order 2 for eligible medium GTAP systems with standard closure
#'     and singleton reduction. Otherwise the default order is 3.}
#'   \item{\code{GEModelR.sparse.cache_positions}}{Default \code{FALSE}.
#'     Cache vectorized layouts and duplicate positions for up to one million
#'     candidate triplets. Coefficients and guards are evaluated at every step.}
#'   \item{\code{GEModelR.sparse.suite_sparse_ordering}}{Reserved SuiteSparse ordering;
#'     SuiteSparse is unavailable in supported installed builds, so this option
#'     does not enable that backend;
#'     default \code{"amd"}. Accepted values are \code{"cholmod"},
#'     \code{"amd"}, \code{"metis"}, \code{"best"}, \code{"natural"}, and
#'     \code{"none"}. \code{"given"} is rejected.}
#'   \item{\code{GEModelR.sparse.structured_residual_tolerance}}{Sparse
#'     relative residual tolerance from zero through \code{2e-7} (default).}
#'   \item{\code{GEModelR.sparse.elimination_pivot_tolerance}}{Pivot
#'     tolerance relative to the largest original coefficient in each
#'     structured elimination block; default \code{1e-12}. Zero pivots
#'     are always rejected.}
#'   \item{\code{GEModelR.sparse.schur_region_batch_size}}{Structured Schur
#'     region batch size; default \code{8}.}
#'   \item{\code{GEModelR.sparse.schur_panel_size}}{Structured Schur panel
#'     size; default \code{64}.}
#'   \item{\code{GEModelR.sparse.schur_restart}}{Structured Schur iterative
#'     solver restart size; default \code{80}.}
#'   \item{\code{GEModelR.sparse.schur_max_iterations}}{Structured Schur
#'     iterative solver iteration limit; default \code{500}.}
#'   \item{\code{GEModelR.sparse.schur_tolerance}}{Structured Schur iterative
#'     solver tolerance. By default the iteration targets \code{1e-12} for
#'     accuracy and the unscaled residual limit is \code{2e-7}. An explicit
#'     setting controls both, subject to the full-system residual check.}
#'   \item{\code{GEModelR.sparse.schur_cpp_threads}}{Requested thread count for
#'     the explicit C++ backend; default \code{1}.}
#'   \item{\code{GEModelR.serialization.max_bytes}}{Maximum logical-state
#'     payload size in bytes; default \code{268435456}.}
#'   \item{\code{GEModelR.serialization.max_elements}}{Maximum logical-state
#'     payload element count; default \code{50000000}.}
#' }
#' The existing \code{memory_budget} argument to \code{solveModel()} overrides
#' the per-instance budget for a solve, while \code{setMemoryBudget(bytes)}
#' sets that instance's budget. No global solver-memory option is defined.
#' Sparse estimates include a reserve for Matrix retries. Sparse LU fill
#' depends on the assembled matrix and ordering. The budget limits estimated
#' allocation and cannot cap process RSS. Structured backends check the
#' budget before assembly and again on the surviving system after elimination.
#' With detailed diagnostics inspect \code{solver_diagnostics$reduced_memory}.
#' Matrix reports \code{lu_order_reason} in \code{capability_evidence}.
#' Only the latest solver payload is retained across integration steps.
#' Residual, capability and cleanup histories remain available.
#' Transaction/fault controls and structural or numerical caches are private
#' implementation details.
#'
#' @name GEModelR-package
#' @aliases GEModelR
#' @docType package
#' @keywords package
#' @useDynLib GEModelR, .registration = TRUE
#' @importFrom Rcpp evalCpp
#' @importFrom methods new
#' @importFrom stats setNames
#' @importFrom utils object.size
"_PACKAGE"
