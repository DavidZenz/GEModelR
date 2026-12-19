test_that("Schur budgets include dense blocks, factors and simultaneous work", {
  partition = list(external = list(row_group = c(0L, rep(1L, 768), 2L),
    commodity_count = 1L, region_count = 1L, global_group = 2L))
  for (backend in c("StructuredSchurFGMRES", "StructuredSchurFGMRESCpp")) {
    bytes = sparse_schur_memory(partition, backend)
    expect_gte(bytes$dense_matrix_bytes, 8 * 768^2)
    expect_gte(bytes$dense_factor_bytes, 8 * 768^2)
    expect_gt(bytes$dense_workspace_bytes, 0)
    expect_gt(bytes$worker_workspace_bytes, 0)
    expect_gt(bytes$sparse_factor_scratch_bytes, 0)
    expect_error(sparse_check_budget(
      list(estimated_peak_bytes = sum(unlist(bytes))), 2 * 1024^2),
      "above the configured")
  }
  # Original commodity groups can contain rows removed by earlier stages.
  # Their bounded native scratch is linear, not a dense factor of that size.
  partition$external$row_group = c(rep(0L, 20000L), 1L, 2L)
  bytes = sparse_schur_memory(partition, "StructuredSchurFGMRESCpp")
  expect_equal(bytes$sparse_factor_scratch_bytes, 280 * 20000)
})

test_that("public Schur memory guards reject known dense storage before assembly", {
  path = tempfile(fileext = ".tab")
  on.exit(unlink(path), add = TRUE)
  writeLines(c("set comm (c1);", "set reg (r1);",
    sprintf("set item (%s);", paste0("i", 1:768, collapse = ",")),
    "variable (all,c,comm)(all,r,reg)(change) x(c,r);",
    "variable (all,i,item)(all,r,reg)(change) y(i,r);",
    "variable (change) z;", "variable (all,c,comm)(all,r,reg) a(c,r);",
    "variable (all,i,item)(all,r,reg) b(i,r);", "variable d;",
    "equation ex (all,c,comm)(all,r,reg) x(c,r) = a(c,r);",
    "equation ey (all,i,item)(all,r,reg) y(i,r) = b(i,r);",
    "equation ez z = d;"), path)
  model = GEModel$new()
  model$loadTablo(path)
  model$setClosure(c("a", "b", "d"))
  model$loadData(list(), engine = "sparse")
  model$setShocks(c("a[c1,r1]" = 1, "b[i1,r1]" = 1, "d[]" = 1))
  partition = function(index, state) list(stages = list(NULL),
    external = sparse_external_block_partition(index, state))
  generic = model$estimateMemory("sparse", FALSE)
  before = model$lastDiagnostics
  reported = with_mocked_bindings(
    model$estimateMemory("sparse", FALSE, backend = "StructuredSchurFGMRESCpp"),
    sparse_gtap_elimination_partition = partition, .package = "GEModelR")
  expect_identical(model$lastDiagnostics, before)
  expect_gt(reported$estimated_peak_bytes, generic$estimated_peak_bytes)
  expect_error(model$estimateMemory("sparse", FALSE, backend = "missing"),
               class = "GEModelR_validation_error")
  estimate = NULL
  check = sparse_check_budget
  with_mocked_bindings(
    expect_error(model$solveModel(iter = 1, steps = 1, engine = "sparse",
      postsim = FALSE, backend = "StructuredSchurFGMRESCpp",
      memory_budget = 2 * 1024^2), "above the configured"),
    sparse_gtap_elimination_partition = partition,
    sparse_check_budget = function(value, budget) {
      estimate <<- value
      check(value, budget)
    }, .package = "GEModelR")
  expect_gte(estimate$estimated_peak_bytes, 16 * 768^2)
  expect_identical(estimate$estimated_peak_bytes, reported$estimated_peak_bytes)
  expect_identical(estimate$estimated_schur_bytes, reported$estimated_schur_bytes)
  expect_false(isTRUE(model$lastDiagnostics$accepted_numerical_state))
})

test_that("assembled matrices are no longer retained during simulation updates", {
  observed = FALSE
  old = options(GEModelR.transaction.fault = function(phase, context) {
    if (phase != "simulation-update") return(invisible(NULL))
    for (frame in sys.frames()) {
      if (!exists("emitted", frame, inherits = FALSE)) next
      if (!exists("coefficient_matrix", frame, inherits = FALSE)) next
      observed <<- TRUE
      expect_null(get("emitted", frame)$A)
      expect_null(get("coefficient_matrix", frame))
    }
  })
  on.exit(options(old), add = TRUE)
  model = make_synthetic_model()
  model$setShocks(c("a[r1]" = 1))
  model$solveModel(iter = 1, steps = 1, engine = "sparse", postsim = FALSE)
  expect_true(observed)
})

test_that("structural cache survives transactions but never retains factors", {
  model = make_cpp_structured_model()
  partition = function(index, state) list(stages = list(NULL),
    external = sparse_external_block_partition(index, state))
  solve = function(model) with_mocked_bindings(
    model$solveModel(iter = 1, steps = 1, engine = "sparse", postsim = FALSE,
      backend = "StructuredSchurFGMRESCpp", diagnostics = TRUE, output = "compact"),
    sparse_gtap_elimination_partition = partition, .package = "GEModelR")
  solve(model)
  expect_equal(model$lastDiagnostics$native$structural_cache_misses, 1L)
  fresh = unserialize(serialize(model, NULL))
  solve(model)
  solve(fresh)
  expect_equal(model$lastDiagnostics$native$structural_cache_hits, 1L)
  expect_equal(model$lastDiagnostics$native$numeric_refactorizations, 1L)
  expect_equal(model$solution, fresh$solution, tolerance = 1e-12)
  expect_false(contains_external_pointer(model$sparseState$.solver_cache))
  model$setClosure(model$closure)
  expect_length(model$sparseState$.solver_cache, 0L)
  solve(model)
  expect_equal(model$lastDiagnostics$native$structural_cache_misses, 1L)
})

test_that("requested detailed reference diagnostics retain their solution field", {
  model = make_cpp_structured_model()
  partition = function(index, state) list(stages = list(NULL),
    external = sparse_external_block_partition(index, state))
  with_mocked_bindings(
    model$solveModel(iter = 1, steps = 1, engine = "sparse", postsim = FALSE,
      backend = "StructuredSchurFGMRES", diagnostics = TRUE, output = "compact"),
    sparse_gtap_elimination_partition = partition, .package = "GEModelR")
  expect_length(model$lastDiagnostics$solver_diagnostics$solution,
                 length(model$solution))
  expect_true(all(is.finite(model$lastDiagnostics$solver_diagnostics$solution)))
})

test_that("multi-step diagnostics retain the most recent solve and all residuals", {
  model = make_cpp_structured_model()
  partition = function(index, state) list(stages = list(NULL),
    external = sparse_external_block_partition(index, state))
  step = sparse_solve_one_step
  calls = 0L
  previous = NULL
  with_mocked_bindings(
    model$solveModel(iter = 2L, steps = c(1L, 3L), engine = "sparse",
      postsim = FALSE, backend = "StructuredSchurFGMRES", diagnostics = TRUE,
      output = "compact"),
    sparse_gtap_elimination_partition = partition,
    sparse_solve_one_step = function(...) {
      current = step(...)
      calls <<- calls + 1L
      previous <<- current$solver_diagnostics
      current
    }, .package = "GEModelR")
  expect_equal(calls, 8L)
  expect_length(model$lastDiagnostics$true_residual_history, calls)
  expect_length(previous$solution, length(model$solution))
  expect_identical(model$lastDiagnostics$solver_diagnostics, previous)
  expect_true(all(is.finite(previous$solution)))
})

test_that("a second memory check uses surviving rows and promoted global pairs", {
  p = list(external = list(row_group = c(0L, rep(1L, 10), 2L),
    commodity_count = 1L, region_count = 1L, global_group = 2L),
    swap_columns = c(2L, 3L))
  be = "StructuredSchurFGMRES"
  initial = sparse_schur_memory(p, be)
  p$preflight = list(backend = be, estimated_schur_bytes = initial,
    estimated_peak_bytes = 1e5 + sum(unlist(initial)),
    estimated_factor_workspace_bytes = 1e5, budget_bytes = 1e6)
  rows = c(0L, 1L, 2L, 2L)
  A = Matrix::Diagonal(4L)
  records = list(list(A = A, rhs = 1:4, n_groups = 1L), list(A = A, rhs = 1:4))
  final = .sparse_reduced_memory(p, records, A, 1:4, rows)
  expect_identical(final$stage, "post-elimination")
  expect_equal(final$estimated_schur_bytes$dense_matrix_bytes, 8 * (1 + 4))
  expect_gte(final$reconstruction_bytes, as.numeric(object.size(records[[2]])))
  expect_lt(final$estimated_peak_bytes, p$preflight$estimated_peak_bytes)
  p$preflight$budget_bytes = final$estimated_peak_bytes - 1
  expect_error(.sparse_reduced_memory(p, records, A, 1:4, rows), "post-elimination")
  p$preflight$budget_bytes = final$estimated_peak_bytes
  expect_equal(.sparse_reduced_memory(p, records, A, 1:4, rows)$estimated_peak_bytes,
               final$estimated_peak_bytes)
})

test_that("Matrix estimates reserve space for scaled retries and disclose ordering", {
  model = make_three_region_model()
  withr::local_options(list(GEModelR.sparse.lu_order = 2L))
  estimate = model$estimateMemory("sparse", FALSE)
  expect_true(estimate$factor_fill_uncertain)
  expect_gt(estimate$estimated_retry_bytes, estimate$estimated_factor_workspace_bytes)
  expect_identical(estimate$ordering, "explicit 2")
  expect_identical(estimate$stage, "preflight")
  withr::local_options(list(GEModelR.sparse.cache_positions = 1))
  expect_error(model$estimateMemory("sparse", FALSE), "cache_positions")
})

test_that("loadTablo shares parsed statements and keeps the sparse fallback", {
  parser = tabloToStatements
  count = 0L
  counted = function(...) {
    count <<- count + 1L
    parser(...)
  }
  m = GEModel$new()
  path = three_region_fixture_path()
  with_mocked_bindings(m$loadTablo(path), tabloToStatements = counted,
                       .package = "GEModelR")
  expect_identical(count, 1L)
  n = GEModel$new()
  with_mocked_bindings(n$loadTablo(path), tabloToStatements = counted,
                       processTablo = function(...) stop("legacy unavailable"),
                       .package = "GEModelR")
  expect_identical(count, 2L)
  expect_identical(m$tabloStatements, n$tabloStatements)
  expect_identical(m$sparseSpec, n$sparseSpec)
})

test_that("a structured estimate explains when a model has no matching blocks", {
  model = make_three_region_model()
  estimate = model$estimateMemory()
  for (backend in c("StructuredSchur", "StructuredSchurFGMRES")) {
    expect_no_warning(expect_error(
      model$estimateMemory(backend = backend), "No matching structured.*Matrix"
    ))
  }
  expect_identical(model$estimateMemory(), estimate)
})
