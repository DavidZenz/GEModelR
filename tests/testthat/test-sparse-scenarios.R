test_that("structural emission reuse is local and follows closure and data changes", {
  withr::local_options(list(GEModelR.sparse.cache_positions = TRUE))
  m = make_three_region_model()
  m$setShocks(c('tax["north"]' = 3))
  solve_three_region_once(m, "sparse")
  expect_true(length(m$sparseState$.emission_cache$terms) > 0)
  expect_null(make_three_region_model()$sparseState$.emission_cache)
  m$setShocks(c('tax["north"]' = 2))
  m$solveModel(iter = 1, steps = 1, engine = "sparse", diagnostics = TRUE)
  expect_true(m$lastDiagnostics$emission_cache$layout_hit)
  expect_true(m$lastDiagnostics$emission_cache$aggregation_hit)
  expect_equal(as.numeric(m$data$q[1]), 2)
  m$swapClosure("tax[south]", "q[south]")
  expect_null(m$sparseState$.emission_cache)
  solve_three_region_once(m, "sparse")
  path = tempfile()
  m$saveState(path)
  m$loadState(path)
  expect_null(m$sparseState$.emission_cache)
  solve_three_region_once(m, "sparse")
  m$loadData(three_region_input_data(), engine = "sparse")
  expect_null(m$sparseState$.emission_cache)
})

test_that("cached aggregation tracks changed guards and coefficient cancellation", {
  cache = new.env(parent = emptyenv())
  emit = function(i, x) sparse_aggregate_triplets(i, c(1L, 1L, 1L), x, cache)
  expect_equal(emit(c(2, 1, 2), c(5, 2, -5))$x, 2)
  expect_false(cache$hit)
  expect_equal(emit(c(2, 1, 2), c(5, 3, 5))$x, c(3, 10))
  expect_true(cache$hit)
  expect_equal(emit(c(1, 1, 2), c(5, 3, 5))$x, c(8, 5))
  expect_false(cache$hit)
  expect_error(emit(c(1, 1, 2), c(Inf, 3, 5)), "non-finite")
})

test_that("cross-block swaps keep unmatched coordinates and bound fill", {
  A = Matrix::sparseMatrix(
    i = c(1:5, 3, 2, 5), j = c(1:5, 1, 5, 3), x = c(2:6, 1, 1, 1)
  )
  groups = c(0L, 0L, 1L, 1L, -1L)
  partition = list(row_group = groups, column_group = groups,
                   n_groups = 2L, swap_columns = 1L)
  rhs = as.numeric(A %*% (1:5))
  result = sparse_exact_structured_solve(A, rhs, partition)
  expect_equal(result$solution, 1:5, tolerance = 1e-10)
  stage = result$stage_diagnostics[[1]]
  expect_equal(stage$unmatched_groups, 1)
  expect_equal(stage$eliminated_dimension, 3)
  expect_gt(stage$estimated_product_bytes, 0)
  partition$product_budget = 1
  expect_error(sparse_exact_structured_solve(A, rhs, partition), "memory budget")
})

test_that("Matrix auto ordering respects eligibility and explicit controls", {
  index = list(
    endogenous_count = 40168L,
    sets = list(reg = list(values = 1:16), comm = list(values = 1:6)),
    variable_by_name = setNames(1:6, c("qxs", "pfob", "pmds", "pca", "qtmfsd", "walraslack")),
    closure_names = .gtap_standard_variables()
  )
  withr::local_options(list(GEModelR.sparse.lu_order = NULL,
                            GEModelR.sparse.auto_order = TRUE))
  expect_identical(.sparse_matrix_order(index, 154731, "auto"), 2L)
  expect_identical(.sparse_matrix_order(index, 154731, "off"), 3L)
  expect_identical(.sparse_matrix_order(index, 180000, "auto"), 3L)
  expect_identical(.sparse_matrix_order(index, 173349, "auto"), 2L)
  expect_identical(.sparse_matrix_order(index, 171200, "auto"), 3L)
  newer = index
  for (shape in list(c(16, 6), c(17, 6), c(19, 5), c(22, 4), c(23, 4))) {
    newer$sets$reg$values = seq_len(shape[1])
    newer$sets$comm$values = seq_len(shape[2])
    newer$endogenous_count = 42810L
    choice = .sparse_order_decision(newer, 186594, "auto")
    expect_identical(choice$lu_order, 2L)
    expect_match(choice$lu_order_reason, "4.30")
  }
  newer$sets$reg$values = 1:21
  expect_identical(.sparse_matrix_order(newer, 186594, "auto"), 3L)
  newer = index
  newer$closure_names = newer$closure_names[-1L]
  expect_identical(.sparse_matrix_order(newer, 173349, "auto"), 3L)
  index$swaps = list(column = 1L)
  expect_identical(.sparse_matrix_order(index, 154731, "auto"), 3L)
  index$swaps = NULL
  options(GEModelR.sparse.auto_order = FALSE)
  expect_identical(.sparse_matrix_order(index, 154731, "auto"), 3L)
  options(GEModelR.sparse.lu_order = 1L)
  expect_identical(.sparse_matrix_order(index, 154731, "auto"), 1L)
  expect_identical(.sparse_order_decision(index, 173349, "auto")$lu_order_reason,
                   "explicit")
})

test_that("Schur panels cover each global column once across batches", {
  # Two local rows, two regional blocks of different sizes, three global rows.
  # Each panel width below splits the global columns in a different place.
  group = rep(0:3, c(2L, 3L, 2L, 3L))
  dense = diag(12, 10) + matrix(sin(seq_len(100L)), 10)
  A = Matrix::Matrix(dense, sparse = TRUE)
  rhs = seq_len(nrow(A))
  expected = solve(dense, rhs)
  for (size in c(1L, 2L, 3L, 6L)) {
    trial = sparse_exact_schur_solve(
      A, rhs, group, group, 1L, 2L, 3L,
      panel_size = size, region_batch_size = if (size == 6L) 2L else 1L,
      tolerance = 1e-10
    )
    expect_true(trial$converged)
    expect_equal(trial$solution, expected, tolerance = 1e-9)
  }
})

test_that("a surviving cross-commodity swap keeps Schur groups independent", {
  # The first column couples two commodities. Its paired equation and
  # column need to move to the global block without changing the solution.
  group = rep(0:3, each = 2L)
  dense = diag(3, 8)
  dense[3, 1] = 2
  dense[1, 5] = 1
  dense[5, 3] = 1
  dense[8, 2] = 1
  A = Matrix::Matrix(dense, sparse = TRUE)
  rhs = as.numeric(A %*% (1:8))
  partition = list(
    row_group = rep(-1L, 8), column_group = rep(-1L, 8), n_groups = 1L,
    external = list(row_group = group, column_group = group,
                    commodity_count = 2L, region_count = 1L, global_group = 3L)
  )
  memory = function(p) sparse_schur_memory(p, "StructuredSchurFGMRES")
  before = memory(partition)
  expect_error(sparse_exact_structured_solve(A, rhs, partition,
    reduced_solver = "schur"), "coupled")
  partition$swap_columns = 1L
  expect_gt(memory(partition)$dense_matrix_bytes, before$dense_matrix_bytes)
  result = sparse_exact_structured_solve(A, rhs, partition, reduced_solver = "schur")
  expect_equal(result$solution, 1:8, tolerance = 1e-9)
  expect_equal(result$reduced_diagnostics$global_swap_pairs, 1)
  expect_equal(result$reduced_diagnostics$iteration_tolerance, 1e-12)
  withr::local_options(list(GEModelR.sparse.schur_tolerance = 1e-8))
  tuned = sparse_exact_structured_solve(A, rhs, partition, reduced_solver = "schur")
  expect_equal(tuned$reduced_diagnostics$iteration_tolerance, 1e-8)
  options(GEModelR.sparse.schur_tolerance = c(1e-5, 1e-7))
  expect_error(sparse_exact_structured_solve(A, rhs, partition,
    reduced_solver = "schur"), "positive finite")
})

test_that("Schur elimination measures reduced errors in original RHS units", {
  # Removing row 1 grows the RHS norm by three orders of magnitude.
  group = rep(0:2, each = 2L)
  dense = diag(7)
  dense[2, 1] = 1000
  dense[4, 2] = 1
  dense[6, 4] = 1
  A = Matrix::Matrix(dense, sparse = TRUE)
  rhs = c(1, rep(0, 6L))
  local = c(0L, rep(-1L, 6L))
  partition = list(
    row_group = local, column_group = local, n_groups = 1L,
    external = list(row_group = c(0L, group), column_group = c(0L, group),
                    commodity_count = 1L, region_count = 1L, global_group = 2L)
  )
  withr::local_options(list(GEModelR.sparse.schur_tolerance = 2e-7,
                            GEModelR.sparse.structured_residual_tolerance = 2e-7))
  result = sparse_exact_structured_solve(A, rhs, partition, reduced_solver = "schur")
  expect_lte(result$reduced_diagnostics$reduced_tolerance, 2e-10)
  expect_lt(sparse_true_residual(A, result$solution, rhs)$relative_l2, 2e-7)
  expect_equal(result$solution, solve(dense, rhs), tolerance = 1e-9)
})

test_that("cached equation layouts reevaluate changing guards on every solve", {
  path = withr::local_tempfile(fileext = ".tab")
  writeLines(c(
    "Set reg (a,b);", "Coefficient (all,r,reg) gate(r);",
    'Read gate from file base header "FLAG";',
    "Variable (change)(all,r,reg) tax(r);",
    "Variable (change)(all,r,reg) q(r);",
    "Equation change (all,r,reg) q(r) = IF[gate(r) gt 0,2 * tax(r),tax(r)];",
    "Update (all,r,reg)(change) gate(r) = tax(r);"
  ), path)
  run = function(cache, vectorize) {
    withr::local_options(list(GEModelR.sparse.cache_positions = cache,
                              GEModelR.sparse.vectorized = vectorize))
    m = GEModel$new()
    m$loadTablo(path)
    m$setClosure("tax")
    m$loadData(list(base = list(flag = c(1, -1))), "sparse")
    lapply(c(-2, 2, -3, 4), function(x) {
      m$setShocks(c("tax[a]" = x, "tax[b]" = -x))
      m$solveModel(iter = 1, steps = 1, engine = "sparse", diagnostics = TRUE)
      list(q = m$data$q, gate = m$data$gate)
    })
  }
  reference = run(FALSE, FALSE)
  expect_equal(as.numeric(reference[[1]]$q), c(-4, 2))
  expect_equal(as.numeric(reference[[2]]$q), c(2, -4))
  expect_equal(run(FALSE, TRUE), reference)
  expect_equal(run(TRUE, TRUE), reference)
})

test_that("invalid budgets cannot silently clear the current guard", {
  m = make_three_region_model()
  m$setMemoryBudget(1)
  for (x in list(NaN, Inf, 0, -1, TRUE, "1", c(1, 2), 1+1i, factor("20"))) {
    expect_error(m$setMemoryBudget(x), "positive")
    expect_identical(m$memoryBudget, 1)
  }
  expect_error(solve_three_region_once(m), "above the configured")
  for (x in list(NULL, NA, NA_real_, NA_integer_, numeric())) {
    m$setMemoryBudget(1)
    m$setMemoryBudget(x)
    expect_length(m$memoryBudget, 0L)
  }
})

test_that("invalid LU orders and thread counts fail before truncation", {
  m = make_three_region_model()
  withr::local_options(GEModelR.sparse.lu_order = NULL)
  for (x in list(2.9, -0.9, c(2, 1), TRUE, "2", NaN, Inf, 1+1i, matrix(2))) {
    options(GEModelR.sparse.lu_order = x)
    expect_error(solve_three_region_once(m), "integer from 0 to 3")
    expect_error(.sparse_schur_cpp_require_impl(threads = x), "thread count")
    expect_length(m$solution, 0L)
  }
  for (x in 0:3) {
    options(GEModelR.sparse.lu_order = as.numeric(x))
    solve_three_region_once(m)
    expect_equal(m$lastDiagnostics$capability_evidence$lu_order, x)
  }
})
