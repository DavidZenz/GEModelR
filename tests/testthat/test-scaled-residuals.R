test_that("residual acceptance cannot be authorized by an overflowing norm", {
  A = as(Matrix::Diagonal(4L), "generalMatrix")
  rhs = rep(1e308, 4L)
  solution = rhs
  solution[1L] = solution[1L] * (1 - 1e-4)
  candidate = list(backend = "Matrix", solution = solution,
                   coefficient_matrix = A, rhs = rhs)
  metrics = sparse_true_residual(A, solution, rhs)
  expect_equal(metrics$relative_l2, 5e-5, tolerance = 1e-12)
  expect_error(.sparse_accept_candidate(candidate), "exceeds tolerance")
  candidate$solution = rhs
  expect_true(.sparse_accept_candidate(candidate)$accepted)

  # An overflowing absolute norm is honest diagnostic evidence, not a zero
  # relative residual. Acceptance is determined by the finite scaled ratio.
  expect_equal(sparse_relative_l2(rep(1e308, 4), rhs), 1)
  expect_equal(sparse_scaled_l2(rep(1e308, 4)), Inf)
})

test_that("scaled residuals require strict relative accuracy and fail closed", {
  A = as(Matrix::Diagonal(2L), "generalMatrix")
  for (scale in c(0, 1e-300, 1, 1e200)) {
    rhs = c(scale, -scale)
    expect_equal(sparse_true_residual(A, rhs, rhs)$relative_l2, 0)
    expect_equal(sparse_relative_l2(rhs, c(0, 0)), if (scale == 0) 0 else Inf)
    if (scale > 0) expect_equal(sparse_relative_l2(rhs, rhs), 1)
  }
  expect_gt(sparse_scaled_l2(c(1e-300, -1e-300)), 0)
  expect_gt(sparse_relative_l2(1e-300, 1e300), 0)
  for (value in c(NA_real_, NaN, Inf, -Inf)) {
    expect_error(sparse_true_residual(A, c(value, 0), c(0, 0)), "non-finite")
    expect_error(sparse_relative_l2(value, 1), "non-finite")
  }
  candidate = list(backend = "Matrix", solution = c(1e300, 1e-300),
                   coefficient_matrix = A, rhs = c(1e300, 0))
  expect_error(.sparse_accept_candidate(candidate, residual_tolerance = 0),
               "exceeds tolerance")
})

test_that("tiny and zero right hand sides cannot hide inaccurate candidates", {
  A = as(Matrix::Diagonal(2L), "generalMatrix")
  for (s in c(0, 1e-300, 1e-12)) {
    rhs = c(s, -s)
    candidate = list(backend = "Matrix", coefficient_matrix = A, rhs = rhs,
                     solution = rhs + c(max(1e-310, s * 1e-5), 0))
    expect_error(.sparse_accept_candidate(candidate), "residual")
    expect_error(.legacy_check_solution(A, candidate$solution, rhs), "residual")
  }
})

test_that("small Schur blocks reject dependent columns even with a small residual", {
  A = matrix(c(5, 4, 8, 1, 3, 8, 6, 7, 16), 3, byrow = TRUE)
  for (cols in list(1:3, c(2, 3, 1))) {
    block = A[, cols]
    expect_error(sparse_dense_factor(block), "rank-deficient")
    expect_error(.GEModelR_dense_lu_factor(block), "singular|ill-conditioned")
    # Include one local commodity, one regional row and the suspect global block.
    M = Matrix::bdiag(Matrix::Diagonal(2L), Matrix::Matrix(block, sparse = TRUE))
    groups = c(0L, 1L, 2L, 2L, 2L)
    for (delta in c(0, 1e-8)) {
      expect_error(.sparse_exact_schur_solve_reference(
        M, c(1, 2, 35, 22, 57 + delta), groups, groups, 1L, 1L, 2L
      ), "rank-deficient|singular|ill-conditioned")
    }
  }
})

test_that("invalid options and coordinates fail before replacing state", {
  for (engine in c("sparse", "legacy")) {
    m = make_three_region_model(engine)
    m$setShocks(c("tax[north]" = 2))
    before = m$explicitShocks
    expect_error(m$setShocks(c("tax[unknown]" = 1)), "Invalid shock label")
    expect_identical(m$explicitShocks, before)
  }
  m = make_synthetic_model()
  withr::local_options(list(GEModelR.sparse.lu_order = 2.9))
  expect_error(m$estimateMemory("sparse"), "lu_order")
  withr::local_options(list(GEModelR.sparse.lu_order = 3L,
                           GEModelR.sparse.structured_residual_tolerance = 1))
  expect_error(m$estimateMemory("sparse"), "2e-7")
})
