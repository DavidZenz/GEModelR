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

test_that("BTF rank and back substitution tolerate changes of units", {
  # A singleton depends on the rescaled block. Both its equation and
  # the answer in original units would be wrong if we solved B y = b.
  A = Matrix::sparseMatrix(
    i = c(1L, 1L, 2L, 3L, 2L, 3L), j = c(1L, 2L, 2L, 2L, 3L, 3L),
    x = c(1, 3, 2, 1, 1, 2)
  )
  x = c(4, -1, 3)
  b = as.numeric(A %*% x)
  for (order in 0:3) {
    for (unit in c(1e-14, 1e14)) {
      for (row in c(TRUE, FALSE)) {
        r = c(1, 1, if (row) unit else 1)
        cscale = c(1, 1, if (row) 1 else unit)
        M = Matrix::Diagonal(x = r) %*% A %*% Matrix::Diagonal(x = cscale)
        before = M@x
        expect_true(sparse_btf_solve(M, NULL, order))
        y = sparse_btf_solve(M, b * r, order)
        expect_equal(y * cscale, x, tolerance = 1e-12)
        expect_lt(sparse_true_residual(M, y, b * r)$relative_l2, 1e-12)
        expect_identical(M@x, before)
      }
    }
  }
})

test_that("BTF rejects lost coefficients and unresolved rank defects", {
  M = Matrix::sparseMatrix(i = c(1L, 2L, 1L, 2L), j = c(1L, 1L, 2L, 2L),
                           x = c(1, 1, 1, 1 + 1e-14))
  expect_error(.checked_block_lu(M, 3L), class = "GEModelR_weak_block_pivot")
  expect_length(M@factors, 0L)
  for (rhs in list(NULL, c(0, 0), c(2, 2))) {
    expect_error(sparse_btf_solve(M, rhs), "Equilibrated LU failed")
    singular = M
    singular@x[] = 1
    expect_error(sparse_btf_solve(singular, rhs), "BTF factorization failed")
  }
  M@x = c(1e300, 1, 1e-300, 2)
  expect_error(sparse_btf_solve(M, NULL), "lost a coefficient")
  M@x = c(1e308, 1, 1e308, 2)
  expect_error(.sparse_equilibrate(M), "Invalid row scale")
  for (invalid in c(Inf, NaN, NA_real_)) {
    M@x = c(1, 1, 1, invalid)
    expect_error(sparse_btf_solve(M, NULL), "BTF factorization failed")
    # Non-finite couplings are invalid even outside diagonal blocks.
    M@x = c(1, 0, invalid, 1)
    expect_error(sparse_btf_solve(Matrix::drop0(M), NULL), "non-finite")
  }
})

test_that("BTF progress shows both pivot checks only when requested", {
  M = Matrix::sparseMatrix(i = c(1L, 2L, 1L, 2L), j = c(1L, 1L, 2L, 2L),
                           x = c(2, 1e-14, 1, 2e-14))
  withr::local_options(list(GEModelR.sparse.schur_progress = FALSE))
  expect_silent(sparse_btf_solve(M, NULL))
  withr::local_options(list(GEModelR.sparse.schur_progress = TRUE))
  messages = character()
  withCallingHandlers(sparse_btf_solve(M, NULL), message = function(m) {
    messages <<- c(messages, conditionMessage(m))
    invokeRestart("muffleMessage")
  })
  expect_true(any(grepl("rejected pivot", messages)))
  expect_true(any(grepl("passed after equilibration with pivot", messages)))
})

test_that("Schur scaling uses column norms of the row-scaled matrix", {
  # Independent row and column sums of A would produce a 1e-14 pivot
  # inside the commodity block, despite four nonsingular BTF singletons.
  A = methods::as(Matrix::Diagonal(x = c(1e14, 1, 2, 4)), "generalMatrix")
  original = A@x
  scaled = .sparse_equilibrate(A)
  expect_equal(Matrix::diag(scaled$matrix), rep(1, 4))
  expect_identical(A@x, original)
  groups = c(0L, 0L, 1L, 2L)
  result = sparse_exact_schur_solve(A, c(1, 1, 2, 4), groups, groups, 1L, 1L)
  expect_true(result$converged)
  expect_equal(result$solution * original, c(1, 1, 2, 4), tolerance = 1e-12)
  expect_lt(result$diagnostics$true_relative_residual, 1e-12)
  rows = c(1e-13, 2, 3, 4)
  columns = c(0.5, 1, 2, 3)
  custom = .sparse_equilibrate(A, rows, columns)
  expect_equal(Matrix::diag(custom$matrix), original * rows * columns)
  expect_error(.sparse_equilibrate(A, c(1, 2)), "Invalid row scale")
  expect_error(.sparse_equilibrate(A, rows, c(1, 1, NA, 1)), "Invalid column scale")
})

test_that("updated Schur blocks use their own scales for vectors and panels", {
  on.exit(.sparse_cpp_release_live_factors(), add = TRUE)
  A = matrix(c(2, 1, 1, 2), 2)
  x = matrix(c(1, 3, 4, -1), 2)
  rows = c(1e-14, 1)
  columns = c(1, 1e14)
  block = t(columns * t(A * rows))
  rhs = (A %*% x) * rows
  for (build in list(sparse_dense_factor, .sparse_cpp_dense_factor)) {
    f = .schur_dense_factor(block, "regional block", build)
    panel = sparse_exact_schur_solve_factor(f, rhs)
    single = sparse_exact_schur_solve_factor(f, rhs[, 1L])
    expect_equal(panel * columns, x, tolerance = 1e-12)
    expect_equal(as.numeric(single) * columns, x[, 1L], tolerance = 1e-12)
    expect_error(sparse_exact_schur_solve_factor(f, 1), "Incompatible")
    for (delta in c(0, 1e-14)) {
      near = matrix(c(1, 1, 1, 1 + delta), 2L)
      expect_error(.schur_dense_factor(near, "regional block", build),
                   "rank-deficient|singular|Singular")
    }
    expect_error(.schur_dense_factor(diag(c(1, 0)), "regional block", build),
                 "Singular")
    lost = matrix(c(1e300, 1, 1e-300, 2), 2)
    expect_error(.schur_dense_factor(lost, "regional block", build),
                 "lost a coefficient")
  }
})

test_that("BTF reports the pivot after mapping equation and variable indices", {
  index = list(
    sets = list(a = list(values = c("a1", "a2")),
                b = list(values = c("b1", "b2", "b3"))),
    equations = list(list(name = "e", row_start = 1L, row_end = 6L,
                          domains = list(list(set = "a"), list(set = "b")))),
    variables = list(list(name = "x", sets = c("a", "b"), lengths = c(2L, 3L),
                          exogenous = FALSE, endo_start = 1L, n = 6L)),
    column_order = c(2L, 1L, 3:6)
  )
  expect_identical(.btf_pivot_labels(index, 4L, 1L),
                   list(equation = 'e["a2","b1"]', variable = 'x["a2","b1"]'))
  index$swaps = list(column = 2L, labels = 'a["a2"]')
  index$equations[[1L]]$domains[[2L]]$predicate = TRUE
  expect_identical(.btf_pivot_labels(index, 4L, 1L),
                   list(equation = "e[qualified row 4]", variable = 'a["a2"]'))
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
