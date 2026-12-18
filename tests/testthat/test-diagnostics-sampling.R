test_that("heap byte sampling includes R node storage", {
  observed = sparse_gc_bytes()
  reference = sum(gc()[, 2L]) * 1024^2
  # The reported MiB are rounded; allow small allocations by the assertion
  # machinery between samples, without treating node cells as vector cells.
  expect_lt(abs(observed - reference), 2 * 1024^2)
  expect_true(is.finite(observed) && observed > 0)
})

test_that("diagnostics reuse accurate phase samples and retain their peak", {
  model = make_synthetic_model()
  model$setShocks(setNames(1, "a[r1]"))
  calls = 0L
  samples = c(20, 35, 25, 30) * 1024^2
  testthat::with_mocked_bindings({
    model$solveModel(iter = 1, steps = 1, engine = "sparse", postsim = FALSE,
                     backend = "Matrix", diagnostics = TRUE, output = "compact")
  }, sparse_gc_bytes = function() {
    calls <<- calls + 1L
    samples[[calls]]
  }, .package = "GEModelR")
  expect_identical(calls, 4L)
  expect_identical(model$lastDiagnostics$peak_gc_bytes, max(samples))
  phase = model$lastDiagnostics$phase_allocations
  expect_identical(names(phase), c("matrix_seconds", "factor_solve_seconds",
                                  "update_seconds", "matrix_alloc_bytes",
                                  "factor_solve_alloc_bytes", "update_alloc_bytes"))
  expect_identical(phase$matrix_alloc_bytes, 15 * 1024^2)
  expect_identical(phase$factor_solve_alloc_bytes, 0)
  expect_identical(phase$update_alloc_bytes, 5 * 1024^2)
  expect_equal(model$solution, c(1, 0), tolerance = 1e-12)
  testthat::with_mocked_bindings({
    model$solveModel(iter = 1, steps = 1, engine = "sparse", postsim = FALSE,
                     backend = "Matrix", diagnostics = FALSE, output = "compact")
  }, sparse_gc_bytes = function() stop("Unexpected diagnostic sampling"),
  .package = "GEModelR")
  expect_identical(names(model$lastDiagnostics), .gemodelr_diagnostics_fields)
})
