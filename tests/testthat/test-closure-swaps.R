test_that("a missing shock label cannot silently change the scenario", {
  for (engine in c("sparse", "legacy")) {
    m = make_three_region_model(engine)
    m$setShocks(c("tax[south]" = 2))
    before = m$explicitShocks
    for (bad in c("", "  ", NA_character_)) {
      expect_error(
        m$setShocks(setNames(c(1, 4), c("tax[north]", bad))),
        "coordinate label"
      )
      expect_identical(m$explicitShocks, before)
      expect_error(m$swapClosure("tax[south]", "q[south]"), "nonzero")
    }
    m$setShocks(setNames(c(1, 0, NA), c("tax[north]", NA_character_, "")))
    expect_identical(m$explicitShocks$labels, "tax[north]")
  }
})

test_that("both engines support partial closures and restore swapped state", {
  for (engine in c("sparse", "legacy")) {
    m = make_three_region_model(engine)
    m$swapClosure('tax["south"]', 'q["south"]')
    m$setShocks(c('tax["north"]' = 4, 'q["south"]' = 3))
    solve_three_region_once(m, engine)
    expect_equal(unname(as.numeric(m$solution['tax["south"]'])), 2, tolerance = 1e-10)
    expect_equal(unname(as.numeric(m$solution['q["north"]'])), 4, tolerance = 1e-10)
    path = tempfile(fileext = ".rds")
    m$saveState(path)
    expect_identical(readRDS(path)$schema_version, 2L)
    restored = GEModel$new()
    restored$loadState(path)
    expect_equal(restored$solution, m$solution)
    restored$setShocks(c('q["south"]' = 6))
    solve_three_region_once(restored, engine)
    expect_equal(as.numeric(restored$solution['tax["south"]']), 4, tolerance = 1e-10)
    restored$setClosure("tax")
    expect_length(restored$.closureSwaps, 0)
    expect_length(restored$explicitShocks$labels, 0)
  }
})

test_that("a batch of quoted members resolves like separate coordinate lookups", {
  m = make_three_region_model()
  m$swapClosure("tax[east]", "q[east]")
  index = m$sparseIndex
  labels = rep(c('tax["south"]', 'tax["north"]', 'tax["east"]'), 12L)
  actual = .closure_quoted_batch(labels, index)
  expect_false(is.null(actual))
  parts = lapply(labels, .closure_coordinates, index = index)
  for (field in names(actual)) {
    expect_identical(actual[[field]], unlist(lapply(parts, `[[`, field)))
  }
  expect_null(.closure_quoted_batch(rep("tax[1]", 32L), index))
  for (item in c('tax["1"]', 'tax["zzz"]', 'tax["SOUTH"]', 'q["east"]',
                 'tax["north","east"]', 'tax["north",""]', 'tax["north"] ')) {
    expect_null(.closure_quoted_batch(c(labels, item), index))
  }
  m$explicitShocks = list(labels = labels, values = seq_along(labels))
  expect_error(sparse_resolve_shocks(m, m$sparseState, index), "not in")
  m$explicitShocks$values[seq(3, length(labels), by = 3)] = rep(c(7, -7), 6)
  resolved = sparse_resolve_shocks(m, m$sparseState, index)
  expect_identical(resolved$labels, labels[1:2])
  expect_equal(resolved$values, c(210, 222))
})

test_that("closure changes validate the entire batch before mutation", {
  for (engine in c("sparse", "legacy")) {
    m = make_three_region_model(engine)
    m$setShocks(c('tax["north"]' = 1))
    expect_error(m$setClosure('q["east"]'), "swapClosure")
    expect_error(m$swapClosure(c("tax[south]", "tax[north]"),
                               c("q[south]", "q[north]")), "nonzero")
    expect_error(m$swapClosure("tax[south]", "q[west]"), "resolve")
    expect_error(m$swapClosure("q[south]", "tax[south]"), "currently")
    expect_error(m$swapClosure("tax[north]", "tax[north]"), "Duplicate")
    expect_length(m$.closureSwaps, 0)
    m$setShocks(NULL)
    m$swapClosure(c("tax[south]", "tax[north]"), c("q[south]", "q[north]"))
    m$swapClosure("q[south]", "tax[south]")
    expect_identical(m$.closureSwaps$endo, 'tax["north"]')
    m$swapClosure("q[north]", "tax[north]")
    expect_length(m$.closureSwaps, 0)
  }
})

test_that("scalar assembly and vectorization agree under partial closure", {
  run = function(vectorized) {
    withr::local_options(list(GEModelR.sparse.vectorized = vectorized))
    m = make_three_region_model()
    m$swapClosure("tax[2]", "q[2]")
    m$setShocks(c('q["south"]' = 3, 'tax["east"]' = 5))
    m$solveModel(iter = 2, steps = c(1, 2), engine = "sparse", postsim = TRUE)
    expect_equal(as.numeric(m$data$q[1:2]), c(0, 3), tolerance = 1e-10)
    expect_gt(m$data$q[3], 9)
    path = tempfile()
    m$saveState(path)
    payload = readRDS(path)
    payload$swaps$exo = "q[bad]"
    saveRDS(payload, path)
    before = m$solution
    expect_error(m$loadState(path), "resolve")
    expect_identical(before, m$solution)
    m$solution
  }
  expect_equal(run(TRUE), run(FALSE))
})

test_that("a reload drops only shocks on retired swapped coordinates", {
  for (engine in c("sparse", "legacy")) {
    m = make_three_region_model(engine)
    m$swapClosure("tax[south]", "q[south]")
    m$setShocks(c('tax["north"]' = 2, 'q["south"]' = 3))
    m$loadData(three_region_input_data(), engine)
    expect_length(m$.closureSwaps, 0)
    expect_identical(m$explicitShocks$labels, 'tax["north"]')
    solve_three_region_once(m, engine)
    expect_equal(as.numeric(m$solution), c(2, 0, 0))
  }
})

test_that("a cancelled shock cannot block a later swap or checkpoint", {
  for (engine in c("sparse", "legacy")) {
    m = make_three_region_model(engine)
    m$setShocks(c('tax["south"]' = 3, "TAX[ south ]" = -3,
                  'tax["north"]' = 4))
    m$swapClosure("tax[south]", "q[south]")
    solve_three_region_once(m, engine)
    expect_equal(unname(m$solution['tax["south"]']), 0)
    path = withr::local_tempfile()
    m$saveState(path)
    expect_identical(readRDS(path)$shocks$labels, 'tax["north"]')
    n = GEModel$new()
    n$loadState(path)
    solve_three_region_once(n, engine)
    expect_equal(n$solution, m$solution)
  }
})

test_that("a checkpoint takes the live shock source before and after solves", {
  for (engine in c("sparse", "legacy")) {
    m = make_three_region_model(engine)
    m$setClosure(c("TAX", "tax"))
    expect_identical(m$closure, "tax")
    path = withr::local_tempfile()
    m$saveState(path)
    n = GEModel$new()
    n$loadState(path)
    expect_length(n$explicitShocks$labels, 0)
    m$swapClosure("tax[south]", "q[south]")
    m$saveState(path)
    n$loadState(path)
    expect_identical(n$.closureSwaps, m$.closureSwaps)
    for (value in c(3, 6, 0)) {
      m$variableValues = list(q = three_region_shock_array(c(0, value, 0)))
      m$saveState(path)
      n$loadState(path)
      solve_three_region_once(n, engine)
      solve_three_region_once(m, engine)
      expect_equal(n$solution, m$solution)
      expect_equal(unname(n$solution['tax["south"]']), value / 1.5)
    }
  }
})

test_that("a bad shock cannot replace a restorable checkpoint", {
  for (engine in c("sparse", "legacy")) {
    m = make_three_region_model(engine)
    m$swapClosure("tax[south]", "q[south]")
    path = withr::local_tempfile()
    m$setShocks(c("q[south]" = 3))
    m$saveState(path)
    before = readRDS(path)
    m$setShocks(c("tax[south]" = 3))
    expect_error(m$saveState(path), "closure")
    expect_identical(readRDS(path), before)
    m$setShocks(c("q[south]" = 1e308, 'Q["south"]' = 1e308))
    expect_error(m$saveState(path), "finite")
    expect_identical(readRDS(path), before)
  }
})

test_that("numeric positions and quoted numeric members differ in both engines", {
  path = withr::local_tempfile(fileext = ".tab")
  writeLines(c(
    'Set region read elements from file hdr header "REG";',
    "Variable (all,r,region) tax(r);",
    "Variable (all,r,region) q(r);",
    "Equation market (all,r,region) q(r) = 2 * tax(r);"
  ), path)
  for (engine in c("sparse", "legacy")) {
    m = GEModel$new()
    m$loadTablo(path)
    m$setClosure("tax")
    m$loadData(list(hdr = list(reg = c("2", "1", "west"))), engine)
    m$setShocks(c('tax["2"]' = 3))
    expect_error(m$swapClosure("tax[1]", "q[1]"), "nonzero")
    m$setShocks(NULL)
    m$swapClosure(c("tax[1]", "tax[3]"), c("q[1]", "q[3]"))
    m$setShocks(c("q[1]" = 6, 'tax["1"]' = 4, "q[3]" = 10))
    solve_three_region_once(m, engine)
    expect_equal(unname(m$solution[c('tax["2"]', 'q["1"]', 'tax["west"]')]),
                 c(3, 8, 5))
  }
})

test_that("checkpoint validation distinguishes untouched variables from corrupt levels", {
  path = withr::local_tempfile(fileext = ".tab")
  state = withr::local_tempfile()
  writeLines(c(
    "Variable (change) tax;", "Variable q;", "Variable cost;",
    "Equation output q = 2 * tax + cost;"
  ), path)
  for (engine in c("sparse", "legacy")) {
    m = GEModel$new()
    m$loadTablo(path)
    m$setClosure(c("tax", "cost"))
    m$loadData(list(), engine)
    m$swapClosure("tax[]", "q[]")
    m$setShocks(c("q[]" = 8))
    solve_three_region_once(m, engine)
    m$saveState(state)
    n = GEModel$new()
    n$loadState(state)
    expect_identical(n$solution, m$solution)
    solve_three_region_once(n, engine)
    expect_equal(unname(n$solution), 4)
    bad = readRDS(state)
    bad$levels$cost = TRUE
    saveRDS(bad, state)
    expect_error(n$loadState(state), "levels.*cost")
    expect_identical(n$solution, m$solution)
  }
})

test_that("whole-variable checkpoints validate every saved index before restore", {
  state = withr::local_tempfile()
  for (engine in c("sparse", "legacy")) {
    m = make_three_region_model(engine)
    m$setShocks(c("tax[north]" = 5))
    m$saveState(state)
    bad = readRDS(state)
    names(bad$shocks$values) = bad$shocks$labels = "tax[nowhere]"
    saveRDS(bad, state)
    expect_error(m$loadState(state), "shock label is invalid")
    expect_identical(m$explicitShocks$labels, "tax[north]")
  }
})

test_that("legacy checkpoints retain an inferred whole-variable closure", {
  m = make_three_region_model("legacy")
  m$setClosure(NULL)
  m$setShocks(c("tax[north]" = 5))
  solve_three_region_once(m, "legacy")
  state = withr::local_tempfile()
  m$saveState(state)
  n = GEModel$new()
  n$loadState(state)
  expect_length(n$closure, 0)
  solve_three_region_once(n, "legacy")
  expect_equal(n$solution, m$solution)
})

test_that("a batch of interleaved shocks updates each mixed array by position", {
  m = make_three_region_model("sparse")
  m$swapClosure(c("tax[north]", "tax[east]"), c("q[north]", "q[east]"))
  m$setShocks(c("q[east]" = 8, "tax[south]" = 2, "q[north]" = 4,
                "Q[3]" = -2))
  solve_three_region_once(m)
  expect_equal(as.numeric(m$sparseState$data$tax), c(4, 2, 3))
  expect_equal(as.numeric(m$sparseState$data$q), c(4, 3, 6))
  m$setShocks(c("q[north]" = 1))
  solve_three_region_once(m)
  expect_equal(as.numeric(m$sparseState$data$tax), c(1, 0, 0))
  expect_equal(as.numeric(m$sparseState$data$q), c(1, 0, 0))
})

test_that("a labelled direct shock blocks the right swap after reordering", {
  for (engine in c("sparse", "legacy")) {
    m = make_three_region_model(engine)
    m$variableValues = list(TAX = c(East = 3, north = 0, south = 0))
    expect_error(m$swapClosure("tax[east]", "q[east]"), "nonzero")
    m$variableValues = list(tax = c(0, 0, 0))
    m$swapClosure("tax[EAST]", "q[eAsT]")
    m$variableValues = list(q = c(east = 6, north = 0, south = 0),
                            tax = c(east = 0, north = 5, south = 7))
    solve_three_region_once(m, engine)
    expect_equal(unname(m$solution[c('q["north"]', 'q["south"]', 'tax["east"]')]),
                 c(5, 10.5, 3))
    file = withr::local_tempfile()
    m$saveState(file)
    n = GEModel$new()
    n$loadState(file)
    solve_three_region_once(n, engine)
    expect_equal(n$solution, m$solution)
    for (x in list(c(bad = 1), c(north = 1, NORTH = 2), 1:4)) {
      m$variableValues = list(tax = x)
      expect_error(m$saveState(file), "variableValues")
    }
    m$variableValues = list(tax = c(NaN, 0, 0))
    expect_error(m$saveState(file), "finite")
    m$variableValues = list(unknown = 3)
    expect_error(m$saveState(file), "variableValues")
  }
})

test_that("direct arrays map every axis before applying a coordinate closure", {
  path = withr::local_tempfile(fileext = ".tab")
  writeLines(c(
    "Set good (a,b);", "Set reg (east,west);",
    "Variable (change)(all,g,good)(all,r,reg) tax(g,r);",
    "Variable (change)(all,g,good)(all,r,reg) q(g,r);",
    "Equation output (all,g,good)(all,r,reg) q(g,r) = 2 * tax(g,r);"
  ), path)
  for (engine in c("sparse", "legacy")) {
    m = GEModel$new()
    m$loadTablo(path)
    m$setClosure("tax")
    m$loadData(list(), engine)
    m$swapClosure("tax[a,east]", "q[a,east]")
    axes = list(good = c("b", "a"), reg = c("west", "east"))
    m$variableValues = list(tax = array(c(1, 2, 3, 0), c(2, 2), axes),
                            q = array(c(0, 0, 0, 8), c(2, 2), axes))
    m$solveModel(iter = 1, steps = 1, engine = engine)
    expect_equal(as.numeric(m$data$tax), c(4, 3, 2, 1))
    expect_equal(as.numeric(m$data$q), c(8, 6, 4, 2))
    m$variableValues = list(tax = t(m$variableValues$tax))
    expect_error(m$saveState(withr::local_tempfile()), "variableValues")
  }
})

test_that("resetting a mixed closure retires direct shocks and preserves levels", {
  for (engine in c("sparse", "legacy")) {
    m = make_three_region_model(engine)
    m$swapClosure("tax[south]", "q[south]")
    m$variableValues = list(tax = c(north = 2), Q = c(south = 3))
    m$solveModel(iter = 1, steps = 1, engine = engine, postsim = TRUE)
    stock = m$data$stock
    expect_equal(as.numeric(stock), c(102, 203, 300))
    m$setClosure("tax")
    expect_identical(m$data$stock, stock)
    expect_identical(m$variableValues$tax, c(north = 2))
    expect_false(any(m$variableValues$Q != 0, na.rm = TRUE))
    file = withr::local_tempfile()
    m$saveState(file)
    restored = GEModel$new()
    restored$loadState(file)
    for (model in list(m, restored)) {
      model$solveModel(iter = 1, steps = 1, engine = engine, postsim = TRUE)
      expect_equal(as.numeric(model$solution), c(2, 0, 0))
      expect_equal(as.numeric(model$data$stock - stock), c(2, 0, 0))
    }
  }
})

test_that("invalid direct inputs cannot silently change a swapped scenario", {
  for (engine in c("sparse", "legacy")) {
    m = make_three_region_model(engine)
    m$swapClosure("tax[south]", "q[south]")
    m$variableValues = list(q = c(east = 3))
    expect_error(solve_three_region_once(m, engine), "closure")
    expect_error(m$saveState(withr::local_tempfile()), "closure")
    for (bad in list(c(north = "bad"), factor("3"), list(3), c(north = 1+3i))) {
      m$variableValues = list(tax = bad)
      expect_error(solve_three_region_once(m, engine), "numeric")
      expect_error(m$saveState(withr::local_tempfile()), "numeric")
    }
    expect_length(m$solution, 0L)
    m$variableValues = list(q = c(south = 3))
    solve_three_region_once(m, engine)
    expect_equal(unname(m$solution['tax["south"]']), 2)
  }
})

test_that("a mixed closure keeps ordinary and percentage units across substeps", {
  # q is an ordinary change. A 30-unit target at weight 1.5 implies six
  # successive price changes of 20/6 percent. In the other direction,
  # each absolute price increment is measured against its current base.
  n = 6L
  quantity = function(total) sum(100 * total / (100 * n + (0:(n - 1L)) * total))
  expected = c('q["north"]' = quantity(44),
               'tax["south"]' = 100 * ((1 + 0.2 / n)^n - 1),
               'q["east"]' = 2 * quantity(-80))
  for (engine in c("sparse", "legacy")) {
    m = make_three_region_model(engine)
    m$swapClosure("tax[south]", "q[south]")
    m$setShocks(c("tax[north]" = 44, "q[south]" = 30, "tax[east]" = -80))
    m$solveModel(iter = 2, steps = 3, engine = engine)
    expect_equal(m$solution[names(expected)], expected, tolerance = 1e-10)
    stock = c(100 + quantity(44), 230, 300 + 2 * quantity(-80))
    expect_equal(as.numeric(m$data$stock), stock, tolerance = 1e-10)
  }
})

test_that("a finite legacy candidate must satisfy the original equations", {
  A = Matrix::sparseMatrix(i = 1:2, j = 1:2, x = c(1, 2))
  for (scale in c(1, 1e-12)) {
    rhs = c(1, 2) * scale
    expect_silent(.legacy_check_solution(A, c(1, 1) * scale, rhs))
    expect_error(.legacy_check_solution(A, c(1, 2) * scale, rhs), "residual")
  }
  expect_silent(.legacy_check_solution(A, c(0, 0), c(0, 0)))
  expect_error(.legacy_check_solution(A, c(0, 1), c(0, 0)), "residual")
})

test_that("legacy residual rejection precedes updates and preserves a prior solve", {
  m = make_three_region_model("legacy")
  m$setShocks(c("tax[north]" = 1))
  m$solveModel(iter = 1, steps = 1, engine = "legacy")
  m$setShocks(NULL)
  m$swapClosure("tax[north]", "q[north]")
  m$setShocks(c("q[north]" = 2))
  state = function() list(m$data, m$solution, m$explicitShocks, m$.closureSwaps)
  before = state()
  validate = .legacy_check_solution
  for (details in c(FALSE, TRUE)) {
    err = tryCatch(testthat::with_mocked_bindings(
      m$solveModel(iter = 1, steps = 1, engine = "legacy",
                   diagnostics = details),
      .legacy_check_solution = function(A, solution, rhs) {
        validate(A, as.numeric(solution) + 1, rhs)
      },
      .package = "GEModelR"
    ), error = identity)
    expect_s3_class(err, "GEModelR_numerical_error")
    expect_identical(err$requested_engine, "legacy")
    expect_identical(err$failure_phase, "candidate-acceptance")
    expect_false(err$accepted_numerical_state)
    expect_identical(m$lastDiagnostics$status, "numerical_failed")
    expect_identical(state(), before)
  }
  m$solveModel(iter = 1, steps = 1, engine = "legacy")
  expect_equal(as.numeric(m$data$q["north"]), 2)
})
