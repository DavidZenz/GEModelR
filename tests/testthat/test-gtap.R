test_that("GTAP diagnostics catch unbalanced flows and preserve tariff units", {
  d = gtapFixture()$gtapdata
  d$makeb = d$makb
  d$makes = d$maks
  d$vtmfsd = d$vtwr
  d$tms = d$vmsb
  m = make_three_region_model()
  m$sparseState$data = d
  g = m$gtap()
  checks = g$checkBalance()
  expect_equal(nrow(checks), 7)
  expect_true(all(checks$passed))
  expect_error(g$checkBalance(rtol = -1), "tolerances")
  m$sparseState$data$vmsb["chm", "chn", "pol"] = d$vcif["chm", "chn", "pol"] * 1.25
  checks = g$checkBalance()
  expect_false(checks$passed[1])
  expect_equal(checks$coordinate[1], "chm,pol")
  expect_equal(g$tariffShock("chm", "chn", "pol", 5), c('tms["chm","chn","pol"]' = 4))
  expect_equal(unname(g$removeTariff("chm", "chn", "pol")), -20)
  expect_error(g$tariffShock("chm", "chn", "pol", -130), "power")
  expect_error(g$tariffShock("chm", "chn", "pol", NULL), "percentagePoints")
  expect_equal(length(g$tariffShock(c("chm", "food"), "chn", c("row", "pol"), 5)), 4)
  expect_error(g$tariffShock("chm", "chn", "bad", 10), "coordinate")
  m$sparseState$data$vcif[] = 0
  expect_error(g$removeTariff("food", "chn", "pol"), "positive")
})

test_that("conditional supplies retain active price coefficients", {
  path = tempfile(fileext = ".tab")
  writeLines(c(
    "Set good (one,two);",
    "Coefficient (all,g,good) production(g);",
    'Read production from file base header "MAKE";',
    "Variable (all,g,good) cost(g);",
    "Variable (all,g,good) price(g);",
    "Equation link (all,g,good) price(g) = IF[production(g) gt 0,cost(g)];"
  ), path)
  for (engine in c("sparse", "legacy")) {
    m = GEModel$new()
    m$loadTablo(path)
    m$loadData(list(base = list(make = c(1, 0))), engine)
    m$setClosure("cost")
    m$setShocks(c('cost["one"]' = 10, 'cost["two"]' = 10))
    m$solveModel(iter = 1, steps = 1, engine = engine)
    expect_equal(as.numeric(m$data$price), c(10, 0))
  }
})

test_that("external GTAP v7 preserves homogeneity, incidence and database axes", {
  path = Sys.getenv("GEMODELR_GTAP_V7_TAB")
  skip_if(!file.exists(path), "Set GEMODELR_GTAP_V7_TAB to a local GTAP v7 file")
  m = GEModel$new()
  m$loadTablo(path)
  g = m$gtap()
  g$setStandardClosure()
  db = gtapFixture()
  run = function(shocks) {
    m$loadData(db, engine = "sparse")
    m$setShocks(shocks)
    m$solveModel(iter = 1, steps = 1, engine = "sparse")
    g$collectResults()
  }
  expect_lt(max(abs(unlist(run(NULL)))), 1e-8)
  expect_true(all(g$checkBalance()$passed))
  num = run(c("pfactwld[]" = 10))
  expect_lt(max(abs(num$qgdp)), 1e-8)
  expect_lt(max(abs(m$data$pds - 10)), 1e-8)
  tariff = run(g$tariffShock("chm", "chn", "pol", 5))
  expect_lt(tariff$qxs["chm", "chn", "pol"], 0)
  expect_lt(abs(tariff$walraslack), 1e-8)
  updated = g$updatedDatabase()
  expect_identical(dimnames(updated$gtapdata$vmsb), dimnames(db$gtapdata$vmsb))
  expect_equal(updated$gtapdata$vmsb, m$data$vmsb, ignore_attr = TRUE)
  expect_false(identical(updated$gtapdata$vmsb, db$gtapdata$vmsb))
  m$loadData(updated, engine = "sparse")
  expect_equal(as.numeric(m$data$vmsb), as.numeric(updated$gtapdata$vmsb))
})

test_that("GTAP partial production and bilateral swaps agree across sparse backends", {
  path = Sys.getenv("GEMODELR_GTAP_V7_TAB")
  skip_if(!file.exists(path), "Set GEMODELR_GTAP_V7_TAB to a local GTAP v7 file")
  m = GEModel$new()
  m$loadTablo(path)
  g = m$gtap()
  g$setStandardClosure()
  for (swap in list(c("ams[chm,chn,pol]", "qxs[chm,chn,pol]"),
                    c("tfm[chm,food,pol]", "pfm[chm,food,pol]"),
                    c("qe[capital,pol]", "rorc[pol]"))) {
    compare = function(backend) {
      m$loadData(gtapFixture(), "sparse")
      m$swapClosure(swap[1], swap[2])
      m$setShocks(g$tariffShock("chm", "chn", "pol", 5))
      m$solveModel(iter = 1, steps = 1, engine = "sparse",
                   backend = backend, postsim = FALSE)
      m$solution
    }
    reference = compare("Matrix")
    for (backend in c("StructuredSchur", "StructuredSchurFGMRES")) {
      trial = compare(backend)
      expect_identical(names(reference), names(trial))
      expect_lt(max(abs(reference - trial)), 1e-6)
    }
  }
})

test_that("database export reverses READ order and preserves flat and aliased headers", {
  path = withr::local_tempfile(fileext = ".tab")
  writeLines(c(
    "Set reg (a,b);",
    "Coefficient (all,r,reg)(all,s,reg) vmsb(r,s);",
    'Read vmsb from file gtapdata header "PAID";',
    "Coefficient (all,r,reg)(all,s,reg) vcif(r,s);",
    'Read vcif from file gtapdata header "COST";',
    "Variable (change)(all,r,reg) tax(r);",
    "Variable (change)(all,r,reg) q(r);",
    "Equation trade (all,r,reg) q(r) = 2 * tax(r);",
    "Update (all,r,reg)(all,s,reg)(change) vmsb(r,s) = q(r);"
  ), path)
  m = GEModel$new()
  m$loadTablo(path)
  m$setClosure("tax")
  g = m$gtap()
  reordered = matrix(c(20, 10, 40, 30), 2, dimnames = list(c("B","A"), c("A","B")))
  for (paid in list(c(10, 20, 30, 40), reordered)) {
    attr(paid, "metadata") = "original"
    db = list(gtapdata = list(paid = paid, cost = c(9, 18, 27, 36), other = 123))
    m$loadData(db, "sparse")
    expect_identical(g$updatedDatabase(), db)
    m$setShocks(c("tax[a]" = 1, "tax[b]" = 2))
    solve_three_region_once(m)
    updated = g$updatedDatabase()
    expect_identical(attributes(updated$gtapdata$paid), attributes(paid))
    expect_identical(updated$gtapdata[c("cost", "other")], db$gtapdata[c("cost", "other")])
    expect_identical(m$sourceData$loaded_data, db)
    m$loadData(updated, "sparse")
    expect_equal(as.numeric(m$data$vmsb), c(12, 24, 32, 44))
  }
})

test_that("GTAP accounts locate asymmetric trade, tax and margin discrepancies", {
  d = gtapShipment()$gtapdata
  d$makeb = d$makb
  d$makes = d$maks
  d$vtmfsd = d$vtwr
  d$tms = d$vmsb
  m = make_three_region_model()
  m$sparseState$data = d
  g = m$gtap()
  original = g$checkBalance(atol = 1e-10, rtol = 0)
  expect_true(all(original$passed))
  check = function(field, position, account, address, sign) {
    m$sparseState$data = d
    x = d[[field]]
    x[matrix(position, nrow = 1L)] = x[matrix(position, nrow = 1L)] + 2
    m$sparseState$data[[field]] = x
    checks = g$checkBalance()
    row = checks[checks$identity == account, ]
    expect_false(row$passed)
    expect_identical(row$coordinate, address)
    expect_equal(row$residual, sign * 2)
  }
  check("vmsb", c("chm", "chn", "pol"), "imports", "chm,pol", 1)
  check("vxsb", c("chm", "chn", "pol"), "domestic", "chm,chn", -1)
  check("vmfp", c("food", "sea", "pol"), "zeroProfit", "sea,pol", -1)
  check("vcif", c("food", "row", "chn"), "cif", "food,row,chn", 1)
  check("vtmfsd", c("air", "food", "row", "chn"), "margins", "air", -1)
  check("vfob", c("chm", "chn", "pol"), "income", "chn", 1)
  check("vmsb", c("chm", "chn", "pol"), "income", "pol", 1)
  check("vdip", c("sea", "row"), "savingInvestment", "world", -1)
  m$sparseState$data = d
  m$sparseState$data$vmfb = d$vmfb[, , 3:1]
  expect_error(g$checkBalance(), "vmfb")
})

test_that("GTAP export aligns updated regional vectors with the original header", {
  path = withr::local_tempfile(fileext = ".tab")
  writeLines(c(
    "Set reg (a,b,c);",
    "Coefficient (all,r,reg) vmsb(r);",
    'Read vmsb from file gtapdata header "PAID";',
    "Coefficient (all,r,reg) vcif(r);",
    'Read vcif from file gtapdata header "COST";',
    "Variable (change)(all,r,reg) tax(r);",
    "Variable (change)(all,r,reg) q(r);",
    "Equation trade (all,r,reg) q(r) = 2 * tax(r);",
    "Update (all,r,reg)(change) vmsb(r) = q(r);"
  ), path)
  paid = c(C = 30, A = 10, B = 20)
  formats = list(paid, array(paid, 3L, list(names(paid))), c(10, 20, 30))
  for (engine in c("sparse", "legacy")) {
    m = GEModel$new()
    m$loadTablo(path)
    m$setClosure("tax")
    g = m$gtap()
    for (header in formats) {
      attr(header, "record") = "original"
      input = list(gtapdata = list(paid = header, cost = c(9, 18, 27)))
      m$setShocks(NULL)
      m$loadData(input, engine)
      expect_identical(g$updatedDatabase(), input)
      m$setShocks(c("tax[a]" = 1, "tax[b]" = 2, "tax[c]" = 3))
      suppressMessages(m$solveModel(iter = 1L, steps = 1L, engine = engine, postsim = FALSE))
      updated = g$updatedDatabase()
      expected = if (is.null(names(header)) && is.null(dim(header))) {
        c(12, 24, 36)
      } else c(36, 12, 24)
      expect_equal(as.numeric(updated$gtapdata$paid), expected)
      expect_identical(attributes(updated$gtapdata$paid), attributes(header))
      expect_identical(m$sourceData$loaded_data, input)
      m$setShocks(NULL)
      m$loadData(updated, engine)
      expect_equal(as.numeric(m$data$vmsb), c(12, 24, 36))
    }
  }
})

test_that("GTAP cross-block swaps preserve compact projections and restart state", {
  path = Sys.getenv("GEMODELR_GTAP_V7_TAB")
  skip_if(!file.exists(path), "Set GEMODELR_GTAP_V7_TAB to a local GTAP v7 file")
  m = GEModel$new()
  m$loadTablo(path)
  g = m$gtap()
  g$setStandardClosure()
  db = gtapShipment(scale = 0.1)
  checkpoint = withr::local_tempfile(fileext = ".rds")
  incoming = c("ams[chm,chn,pol]", "tfm[chm,food,pol]", "qe[capital,pol]")
  outgoing = c("qxs[chm,chn,pol]", "pfm[chm,food,pol]", "rorc[pol]")
  cases = list(
    quota = list("tms[chm,chn,pol]", "qxs[chm,chn,pol]"),
    mixed = list(incoming, outgoing),
    reversed = list(incoming, outgoing[c(3, 1, 2)])
  )
  for (case in names(cases)) {
    for (backend in c("Matrix", "StructuredSchur", "StructuredSchurFGMRES",
                      "StructuredSchurFGMRESCpp")) {
      m$loadData(db, "sparse")
      m$setShocks(NULL)
      do.call(m$swapClosure, cases[[case]])
      m$setShocks(if (case == "quota") {
        c("qxs[chm,chn,pol]" = -1)
      } else g$tariffShock(c("chm", "food"), "chn", "pol", 0.15))
      m$solveModel(iter = 1, steps = 1, engine = "sparse", backend = backend,
                   postsim = FALSE, output = "compact",
                   variables = c("ev", "qgdp", "tms", "qxs"),
                   dimensions = list(reg = c("pol", "chn")))
      expect_identical(dim(m$compactOutput$qgdp), 2L)
      expect_true(all(is.finite(m$solution)))
      expect_null(names(m$solution))
      named = setNames(m$solution, sparse_endogenous_labels(m$sparseIndex))
      if (backend == "Matrix") {
        reference = named
        if (case == "quota") {
          expect_equal(as.numeric(m$compactOutput$qxs["chm", "chn", "pol"]), -1)
          expect_gt(m$compactOutput$tms["chm", "chn", "pol"], 0)
          expect_gt(reference[['tms["chm","chn","pol"]']], 0)
          quota = reference
          m$saveState(checkpoint)
          restored = GEModel$new()
          restored$loadState(checkpoint)
          expect_identical(restored$solution, m$solution)
          expect_identical(restored$compactOutput, m$compactOutput)
          expect_identical(restored$gtap()$updatedDatabase(), g$updatedDatabase())
        } else if (case == "mixed") {
          mixed = reference
        } else {
          expect_lt(max(abs(reference - mixed[names(reference)])), 1e-6)
        }
      } else {
        expect_identical(names(named), names(reference))
        expect_lt(max(abs(named - reference)), 1e-6)
      }
    }
  }

  # The legacy engine can run this small GTAP economy directly. Its
  # solution order is independent of the sparse replacement columns.
  m$setShocks(NULL)
  m$loadData(db, "legacy")
  do.call(m$swapClosure, cases$quota)
  m$setShocks(c("qxs[chm,chn,pol]" = -1))
  m$solveModel(iter = 1, steps = 1, engine = "legacy")
  expect_setequal(names(m$solution), names(quota))
  expect_lt(max(abs(m$solution[names(quota)] - quota)), 1e-6)
  expect_equal(g$collectResults()$qxs["chm", "chn", "pol"], -1)
})

test_that("GTAP tariff calculations retain small changes and positive powers", {
  m = make_three_region_model()
  a = array(1, c(1L, 2L, 2L), list(comm = "x", reg = c("a", "b"), reg = c("a", "b")))
  m$sparseState$data = list(vcif = a, vmsb = a, tms = a)
  g = m$gtap()
  for (points in c(1e-14, -1e-14, 1e-100)) {
    expect_identical(unname(g$tariffShock("x", "a", "b", points)), points)
  }
  paid = 1 + 1e-12
  m$sparseState$data$vmsb[] = paid
  removal = unname(g$removeTariff("x", "a", "b"))
  expect_equal(removal / (100 * ((1 - paid) / paid)), 1, tolerance = 1e-14)
  m$sparseState$data$vmsb[] = 1e18
  expect_error(g$removeTariff("x", "a", "b"), "power")
})

test_that("GTAP screening uses a disposable baseline and canonical names", {
  for (engine in c("sparse", "legacy")) {
    m = make_three_region_model(engine)
    m$setShocks(c("tax[north]" = 2))
    before = m$explicitShocks
    g = m$gtap()
    result = g$screenClosure("tax[2]", c('q["south"]' = 3))
    expect_equal(result$rank, 1)
    expect_true(result$passed)
    expect_equal(unname(result$inferred), 2)
    expect_equal(unname(result$replay), 3)
    dependent = g$screenClosure("tax[north]", c("q[south]" = 3))
    expect_false(dependent$unique)
    expect_false(dependent$feasible)
    expect_false(dependent$passed)
    expect_error(g$screenClosure("q[north]", c("q[south]" = 1)), "exogenous")
    expect_error(g$screenClosure("tax[north]", c("q[north]" = 2),
                                 fixed = c('tax["north"]' = 1)), "distinct")
    expect_identical(m$explicitShocks, before)
    expect_length(m$solution, 0)
    expect_length(m$.closureSwaps, 0)
  }
})

test_that("GTAP preflight and forward replay distinguish rate and volume gaps", {
  path = Sys.getenv("GEMODELR_GTAP_V7_TAB")
  skip_if(!file.exists(path), "Set GEMODELR_GTAP_V7_TAB to a local GTAP v7 file")
  m = GEModel$new()
  m$loadTablo(path)
  g = m$gtap()
  g$setStandardClosure()
  db = gtapShipment(scale = 0.1)
  m$loadData(db, engine = "sparse")
  shock = g$tariffShock("chm", "chn", "pol", 1)
  zero = g$checkScenario(c(shock, "tms[chm,chn,pol]" = -unname(shock)))
  expect_false(zero$passed)
  expect_equal(zero$activeCount, 0L)
  expect_error(g$checkScenario(c("qxs[chm,chn,pol]" = -1)), "closure")
  plan = g$checkScenario(shock)
  expect_true(plan$passed)
  expect_equal(plan$activeCount, 1L)
  expect_length(m$explicitShocks, 0)
  expect_error(g$checkReplay(plan), "solved")
  m$setShocks(shock)
  m$solveModel(iter = 1, steps = 1, engine = "sparse", postsim = FALSE)
  result = g$collectResults()
  target = c("qxs[chm,chn,pol]" = unname(result$qxs["chm", "chn", "pol"]))
  check = g$checkReplay(plan, target)
  expect_equal(check$comparisons$expected[1], 1)
  expect_equal(check$comparisons$gap[2], 0)
  expect_true(check$comparisons$passed[2])
  expect_false(g$checkReplay(plan, target + 1)$passed)
  expect_error(g$checkReplay(plan, shock), "endogenous")
  expect_identical(result, g$collectResults())
  wrong = plan
  wrong$shocks = 2 * plan$shocks
  expect_error(g$checkReplay(wrong), "shocks differ")
  plan$baseline = "other"
  expect_error(g$checkReplay(plan, target), "same baseline")
})

test_that("GTAP preflight reports every CIF gap and marks only active routes", {
  m = gtapAccountingModel()
  g = m$gtap()
  db = gtapShipment()
  db$gtapdata$vtwr[, "chm", "chn", "pol"] = c(1, 0.4)
  db$gtapdata$vtwr[, "food", "row", "chn"] = 0.25
  # A small discrepancy within tolerance must be left alone.
  db$gtapdata$vtwr[1L] = db$gtapdata$vtwr[1L] + 1e-8
  m$loadData(db)
  shocks = c("tms[chm,chn,pol]" = -2, "tms[food,row,chn]" = 1, "tms[2,3,1]" = -1)
  plan = g$checkScenario(shocks)
  expect_false(plan$passed)
  expect_identical(plan$activeCount, 1L)
  expect_equal(plan$accounts$failedCells[plan$accounts$identity == "cif"], 2L)
  expect_identical(plan$freight$commodity, c("food", "chm"))
  expect_identical(plan$freight$shocked, c(FALSE, TRUE))
  expect_equal(plan$freight$currentFreight, c(0.5, 1.4))
  expect_equal(plan$freight$requiredFreight, c(2 / 3, 7 / 6))
  expect_equal(plan$freight$residual,
               plan$freight$requiredFreight - plan$freight$currentFreight)
  failure = tryCatch(g$checkScenario(shocks, strict = TRUE),
                     GEModelR_validation_error = identity)
  expect_s3_class(failure, "GEModelR_validation_error")
  expect_match(conditionMessage(failure), "cif .*2 cells")
  expect_identical(failure$report, plan)
  expect_false(failure$accepted_numerical_state)
  expect_length(m$solution, 0)
  expect_length(m$explicitShocks, 0)
  expect_error(g$checkScenario(shocks, strict = NA), "strict")
  expect_error(g$checkScenario(shocks, strict = matrix(TRUE)), "strict")
  expect_error(g$checkScenario(numeric(), strict = TRUE), "no active shocks")
  m$swapClosure("tms[food,row,chn]", "qxs[food,row,chn]")
  quota = g$checkScenario(c("qxs[food,row,chn]" = 1))
  expect_identical(quota$freight$shocked, c(TRUE, FALSE))
  adjusted = g$reconcileFreight()
  expect_identical(adjusted$database$gtapdata$vtwr[1L], db$gtapdata$vtwr[1L])
  expect_identical(adjusted$changes, plan$freight[names(adjusted$changes)])
})

test_that("freight reconciliation is explicit, reversible and safe to reload", {
  pristine = gtapShipment()
  # Keep a zero mode on each of two routes while preserving world totals.
  pristine$gtapdata$vtwr[, "food", "chn", "row"] = c(0, 2 / 3)
  pristine$gtapdata$vtwr[, "food", "row", "chn"] = c(2 / 3, 0)
  freight = pristine$gtapdata$vtwr
  freight[, "food", "chn", "row"] = c(0, 0.5)
  freight[, "chm", "chn", "pol"] = 2 * freight[, "chm", "chn", "pol"]
  for (engine in c("sparse", "legacy")) {
    m = gtapAccountingModel()
    g = m$gtap()
    m$loadData(pristine, engine)
    expect_identical(g$reconcileFreight()$database, pristine)
    shock = g$removeTariff("chm", "chn", "pol")
    for (header in list(freight[, 4:1, 3:1, ], as.vector(freight))) {
      attr(header, "record") = "original"
      db = pristine
      db$gtapdata$vtwr = header
      m$loadData(db, engine)
      plan = g$checkScenario(shock)
      adjustment = g$reconcileFreight()
      expect_true(all(adjustment$accounts$passed))
      expect_identical(m$sourceData$loaded_data, db)
      expect_identical(g$checkScenario(shock), plan)
      adjusted = adjustment$database
      expect_identical(attributes(adjusted$gtapdata$vtwr), attributes(header))
      restored = adjusted
      restored$gtapdata$vtwr = header
      expect_identical(restored, db)
      m$loadData(adjusted, engine)
      checked = g$checkScenario(shock, strict = TRUE)
      expect_true(checked$passed)
      expect_equal(nrow(checked$freight), 0L)
      expect_identical(checked$power, plan$power)
      expect_identical(checked$shocks, plan$shocks)
      expect_false(identical(checked$baseline, plan$baseline))
      expect_equal(as.numeric(m$data$vtmfsd), as.numeric(pristine$gtapdata$vtwr))
      expect_identical(g$reconcileFreight()$database, adjusted)
    }
    m$setShocks(shock)
    suppressMessages(m$solveModel(iter = 1, steps = 1, engine = engine, postsim = FALSE))
    expect_equal(m$solution[['qxs["chm","chn","pol"]']], -unname(shock))
    expect_error(g$reconcileFreight(), "freshly loaded")
  }
})

test_that("freight reconciliation refuses invented shares and other imbalances", {
  m = gtapAccountingModel()
  g = m$gtap()
  db = gtapShipment()
  db$gtapdata$vtwr[, "chm", "chn", "pol"] = 0
  m$loadData(db)
  expect_error(g$reconcileFreight(), "positive current.*chm,chn,pol")
  db$gtapdata$vtwr[1L] = -1
  m$loadData(db)
  expect_error(g$reconcileFreight(), "nonnegative")
  db = gtapShipment()
  db$gtapdata$vfob[1L] = db$gtapdata$vcif[1L] + 1
  m$loadData(db)
  expect_error(g$reconcileFreight(), "required freight")
  db = gtapShipment()
  db$gtapdata$vtwr[1L] = 1
  m$loadData(db)
  # A different mode mix can leave total freight right but margins wrong.
  failure = tryCatch(g$reconcileFreight(), GEModelR_validation_error = identity)
  expect_equal(failure$accounts$identity[!failure$accounts$passed], "margins")
  expect_equal(nrow(failure$changes), 1L)
  expect_identical(m$sourceData$loaded_data, db)
  db$gtapdata$vmsb[1L] = 0
  m$loadData(db)
  expect_error(g$reconcileFreight(), "imports")
  expect_error(g$checkScenario(c("tms[chm,chn,chn]" = 1), strict = TRUE),
               "nonpositive trade flows")
  expect_length(m$solution, 0)
})

test_that("GTAP freight checks detect mismatched transport data and trade axes", {
  m = gtapAccountingModel()
  db = gtapShipment()
  db$gtapdata$vtwr[1L] = 1
  m$loadData(db)
  g = m$gtap()
  m$sparseState$data$vtmfsd[1L] = 2
  expect_error(g$reconcileFreight(), "does not match the loaded baseline")
  m$sparseState$data$tms = m$sparseState$data$tms[, 3:1, ]
  expect_error(g$checkScenario(c("tms[chm,chn,pol]" = -1)), "trade axes")
})
