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
