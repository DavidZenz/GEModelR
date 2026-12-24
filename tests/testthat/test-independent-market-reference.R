# Independent nonlinear reference for a deliberately small synthetic market.
# This is a partial-equilibrium numerical test, not a GTAP/GEMPACK comparison.
test_that("both engines converge towards an independent nonlinear market solution", {
  path = withr::local_tempfile(fileext = ".tab")
  writeLines(c(
    "! Three suppliers and one buyer market, calibrated at unit producer price.",
    "  Tax wedge is gross ad valorem tax factor, shocked in percent (not pp). !",
    "set reg (north,south,east);",
    "coefficient (all,r,reg) supply(r);",
    "read supply from file basedata header \"SUPP\";",
    "coefficient (all,r,reg) eta(r);",
    "read eta from file basedata header \"ELAS\";",
    "coefficient demand;",
    "read demand from file basedata header \"DEMD\";",
    "coefficient epsilon;",
    "read epsilon from file basedata header \"DELE\";",
    "coefficient price;",
    "read price from file basedata header \"PRIC\";",
    "coefficient wedge;",
    "read wedge from file basedata header \"WEDG\";",
    "variable (all,r,reg) qs(r);",
    "variable qd;",
    "variable ps;",
    "variable tw;",
    "equation supply_curve (all,r,reg) qs(r) = eta(r) * ps;",
    "equation demand_curve qd = -epsilon * (ps + tw);",
    "equation market_clear sum(r,reg,supply(r) * qs(r)) = demand * qd;",
    "update (all,r,reg)(product) supply(r) = qs(r);",
    "update (product) demand = qd;",
    "update (product) price = ps;",
    "update (product) wedge = tw;"
  ), path)
  regions = c("north", "south", "east")
  supply = c(40, 35, 25)
  eta = c(0.6, 1.2, 2)
  epsilon = 1.4
  wedge = 1.25
  input = list(basedata = list(
    supp = array(supply, 3L, dimnames = list(reg = regions)),
    elas = array(eta, 3L, dimnames = list(reg = regions)),
    demd = sum(supply), dele = epsilon, pric = 1, wedg = wedge
  ))
  # Solve in levels, independently of TABLO differentiations and UPDATEs.
  reference = function(shock) {
    t = 1 + shock / 100
    excess = function(p) sum(supply * p^eta) -
      sum(supply) * (p * t)^(-epsilon)
    p = if (shock == 0) 1 else
      uniroot(excess, interval = sort(c(1, 1 / t)), tol = 1e-13)$root
    c(price = p, wedge = wedge * t,
      demand = sum(supply) * (p * t)^(-epsilon),
      setNames(supply * p^eta, regions))
  }
  solve = function(engine, shock, steps) {
    m = GEModelR::GEModel$new()
    m$loadTablo(path)
    m$setClosure("tw")
    m$loadData(input, engine = engine)
    m$setShocks(c("tw[]" = shock))
    suppressMessages(m$solveModel(iter = 1L, steps = steps,
                                 postsim = TRUE, diagnostics = TRUE))
    d = m$data
    expect_identical(names(d$supply), regions)
    expect_identical(m$lastDiagnostics$status, "succeeded")
    c(price = as.numeric(d$price), wedge = as.numeric(d$wedge),
      demand = as.numeric(d$demand),
      setNames(as.numeric(d$supply), regions))
  }
  for (shock in c(-20, 0, 40)) {
    expected = reference(shock)
    expect_equal(sum(expected[regions]), expected[["demand"]],
                 tolerance = 1e-10)
    fine = list()
    for (engine in c("sparse", "legacy")) {
      coarse = solve(engine, shock, 1L)
      refined = solve(engine, shock, c(2L, 4L, 8L))
      for (actual in list(coarse, refined)) {
        expect_true(all(is.finite(actual) & actual > 0))
        expect_equal(actual[["wedge"]], expected[["wedge"]],
                     tolerance = 1e-10)
        expect_equal(sum(actual[regions]), actual[["demand"]],
                     tolerance = 1e-10)
      }
      coarse_error = max(abs(coarse - expected) / expected)
      refined_error = max(abs(refined - expected) / expected)
      # A fixture-specific endpoint bound; not a universal solver tolerance.
      expect_lt(refined_error, 1e-3)
      if (shock == 0) {
        expect_equal(coarse, expected, tolerance = 1e-10)
      } else {
        expect_lt(refined_error, coarse_error)
      }
      fine[[engine]] = refined
    }
    expect_equal(fine$sparse, fine$legacy, tolerance = 1e-9)
  }
})
