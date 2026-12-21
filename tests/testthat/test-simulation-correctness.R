load_from_tablo = function(lines, closure, engine = "sparse", input = list()) {
  path = tempfile(fileext = ".tab")
  on.exit(unlink(path))
  writeLines(lines, path)
  model = GEModel$new()
  model$loadTablo(path)
  model$setClosure(closure)
  model$loadData(input, engine = engine)
  model
}

solve_from_tablo = function(lines, closure, shocks, engine = "sparse",
                            input = list(), iter = 1L, steps = 1L) {
  model = load_from_tablo(lines, closure, engine, input)
  model$setShocks(shocks)
  suppressMessages(model$solveModel(iter = iter, steps = steps, engine = engine))
  model
}

test_that("TABLO comments and separators respect quoted set labels", {
  lines = c(
    '! an unpaired " in a comment; !',
    "![[! excluded text; ![[! nested; !]]! more excluded text !]]!",
    'set reg read elements from file basedata header "REGS";',
    "coefficient (all,r,reg) weight(r);",
    'read weight from file basedata header "WGHT";',
    "variable (change) a;", "variable (change) x;",
    "variable (change) y;", "variable (change) z;",
    'equation first # a label with " and ; # x = weight("a!b!c") * a;',
    'equation second y = weight("a#b#c") * a;',
    'equation third z = weight("a;b") * a;'
  )
  input = list(basedata = list(regs = c("a!b!c", "a#b#c", "a;b", "ac"),
                               wght = c(5, 7, 9, 11)))
  for (engine in c("sparse", "legacy")) {
    model = solve_from_tablo(lines, "a", c("a[]" = 1), engine, input)
    expected = c("x[]" = 5, "y[]" = 7, "z[]" = 9)
    expect_equal(model$solution[names(expected)], expected)
  }
})

test_that("coefficient bounds warn after initialization, updates and extrapolation", {
  variables = c("variable (change) a;", "variable (change) x;",
                "equation outcome x = a;")
  read = c("coefficient (GE 0, <= 2) stock;",
           'read stock from file basedata header "STOK";', variables)
  update = c(read, "update (change) stock = a;")
  extrapolate = c("coefficient (LT 2.3) stock;", "formula (initial) stock = 1;",
                  variables, "update (change) stock = stock * a;")
  for (engine in c("sparse", "legacy")) {
    for (stock in c(-1, 3)) {
      expect_warning(load_from_tablo(read, "a", engine,
                                     list(basedata = list(stok = stock))),
                     "stock is out of range after initialization")
    }
    for (stock in c(0, 2)) {
      expect_no_warning(load_from_tablo(read, "a", engine,
                                        list(basedata = list(stok = stock))))
    }
    expect_warning({
      model = solve_from_tablo(update, "a", c("a[]" = -3), engine,
                               list(basedata = list(stok = 2)))
    }, "stock is out of range after UPDATE")
    expect_equal(model$data$stock, -1)
    expect_warning({
      model = solve_from_tablo(extrapolate, "a", c("a[]" = 1), engine,
                               steps = c(1L, 2L))
    }, "stock is out of range after extrapolation")
    expect_equal(model$data$stock, 2.5)
  }
})

test_that("parameter and integer coefficients are protected from invalid writes", {
  equations = c("variable (change) a;", "variable (change) x;",
                "equation outcome x = a;")
  for (engine in c("sparse", "legacy")) {
    for (qualifier in c("parameter", "integer")) {
      lines = c(sprintf("coefficient (%s) stock;", qualifier),
                "formula (initial) stock = 2;", equations,
                "update (change) stock = a;")
      expect_error(load_from_tablo(lines, "a", engine),
                   sprintf("UPDATE cannot change %s coefficient stock", toupper(qualifier)))
    }
    integer_read = c("set reg (north,south);", "coefficient (integer)(all,r,reg) count(r);",
                     'read count("north") from file basedata header "CNT";', equations)
    for (bad in list(2.5, "2")) {
      expect_error(load_from_tablo(integer_read, "a", engine,
                                   list(basedata = list(cnt = bad))),
                   "READ count.*requires integer values")
    }
    good = load_from_tablo(integer_read, "a", engine, list(basedata = list(cnt = 2)))
    expect_equal(as.numeric(good$data$count)[[1L]], 2)
  }
})

test_that("linear variables are rejected in equation IF and SUM guards", {
  basic = c("variable (change) a;", "variable (change) x;")
  indexed = c("set reg (north,south);", "variable (change)(all,r,reg) a(r);",
              "variable (change) x;")
  for (engine in c("sparse", "legacy")) {
    expect_error(load_from_tablo(c(basic, "equation outcome x = IF(a gt 0, a);"),
                                 "a", engine), "linear variable a is forbidden in a guard")
    expect_error(load_from_tablo(c(indexed,
      "equation outcome x = sum(r,reg: a(r) gt 0, a(r));"), "a", engine),
      "linear variable a is forbidden in a guard")
    model = solve_from_tablo(c(indexed,
      'equation outcome x = sum(r,reg: r eq "south", a(r));'),
      "a", c('a["north"]' = 3, 'a["south"]' = 5), engine)
    expect_equal(model$solution, c("x[]" = 5))
  }
})

test_that("structured FGMRES requires a uniquely identified closure", {
  base = c(
    "set comm (goods);", "set acts (industry);", "set reg (north,south);",
    "variable (change)(all,r,reg) a(r);", "variable (change)(all,r,reg) x(r);",
    "variable (change)(all,c,comm)(all,t,acts)(all,r,reg) qfd(c,t,r);",
    "variable (change)(all,c,comm)(all,s,reg)(all,r,reg) qxs(c,s,r);",
    "variable (change)(all,t,acts)(all,r,reg) pes(t,r);",
    "variable (change)(all,c,comm) z(c);", "variable (change) w;",
    "equation e_qfd (all,c,comm)(all,t,acts)(all,r,reg) qfd(c,t,r) = a(r);",
    "equation e_qxs (all,c,comm)(all,s,reg)(all,r,reg) qxs(c,s,r) = a(s);",
    "equation e_pes (all,t,acts)(all,r,reg) pes(t,r) = a(r);",
    'equation scaled (all,c,comm) z(c) = a("north");',
    'equation global w = a("south");'
  )
  equation = paste("equation outcome (all,r,reg) x(r) = a(r)",
                   "- %s * sum(j,reg: j ne r,x(j));")
  for (shock in c(0, 1)) {
    shocks = setNames(rep(shock, 2L), c('a["north"]', 'a["south"]'))
    model = load_from_tablo(c(base, sprintf(equation, 1)), "a")
    model$setShocks(shocks)
    expect_error(
      suppressMessages(model$solveModel(iter = 1, steps = 1, engine = "sparse",
                                        backend = "StructuredSchurFGMRES")),
      "BTF factorization failed"
    )
    expect_length(model$solution, 0L)

    model = load_from_tablo(c(base, sprintf(equation, 0.5)), "a")
    model$setShocks(shocks)
    suppressMessages(model$solveModel(iter = 1, steps = 1, engine = "sparse",
                                      backend = "StructuredSchurFGMRES"))
    expected = setNames(rep(shock * 2 / 3, 2L), c('x["north"]', 'x["south"]'))
    expect_equal(model$solution[names(expected)], expected)
  }
})

test_that("structured backends recheck weak pivots and retain scalar evidence", {
  lines = c(
    "set comm (goods);", "set acts (industry);", "set reg (north,south);",
    "variable (change) a;", "variable (change) x;", "variable (change) y;",
    "variable (change)(all,c,comm)(all,t,acts)(all,r,reg) qfd(c,t,r);",
    "variable (change)(all,c,comm)(all,s,reg)(all,r,reg) qxs(c,s,r);",
    "variable (change)(all,t,acts)(all,r,reg) pes(t,r);",
    "variable (change)(all,c,comm) z(c);",
    "variable (change)(all,c,comm) cost(c);",
    "variable (change)(all,r,reg) v(r);",
    "variable (change)(all,c,comm)(all,t,acts)(all,r,reg) cntqfd(c,t,r);",
    "variable (change)(all,c,comm)(all,s,reg)(all,r,reg) cntqxs(c,s,r);",
    "variable (change)(all,c,comm)(all,s,reg)(all,r,reg) cntqms(c,s,r);",
    "variable (change)(all,t,acts)(all,r,reg) pfactreal(t,r);",
    "equation e_qfd (all,c,comm)(all,t,acts)(all,r,reg) qfd(c,t,r) = 2 * a + x;",
    "equation e_qxs (all,c,comm)(all,s,reg)(all,r,reg) qxs(c,s,r) = a;",
    "equation e_pes (all,t,acts)(all,r,reg) pes(t,r) = a;",
    "equation e_cntqfd (all,c,comm)(all,t,acts)(all,r,reg) cntqfd(c,t,r) = 0.5 * qfd(c,t,r);",
    "equation e_cntqxs (all,c,comm)(all,s,reg)(all,r,reg) cntqxs(c,s,r) = 2 * qxs(c,s,r);",
    # The reversed trade flow must stay outside the local block.
    "equation e_cntqms (all,c,comm)(all,s,reg)(all,r,reg) cntqms(c,s,r) = qxs(c,r,s);",
    "equation e_pfactreal (all,t,acts)(all,r,reg) pfactreal(t,r) = 3 * pes(t,r);",
    "equation commodity (all,c,comm) z(c) = x;",
    "equation value (all,c,comm) 1e14 * cost(c) = a;",
    "equation region (all,r,reg) v(r) = a;",
    'equation first 2.5 * x + y = cntqfd("goods","industry","north");',
    "equation second 1e-14 * x + 2e-14 * y = 5e-14 * a;"
  )
  for (backend in c("StructuredSchur", "StructuredSchurFGMRES", "StructuredSchurFGMRESCpp")) {
    model = load_from_tablo(lines, "a")
    model$setShocks(c("a[]" = 1))
    model$solveModel(iter = 1L, steps = 1L, diagnostics = TRUE, postsim = FALSE,
                     engine = "sparse", backend = backend)
    expect_equal(unname(model$solution[c("x[]", "y[]")]), c(-1, 3), tolerance = 1e-10)
    expect_equal(model$solution[['cost["goods"]']] * 1e14, 1, tolerance = 1e-10)
    reports = c('cntqfd["goods","industry","north"]', 'cntqxs["goods","south","north"]',
                'cntqms["goods","south","north"]', 'pfactreal["industry","north"]')
    expect_equal(unname(model$solution[reports]), c(0.5, 2, 1, 3), tolerance = 1e-10)
    stages = model$lastDiagnostics$solver_diagnostics$stage_diagnostics
    expect_equal(vapply(stages, `[[`, numeric(1), "eliminated_dimension"), c(12, 4))
    expect_lt(model$lastDiagnostics$max_full_relative_residual, 2e-7)
    expect_gt(model$lastDiagnostics$estimated_memory$estimated_retry_bytes, 0)
    btf = model$lastDiagnostics$solver_diagnostics$reduced_diagnostics$btf
    expect_identical(btf$retries, 1L)
    expect_identical(btf$last_retry$original$equation, "second[]")
    expect_identical(btf$last_retry$original$variable, "y[]")
    expect_lt(btf$last_retry$original$relative, 1e-12)
    expect_gte(btf$last_retry$equilibrated$relative, 1e-12)
    expect_false(contains_external_pointer(btf))
    path = withr::local_tempfile()
    model$saveState(path)
    restored = GEModel$new()
    restored$loadState(path)
    expect_identical(restored$lastDiagnostics$solver_diagnostics$reduced_diagnostics$btf,
                     btf)
  }
})

test_that("TABLO unary signs bind before powers across equations and updates", {
  lines = c("coefficient scale;", "formula (initial) scale = -2^2;",
            "coefficient stock;", "formula (initial) stock = 100;",
            "variable (change) a;", "variable (change) x;", "variable (change) y;",
            "equation first x = scale * a;",
            "equation second y = -(2^2) * a;",
            "update (change) stock = -2^2 * a;")
  for (engine in c("sparse", "legacy")) {
    for (vectorized in c(FALSE, TRUE)) {
      withr::local_options(list(GEModelR.sparse.vectorized = vectorized))
      model = solve_from_tablo(lines, "a", c("a[]" = 1), engine)
      expect_equal(model$solution[c("x[]", "y[]")], c("x[]" = 4, "y[]" = -4))
      expect_equal(model$data$stock, 104)
    }
  }
})

test_that("quoted TABLO labels keep operator text and punctuation", {
  lines = c('set reg read elements from file basedata header "REGS";',
            "coefficient (all,r,reg) weight(r);",
            'read weight from file basedata header "WGHT";',
            "coefficient report;", 'formula (initial) report = weight("eq");',
            "assertion (initial) report eq 19;",
            "variable (change) a;", "variable (change) x;",
            "variable (change) y;", "variable (change) z;",
            'equation first x = weight("ge") * a;',
            'equation second y = weight("=") * a;',
            'equation third z = weight("[west]") * a;')
  input = list(basedata = list(regs = c("ge", ">=", "eq", "=", "[west]", "(west)"),
                               wght = c(7, 11, 19, 23, 29, 31)))
  for (engine in c("sparse", "legacy")) {
    for (vectorized in c(FALSE, TRUE)) {
      withr::local_options(list(GEModelR.sparse.vectorized = vectorized))
      model = solve_from_tablo(lines, "a", c("a[]" = 1), engine, input)
      expected = c("x[]" = 7, "y[]" = 23, "z[]" = 29)
      expect_equal(model$solution[names(expected)], expected)
    }
  }
})

test_that("explicit zero and cancelled shocks override legacy shock storage", {
  lines = c("variable (change) a;", "variable (change) x;",
            "equation outcome x = a;")
  for (engine in c("sparse", "legacy")) {
    for (shocks in list(c("a[]" = 0), setNames(c(5, -5), rep("a[]", 2L)))) {
      model = load_from_tablo(lines, "a", engine)
      model$variableValues$a = 9
      model$setShocks(shocks)
      saved = withr::local_tempfile()
      suppressMessages(model$solveModel(iter = 1, steps = 1, engine = engine))
      expect_equal(model$solution, c("x[]" = 0))
      model$saveState(saved)
      expect_length(readRDS(saved)$shocks$values, 0L)

      model$setShocks(NULL)
      suppressMessages(model$solveModel(iter = 1, steps = 1, engine = engine))
      expect_equal(model$solution, c("x[]" = 9))
    }
  }
})

test_that("both engines reject constant-only and nonlinear equation terms", {
  variables = c("variable (change) a;", "variable (change) x;")
  for (engine in c("sparse", "legacy")) {
    for (term in c("2", "(2^2)", "-2", "a^2", "ABS(a)")) {
      lines = c(variables, sprintf("equation outcome x = a + %s;", term))
      expect_error(load_from_tablo(lines, "a", engine),
                   "has no linear variable|Unsupported variable expression")
    }
    lines = c(variables, "equation outcome x - a = 0;")
    model = solve_from_tablo(lines, "a", c("a[]" = 1), engine)
    expect_equal(model$solution, c("x[]" = 1))
  }
})

test_that("legacy rejects dependent equations even with a compatible target", {
  # The third equation is the sum of the first two. Elimination in
  # floating point can leave a tiny nonzero final pivot.
  lines = c(
    sprintf("variable (change) %s;", c("x", "y", "z", "a", "b", "c1")),
    "equation first 5 * x + 4 * y + 8 * z = a;",
    "equation second x + 3 * y + 8 * z = b;",
    "equation third 6 * x + 7 * y + 16 * z = c1;"
  )
  closure = c("a", "b", "c1")
  for (target in list(c(0, 0, 0), c(5, 1, 6), c(5, 1, 7))) {
    model = load_from_tablo(lines, closure, engine = "legacy")
    model$setShocks(setNames(target, paste0(closure, "[]")))
    before = list(model$data, model$solution, model$explicitShocks)
    err = tryCatch(suppressMessages(model$solveModel(
      iter = 1L, steps = 1L, engine = "legacy", postsim = FALSE
    )), error = identity)
    expect_s3_class(err, "GEModelR_numerical_error")
    expect_false(err$accepted_numerical_state)
    expect_identical(list(model$data, model$solution, model$explicitShocks), before)
  }
})

test_that("zero right-hand sides still require a nonsingular closure", {
  variables = c("variable (change) a;", "variable (change) b;",
                "variable (change) x;", "variable (change) y;")
  singular = c(variables, "equation first x + y = a + b;",
               "equation second 2 * x + 2 * y = 2 * a + 2 * b;")
  identified = c(variables, "equation first x = a + b;",
                 "equation second y = 2 * a + 2 * b;")
  for (engine in c("sparse", "legacy")) {
    for (offset in c(0, 1)) {
      shocks = c("a[]" = offset, "b[]" = -offset)
      expect_error(solve_from_tablo(singular, c("a", "b"), shocks, engine),
                   "singular|factorization")
      model = solve_from_tablo(identified, c("a", "b"), shocks, engine)
      expect_equal(model$solution, c("x[]" = 0, "y[]" = 0))
    }
  }
})

test_that("optional reads do not change the timing of ordinary formulas", {
  base = c("coefficient stock;", "formula (initial) stock = 2;")
  equations = c("variable (change) a;", "variable (change) x;",
                'equation outcome x = weight("north") * a;',
                "update (change) stock = a;")
  lines = c("set reg (north,south);", base,
            "coefficient (all,r,reg) weight(r);",
            'formula (initial) weight("south") = 3;',
            'formula weight("north") = stock;',
            'read (ifheaderexists) weight("south") from file basedata header "WGHT";',
            equations)
  for (engine in c("sparse", "legacy")) {
    for (present in c(FALSE, TRUE)) {
      input = list(basedata = if (present) list(wght = 8) else list())
      model = solve_from_tablo(lines, "a", c("a[]" = 4), engine, input, steps = 2L)
      expect_equal(model$solution, c("x[]" = 12))
      expect_equal(as.numeric(model$data$weight), c(6, if (present) 8 else 3))
    }
    scalar = c(base, "coefficient weight;", "formula weight = stock;",
               'read (ifheaderexists) weight from file basedata header "WGHT";',
               sub('weight\\("north"\\)', "weight", equations))
    missing = solve_from_tablo(scalar, "a", c("a[]" = 4), engine,
                                list(basedata = list()), steps = 2L)
    expect_equal(missing$solution, c("x[]" = 12))
    supplied = solve_from_tablo(scalar, "a", c("a[]" = 4), engine,
                                 list(basedata = list(wght = 7)), steps = 2L)
    expect_equal(supplied$solution, c("x[]" = 28))
  }
})

test_that("integer coefficient formulas default to INITIAL", {
  lines = c("coefficient stock;", "formula (initial) stock = 2;",
            "coefficient (integer) count;", "formula (default = always);",
            "formula count = stock;", "coefficient refreshed;",
            "formula refreshed = stock;", "variable (change) a;",
            "variable (change) x;", "equation outcome x = count * a;",
            "update (change) stock = a;")
  for (engine in c("sparse", "legacy")) {
    model = solve_from_tablo(lines, "a", c("a[]" = 4), engine, steps = 2L)
    expect_equal(model$solution, c("x[]" = 8))
    expect_equal(model$data$count, 2)
    expect_equal(model$data$refreshed, 6)
  }
})

test_that("shock selectors must match the variable's declared indices", {
  scalar = c("variable (change) a;", "variable (change) x;",
             "equation outcome x = a;")
  indexed = c("set reg (north,south);", "variable (change)(all,r,reg) a(r);",
              "variable (change)(all,r,reg) x(r);",
              "equation outcome (all,r,reg) x(r) = a(r);")
  for (engine in c("sparse", "legacy")) {
    for (label in c('a["south"]', "a[1]", "a[,]")) {
      expect_error(solve_from_tablo(scalar, "a", setNames(5, label), engine),
                   "shock label|expects 0 indices")
    }
    for (label in c("a[south,]", "a[,south]", 'a["2"]', "a[1.9]")) {
      expect_error(solve_from_tablo(indexed, "a", setNames(5, label), engine),
                   "shock label|Cannot resolve index")
    }
    valid = solve_from_tablo(indexed, "a", c('a["south"]' = 5), engine)
    expect_equal(valid$solution, c('x["north"]' = 0, 'x["south"]' = 5))
  }
  positional = solve_from_tablo(indexed, "a", c("a[2]" = 5))
  expect_equal(positional$solution, c('x["north"]' = 0, 'x["south"]' = 5))
})

test_that("malformed equations and product updates cannot produce a solution", {
  lines = c("set reg (north,south);", "coefficient (all,r,reg) weight(r);",
            'read weight from file basedata header "WGHT";',
            "coefficient stock;", "formula (initial) stock = 100;",
            "variable a;", "variable (change) b;", "variable x;")
  for (equation in c("equation outcome x = weight * a;",
                     'equation outcome x = a("north");')) {
    expect_error(load_from_tablo(c(lines, equation), "a"),
                 "Equation outcome: .* expects [01] indices")
  }
  for (product in c("a * 2", 'a * weight("north")', "a + a", "a * b")) {
    model = c(lines, 'equation outcome x = weight("north") * a;',
              sprintf("update (product) stock = %s;", product))
    expect_error(load_from_tablo(model, "a"),
                 "UPDATE \\(PRODUCT\\) requires percentage-change variable factors")
  }
})

test_that("loaded formula and read order governs every first Euler step", {
  for (engine in c("sparse", "legacy")) {
    for (later in c('read weight from file basedata header "WGHT";',
                    "formula (initial) weight = 2;")) {
      lines = c(
        "coefficient weight;", "formula (always) weight = 5;", later,
        "assertion (always) # weight at this point # weight eq 2;",
        "variable (change) a;", "variable (change) x;",
        "equation outcome x = weight * a;"
      )
      model = solve_from_tablo(lines, "a", c("a[]" = 3), engine,
                               input = list(basedata = list(wght = 2)),
                               iter = 2L, steps = c(1L, 3L))
      expect_equal(model$solution, c("x[]" = 6))
      expect_equal(model$data$weight, 2)
    }
  }
})

test_that("a partially read coefficient retains its updated slice across steps", {
  lines = c(
    "set reg (north,south);", "coefficient (all,r,reg) stock(r);",
    "formula (initial)(all,r,reg) stock(r) = 5;",
    'read stock("north") from file basedata header "STOK";',
    "variable (change) a;", "variable (change) x;",
    'equation outcome x = stock("north") * a;',
    'update (change) stock("north") = a;'
  )
  for (engine in c("sparse", "legacy")) {
    model = solve_from_tablo(lines, "a", c("a[]" = 4), engine,
                             input = list(basedata = list(stok = 2)), steps = 2L)
    expect_equal(model$solution, c("x[]" = 12))
    expect_equal(as.numeric(model$data$stock), c(6, 5))
  }
})

test_that("PostSim never replays ordinary formulas used in the solve", {
  lines = c(
    "coefficient weight;", "formula (initial) weight = 2;",
    "formula (always) weight = weight + 1;",
    "variable (change) a;", "variable (change) x;",
    "equation outcome x = weight * a;"
  )
  for (engine in c("sparse", "legacy")) {
    for (postsim in c(FALSE, TRUE)) {
      model = load_from_tablo(lines, "a", engine)
      model$setShocks(c("a[]" = 1))
      suppressMessages(model$solveModel(iter = 1, steps = 1, engine = engine,
                                        postsim = postsim))
      expect_equal(model$solution, c("x[]" = 3))
      suppressMessages(model$solveModel(iter = 1, steps = 1, engine = engine,
                                        postsim = FALSE))
      expect_equal(model$solution, c("x[]" = 5))
    }
  }
})

test_that("missing set members and non-finite shocks fail before a solve", {
  lines = c(
    'set reg read elements from file basedata header "REGS";',
    "variable (change) a;", "variable (change)(all,r,reg) x(r);",
    "equation outcome (all,r,reg) x(r) = a;"
  )
  for (engine in c("sparse", "legacy")) {
    for (missing in c(NA_character_, "", "  ")) {
      input = list(basedata = list(regs = c("north", missing, "south")))
      expect_error(load_from_tablo(lines, "a", engine, input),
                   "SET reg has missing or blank members")
    }
    model = load_from_tablo(lines, "a", engine,
                            list(basedata = list(regs = c("north", "south"))))
    model$setShocks(c("a[]" = 7))
    expect_error(model$setShocks(setNames(c(Inf, -Inf, 7), rep("a[]", 3L))),
                 "Shock values must be finite")
    expect_error(model$setShocks(setNames(c(1e308, 1e308), rep("a[]", 2L))),
                 "Combined shock values must be finite")
    expect_identical(model$shocks, c("a[]" = 7))
    suppressMessages(model$solveModel(iter = 1, steps = 1, engine = engine))
    expect_equal(model$solution, c('x["north"]' = 7, 'x["south"]' = 7))
  }
})

test_that("explicit PERCENT_CHANGE variables compound like the default", {
  for (engine in c("sparse", "legacy")) {
    for (qualifier in c("", "(percent_change)")) {
      lines = c(
        "coefficient stock;", "formula (initial) stock = 100;",
        paste("variable", qualifier, "a;"), paste("variable", qualifier, "x;"),
        "equation outcome x = 2 * a;", "update (product) stock = a;"
      )
      model = solve_from_tablo(lines, "a", c("a[]" = 20), engine, steps = 2L)
      expect_equal(model$data$stock, 120)
      expect_equal(model$solution, c("x[]" = 460 / 11))
    }
  }
})

test_that("index equality compares labels across different sets", {
  lines = c(
    "set parent (xx,aa,bb);", "set child (aa,bb);",
    "subset child is subset of parent;",
    'assertion (initial) # label in a sum # sum(i,parent: "bb" eq i,1) eq 1;',
    "variable (change)(all,j,child) a(j);",
    "variable (change)(all,i,parent) x(i);",
    "variable (change)(all,i,parent) y(i);",
    "variable (change)(all,j,child) z(j);",
    "equation match (all,i,parent) x(i) = sum(j,child: i eq j,a(j));",
    "equation other (all,i,parent) y(i) = sum(j,child: i ne j,a(j));",
    'equation quoted (all,j,child) z(j) = IF(j eq "bb", a(j));'
  )
  expected = c('x["xx"]' = 0, 'x["aa"]' = 11, 'x["bb"]' = 7,
               'y["xx"]' = 18, 'y["aa"]' = 7, 'y["bb"]' = 11,
               'z["aa"]' = 0, 'z["bb"]' = 7)
  for (engine in c("sparse", "legacy")) {
    for (vectorized in if (engine == "sparse") c(FALSE, TRUE) else TRUE) {
      withr::local_options(list(GEModelR.sparse.vectorized = vectorized))
      model = solve_from_tablo(lines, "a", c('a["aa"]' = 11, 'a["bb"]' = 7),
                               engine)
      expect_equal(model$solution[names(expected)], expected)
    }
  }
})

test_that("ordinary assertions run between formulas on each simulation pass", {
  lines = c(
    "coefficient stock;", "formula (initial) stock = 10;",
    "coefficient observed;", "formula (always) observed = stock;",
    "assertion (always) # positive stock at this point # observed gt 0;",
    "formula (always) observed = -1;",
    "variable (change) a;", "variable (change) x;", "equation outcome x = a;",
    "update (change) stock = a;"
  )
  for (engine in c("sparse", "legacy")) {
    model = solve_from_tablo(lines, "a", c("a[]" = 1), engine, steps = c(1L, 2L))
    expect_equal(model$data$stock, 11)
    expect_equal(model$data$observed, -1)
    expect_error(solve_from_tablo(lines, "a", c("a[]" = -11), engine),
                 'assertion "positive stock at this point" failed')
  }
})

test_that("named singleton labels are checked when HAR dimensions collapse", {
  lines = c(
    "set yr (y2021);", "set reg (north,south);",
    "coefficient (all,y,yr)(all,r,reg) stock(y,r);",
    'read stock from file basedata header "STOK";',
    "variable (change) a;", "variable (change) x;",
    'equation outcome x = stock("y2021","north") * a;'
  )
  header = function(value) list(basedata = list(stok = value))
  positional = array(c(100, 200), c(2L, 1L))
  labeled = array(c(100, 200), c(2L, 1L),
                  list(reg = c("north", "south"), yr = "y2021"))
  padded = array(c(100, 200), c(1L, 2L, 1L),
                 list(padding = NULL, reg = c("north", "south"), yr = "y2021"))
  for (engine in c("sparse", "legacy")) {
    for (values in list(positional, labeled, padded)) {
      model = solve_from_tablo(lines, "a", c("a[]" = 1), engine, header(values))
      expect_equal(model$solution, c("x[]" = 100))
    }
    for (values in list(labeled, padded)) {
      dimnames(values)$yr = "y2020"
      expect_error(load_from_tablo(lines, "a", engine, header(values)),
                   "incompatible labels on dimension 1")
    }
  }
})

test_that("Euler extrapolation preserves small final coefficient levels", {
  lines = c(
    "coefficient stock;", "formula (initial) stock = 1e16;",
    "variable (change) a;", "variable (change) x;", "equation outcome x = a;",
    "update (explicit) stock = 1;"
  )
  for (engine in c("sparse", "legacy")) {
    for (steps in list(1L, 2L, c(1L, 2L), c(1L, 2L, 4L))) {
      model = solve_from_tablo(lines, "a", c("a[]" = 1), engine, steps = steps)
      expect_identical(model$data$stock, 1)
    }
  }
})

test_that("set positions use the bound or explicitly named set", {
  lines = c(
    "set parent (p1,p2,p3);", "set child (p2,p3);", "set other (p3,p2);",
    "subset child is subset of parent;",
    "set active = (all,c,child: $pos(c,parent) gt 2);",
    "coefficient (all,c,child)(all,j,other) rank(c,j);",
    "formula (initial) (all,c,child)(all,j,other) rank(c,j) = $pos(c);",
    "variable (change) a;", "variable (change)(all,c,child) x(c);",
    "variable (change)(all,c,active) y(c);",
    paste0('equation positions (all,c,child) x(c) = 10 * rank(c,"p3") * a',
           ' + $pos(c,parent) * a + $pos("p2",parent) * a;'),
    "equation selection (all,c,active) y(c) = $pos(c) * a;"
  )
  for (engine in c("sparse", "legacy")) {
    for (vectorized in if (engine == "sparse") c(FALSE, TRUE) else TRUE) {
      withr::local_options(list(GEModelR.sparse.vectorized = vectorized))
      model = solve_from_tablo(lines, "a", c("a[]" = 1), engine)
      expect_identical(model$data$active, "p3")
      expected = c('x["p2"]' = 14, 'x["p3"]' = 25, 'y["p3"]' = 1)
      expect_equal(model$solution[names(expected)], expected)
    }
  }
})

test_that("initial formula defaults and reordered qualifiers survive updates", {
  initial = list(
    c("formula (default = initial);", "formula stock = 100;"),
    'formula (initial, write updated value to file basedata header "STOK") stock = 100;',
    'formula (write updated value to file basedata header "STOK", initial) stock = 100;'
  )
  for (engine in c("sparse", "legacy")) {
    for (directives in initial) {
      lines = c(
        "file (new, for_updates) basedata;", "coefficient stock;", directives,
        "coefficient refreshed;", "formula (always) refreshed = stock;",
        "variable (change) a;", "variable (change) x;",
        "equation outcome x = a;", "update (change) stock = a;"
      )
      model = solve_from_tablo(lines, "a", c("a[]" = 10), engine,
                               steps = c(1L, 2L))
      expect_equal(model$data$stock, 110)
      expect_equal(model$data$refreshed, 110)
    }
  }
})

test_that("sets read from headers reject duplicate members", {
  lines = c(
    'set reg read elements from file basedata header "REGS";',
    "variable (change)(all,r,reg) a(r);", "variable (change)(all,r,reg) x(r);",
    "equation outcome (all,r,reg) x(r) = a(r);"
  )
  for (engine in c("sparse", "legacy")) {
    for (duplicate in c("north", "NORTH")) {
      expect_error(
        load_from_tablo(lines, "a", engine, list(basedata = list(
          regs = c("north", duplicate, "south")
        ))),
        "SET reg has duplicate members: north"
      )
    }
    valid = list(basedata = list(regs = c("north", "south")))
    model = solve_from_tablo(lines, "a", c('a["north"]' = 5), engine, valid)
    expect_equal(model$solution, c('x["north"]' = 5, 'x["south"]' = 0))
  }
})

test_that("PostSim runs reads, sets and formulas in order on final levels", {
  lines = c(
    "set reg (north,south);", "coefficient (all,r,reg) stock(r);",
    'read stock from file basedata header "STOK";',
    "variable (change)(all,r,reg) a(r);", "variable (change)(all,r,reg) x(r);",
    "equation outcome (all,r,reg) x(r) = a(r);",
    "update (change)(all,r,reg) stock(r) = a(r);",
    "postsim (begin);", "file (old) reportfile;", "coefficient cutoff;",
    'read cutoff from file reportfile header "CUT";',
    "set winners = (all,r,reg: stock(r) gt cutoff);",
    "coefficient (all,w,winners) report(w);",
    "formula (all,w,winners) report(w) = stock(w);",
    "assertion (all,w,winners) report(w) gt cutoff;",
    "postsim (end);"
  )
  input = list(basedata = list(stok = c(5, 12)))
  for (engine in c("sparse", "legacy")) {
    model = load_from_tablo(lines, "a", engine, input)
    expect_null(model$data$winners)
    model$setShocks(c('a["north"]' = 10))
    suppressMessages(model$solveModel(iter = 1, steps = 1, engine = engine,
                                      postsim = FALSE))
    expect_equal(model$solution, c('x["north"]' = 10, 'x["south"]' = 0))
    expect_null(model$data$report)

    model = load_from_tablo(lines, "a", engine,
                            c(input, list(reportfile = list(cut = 10))))
    model$setShocks(c('a["north"]' = 10))
    if (engine == "sparse") {
      model$solveModel(iter = 1, steps = 1, engine = engine, output = "compact",
                       variables = "report", dimensions = list(winners = "north"))
      expect_equal(as.numeric(model$compactOutput$report), 15)
      expect_identical(dimnames(model$compactOutput$report)$winners, "north")
    } else {
      suppressMessages(model$solveModel(iter = 1, steps = 1, engine = engine))
    }
    expect_identical(model$data$winners, c("north", "south"))
    expect_equal(as.numeric(model$data$report), c(15, 12))
    saved = withr::local_tempfile()
    model$saveState(saved)
    restored = GEModel$new()
    restored$loadState(saved)
    expect_identical(restored$data$report, model$data$report)
    expect_identical(restored$compactOutput, model$compactOutput)
  }
})

test_that("checkpoints after a closure change retain numerical levels", {
  lines = c(
    "variable (change) a;", "variable (change) x;", "equation outcome x = a;"
  )
  for (engine in c("sparse", "legacy")) {
    model = solve_from_tablo(lines, "a", c("a[]" = 4), engine)
    model$setClosure("x")
    expect_length(model$solution, 0)
    saved = withr::local_tempfile()
    model$saveState(saved)
    restored = GEModel$new()
    restored$loadState(saved)
    expect_identical(restored$closure, "x")
    expect_equal(restored$data$a, 4)
    expect_equal(restored$data$x, 4)
    expect_length(restored$explicitShocks$labels, 0)
    restored$setShocks(c("x[]" = 3))
    suppressMessages(restored$solveModel(iter = 1, steps = 1, engine = engine))
    expect_equal(restored$solution, c("a[]" = 3))
  }
})

test_that("ordinary and percentage shocks retain their units across steps", {
  lines = c(
    "set reg (r1,r2);",
    "variable (all,r,reg)(change) amount(r);",
    "variable (all,r,reg)(change) quantity(r);",
    "variable (all,r,reg) rate(r);",
    "variable (all,r,reg) price(r);",
    "equation quantities (all,r,reg) quantity(r) = amount(r);",
    "equation prices (all,r,reg) price(r) = rate(r);"
  )
  shocks = c('amount["r1"]' = -200, 'amount["r2"]' = 20, 'rate["r2"]' = 30)
  expected = c('quantity["r1"]' = -200, 'quantity["r2"]' = 20,
               'price["r1"]' = 0, 'price["r2"]' = 30)
  for (engine in c("sparse", "legacy")) {
    model = solve_from_tablo(lines, c("amount", "rate"), shocks,
                            engine = engine, iter = 2L, steps = c(1L, 2L))
    expect_equal(model$solution[names(expected)], expected, tolerance = 1e-12)
  }
})

test_that("quoted numeric indices select labels and numeric indices select positions", {
  lines = c(
    'set reg read elements from file basedata header "REGN";',
    "coefficient (all,r,reg) weight(r);",
    'read weight from file basedata header "WGHT";',
    "variable (all,r,reg) a(r);",
    "variable x;",
    'equation example x = weight("1") * a("1") + a(1);'
  )
  input = list(basedata = list(regn = c("2", "1"), wght = c(5, 2)))
  shocks = c('a["2"]' = 3, 'a["1"]' = 9)
  for (vectorized in c(FALSE, TRUE)) {
    withr::local_options(list(GEModelR.sparse.vectorized = vectorized))
    model = solve_from_tablo(lines, "a", shocks, input = input)
    expect_equal(model$solution, c("x[]" = 21))
    expect_error(
      solve_from_tablo(
        c(lines[-length(lines)], 'equation example x = a("1");'),
        "a", c('a["2"]' = 3),
        input = list(basedata = list(regn = c("2", "4"), wght = c(5, 2)))
      ),
      "Cannot resolve index|Sparse vectorized index failure"
    )
  }
})

test_that("equation sums include sets used only as summation domains", {
  lines = c(
    "set members (aa,bb);",
    "coefficient (all,r,members) weight(r);",
    'read weight from file basedata header "WGHT";',
    "variable a;",
    "variable x;",
    "equation example x = sum(r,members,weight(r) * a);"
  )
  input = list(basedata = list(wght = c(2, 3)))
  for (vectorized in c(FALSE, TRUE)) {
    withr::local_options(list(GEModelR.sparse.vectorized = vectorized))
    model = solve_from_tablo(lines, "a", c("a[]" = 4), input = input)
    expect_equal(model$solution, c("x[]" = 20))
  }
})

test_that("formulas referenced only by equation guards are initialized", {
  lines = c(
    "set reg (r1,r2);",
    "coefficient (all,r,reg) flag(r);",
    "formula (all,r,reg) flag(r) = 1;",
    "variable (all,r,reg) a(r);",
    "variable (all,r,reg) x(r);",
    "equation example (all,r,reg) x(r) = IF(flag(r) gt 0, a(r));"
  )
  model = solve_from_tablo(lines, "a", c('a["r2"]' = 4))
  expect_equal(model$solution, c('x["r1"]' = 0, 'x["r2"]' = 4))
})

test_that("optional reads preserve defaults and retain supplied headers", {
  lines = c(
    "set reg (r1,r2);",
    "coefficient base;",
    "formula (initial) base = 2;",
    "coefficient (all,r,reg) weight(r);",
    "formula (all,r,reg) weight(r) = base;",
    "coefficient (all,r,reg) before(r);",
    "formula (initial)(all,r,reg) before(r) = weight(r);",
    'read (ifheaderexists) weight from file basedata header "WGHT";',
    "variable (all,r,reg)(change) a(r);",
    "variable (all,r,reg)(change) x(r);",
    "equation example (all,r,reg) x(r) = (weight(r) + before(r)) * a(r);"
  )
  for (engine in c("sparse", "legacy")) {
    for (present in c(FALSE, TRUE)) {
      input = list(basedata = if (present) list(wght = c(3, 5)) else
                     list(wght_extra = c(3, 5)))
      model = solve_from_tablo(lines, "a", c('a["r2"]' = 4), input = input,
                              engine = engine, iter = 2L, steps = 2L)
      expected = if (present) 28 else 16
      expect_equal(model$solution, c('x["r1"]' = 0, 'x["r2"]' = expected))
      expect_equal(as.numeric(model$data$before), c(2, 2))
      expect_equal(as.numeric(model$data$weight),
                   if (present) c(3, 5) else c(2, 2))
    }
  }
})

test_that("data-dependent sets see optional reads in declaration order", {
  lines = c(
    "set reg (r1,r2,r3);",
    "coefficient base;",
    "formula (initial) base = 2;",
    "coefficient (all,r,reg) weight(r);",
    "formula (initial)(all,r,reg) weight(r) = base;",
    "coefficient (all,r,reg) before(r);",
    "formula (initial)(all,r,reg) before(r) = weight(r);",
    'read (ifheaderexists) weight from file basedata header "WGHT";',
    "set active = (all,r,reg: weight(r) gt 0);",
    "variable a;",
    "variable (all,r,active) x(r);",
    "equation example (all,r,active) x(r) = before(r) * a;"
  )
  for (engine in c("sparse", "legacy")) {
    for (present in c(TRUE, FALSE)) {
      headers = if (present) list(wght = c(2, 3, -1)) else list()
      model = solve_from_tablo(lines, "a", c("a[]" = 4), engine,
                                input = list(basedata = headers))
      active = if (present) c("r1", "r2") else c("r1", "r2", "r3")
      expect_identical(model$data$active, active)
      expect_equal(model$solution, setNames(rep(8, length(active)),
                                            sprintf('x["%s"]', active)))
      expect_equal(as.numeric(model$data$before), rep(2, 3))
    }
  }
})

test_that("product updates linearize all factors within each substep", {
  lines = c(
    "coefficient stock;",
    'read stock from file basedata header "STOK";',
    "variable a;", "variable b;", "variable c;", "variable x;",
    "equation example x = stock * a;"
  )
  input = list(basedata = list(stok = 100))
  closure = c("a", "b", "c")
  shocks = c("a[]" = 10, "b[]" = 20, "c[]" = 30)
  for (engine in c("sparse", "legacy")) {
    for (product in c("a * b * c", "a * (b * c)")) {
      model_lines = c(lines, sprintf("update (product) stock = %s;", product))
      model = solve_from_tablo(model_lines, closure, shocks, engine, input)
      expect_equal(as.numeric(model$data$stock), 160, tolerance = 1e-12)
      two_steps = solve_from_tablo(model_lines, closure, shocks, engine, input,
                                   steps = 2L)
      first = unname(shocks) / 2
      second = first / (1 + first / 100)
      expected = 100 * (1 + sum(first) / 100) * (1 + sum(second) / 100)
      expect_equal(as.numeric(two_steps$data$stock), expected)

      model = solve_from_tablo(model_lines, closure, shocks, engine, input,
                                iter = 2L, steps = 2L)
      reference = solve_from_tablo(
        c(lines, "update (change) stock = (stock / 100) * (a + b + c);"),
        closure, shocks, engine, input, iter = 2L, steps = 2L
      )
      expect_equal(model$data$stock, reference$data$stock)
      expect_equal(model$solution, reference$solution)
    }
  }
})

test_that("coefficient updates share formula values and stage disjoint writes", {
  lines = c(
    "set reg (r1,r2);",
    "coefficient first;",
    "formula (initial) first = 2;",
    "coefficient (all,r,reg) second(r);",
    "formula (initial)(all,r,reg) second(r) = 100;",
    "coefficient factor;",
    "variable (change) shock;", "variable (change) outcome;",
    "equation example outcome = factor * shock;"
  )
  updates = c(
    "update (change) first = shock;",
    'update (change) second("r1") = first * shock;',
    'update (change) second("r2") = factor * shock;'
  )
  for (engine in c("sparse", "legacy")) {
    for (order in list(updates, rev(updates))) {
      model_lines = c(lines, order, "formula (always) factor = 2 * first;")
      model = solve_from_tablo(model_lines, "shock", c("shock[]" = 10), engine)
      expect_equal(model$data$first, 12)
      expect_equal(as.numeric(model$data$second), c(120, 140))
      model = solve_from_tablo(model_lines, "shock", c("shock[]" = 10), engine,
                                steps = 2L)
      expect_equal(model$solution, c("outcome[]" = 90))
    }
  }
})

test_that("header reads validate shape and align labelled dimensions", {
  lines = c(
    "set reg (r1,r2,r3);", "set goods (aa,bb);",
    "coefficient (all,r,reg)(all,g,goods) weight(r,g);",
    'read weight from file basedata header "WGHT";',
    "variable a;", "variable x;",
    "equation example x = a;"
  )
  expected = array(as.numeric(1:6), c(3L, 2L),
                   dimnames = list(reg = c("r1", "r2", "r3"),
                                   goods = c("aa", "bb")))
  permuted = expected[c(3L, 1L, 2L), c(2L, 1L)]
  invalid_labels = expected
  dimnames(invalid_labels)[[1L]][[2L]] = "unknown"
  for (engine in c("sparse", "legacy")) {
    load = function(header) {
      load_from_tablo(lines, "a", engine,
                      input = list(basedata = list(wght = header)))
    }
    expect_equal(load(permuted)$data$weight, expected)
    expect_error(load(1:3), "has 3 values, expected 6")
    expect_error(load(1:12), "has 12 values, expected 6")
    expect_error(load(t(expected)), "has dimensions 2 x 3, expected 3 x 2")
    expect_error(load(invalid_labels), "incompatible labels on dimension 1")
  }
})

test_that("TABLO assertions check derived inputs and accepted updates", {
  lines = c(
    "set reg (r1,r2);",
    "coefficient (all,r,reg) stock(r);",
    'read stock from file basedata header "STOK";',
    "coefficient (all,r,reg) checked(r);",
    "formula (initial)(all,r,reg) checked(r) = stock(r);",
    "assertion (initial) # valid starting values # (all,r,reg) checked(r) ge 0;",
    "assertion (initial) # count valid regions # sum(r,reg: stock(r) ge 0,1) = 2;",
    "variable (all,r,reg)(change) a(r);",
    "variable (all,r,reg)(change) x(r);",
    "equation example (all,r,reg) x(r) = a(r);",
    "update (change)(all,r,reg) stock(r) = x(r);"
  )
  for (engine in c("sparse", "legacy")) {
    input = function(values) list(basedata = list(stok = values))
    expect_error(load_from_tablo(lines, "a", engine, input(c(1, -1))),
                 'TABLO assertion "valid starting values" failed')
    model = load_from_tablo(
      c(lines, "assertion # valid remaining stock # (all,r,reg) stock(r) ge 0;"),
      "a", engine, input(c(1, 2))
    )
    model$setShocks(c('a["r1"]' = -2))
    expect_error(suppressMessages(model$solveModel(iter = 1, steps = 1,
                                                  engine = engine)),
                 'TABLO assertion "valid remaining stock" failed')
    expect_equal(as.numeric(model$data$stock), c(1, 2))
    expect_length(model$solution, 0L)
    initial_only = solve_from_tablo(lines, "a", c('a["r1"]' = -2),
                                    engine, input(c(1, 2)))
    expect_equal(as.numeric(initial_only$data$stock), c(-1, 2))
  }
})

test_that("equation conditions choose the correct branch and reject missing data", {
  lines = c(
    "set reg (r1,r2);",
    "coefficient (all,r,reg) weight(r);",
    'read weight from file basedata header "WGHT";',
    "variable (all,r,reg) a(r);",
    "variable (all,r,reg) x(r);",
    "equation example (all,r,reg) x(r) = IF(weight(r) gt 0, a(r), 2 * a(r));"
  )
  shocks = c('a["r1"]' = 4, 'a["r2"]' = 4)
  for (engine in c("sparse", "legacy")) {
    for (vectorized in c(TRUE, FALSE)) {
      withr::local_options(list(GEModelR.sparse.vectorized = vectorized))
      input = function(values) list(basedata = list(wght = values))
      model = solve_from_tablo(lines, "a", shocks, engine, input(c(1, -1)))
      expect_equal(model$solution, c('x["r1"]' = 4, 'x["r2"]' = 8))
      expect_error(solve_from_tablo(lines, "a", shocks, engine, input(c(1, NA))),
                   "Equation example has an indeterminate condition")
    }
  }
})

test_that("equal-sized HAR axes retain distinct set identities", {
  lines = c(
    "set origin (north,south);", "set destination (north,south);",
    "coefficient (all,o,origin)(all,d,destination) weight(o,d);",
    'read weight from file basedata header "WGHT";',
    "variable a;", "variable x;",
    'equation example x = weight("north","south") * a;'
  )
  header = matrix(c(2, 3, 5, 7), nrow = 2L,
                  dimnames = list(origin = c("north", "south"),
                                  destination = c("north", "south")))
  for (engine in c("sparse", "legacy")) {
    solve = function(weight) solve_from_tablo(
      lines, "a", c("a[]" = 4), engine,
      input = list(basedata = list(wght = weight))
    )
    expect_equal(solve(header)$solution, c("x[]" = 20))
    expect_equal(solve(unname(header))$solution, c("x[]" = 20))
    expect_error(solve(t(header)), "named dimensions in the wrong order")
  }
})

test_that("partial reads and initialization formulas execute in TABLO order", {
  lines = c(
    "set reg (r1,r2,r3);", "set active (r2,r3);", "set market (home,world);",
    "coefficient (all,r,reg)(all,m,market) weight(r,m);",
    "formula (initial)(all,r,reg)(all,m,market) weight(r,m) = 2;",
    "coefficient before;",
    'formula (initial) before = weight("r2","home");',
    'read (all,r,active) weight(r,"home") from file basedata header "WGHT";',
    'read (ifheaderexists) weight("r1","world") from file basedata header "OPTN";',
    "coefficient after;",
    'formula (initial) after = weight("r2","home");',
    "coefficient threshold;",
    "formula (initial) threshold = 1;",
    'read threshold from file basedata header "LIMT";',
    "variable a;", "variable x;",
    'equation example x = (before + after + threshold + weight("r1","world")) * a;'
  )
  header = array(c(7, 5), dim = 2L,
                 dimnames = list(active = c("r3", "r2")))
  for (engine in c("sparse", "legacy")) {
    for (present in c(TRUE, FALSE)) {
      basedata = list(wght = header, limt = 9)
      if (present) basedata$optn = 11
      model = solve_from_tablo(lines, "a", c("a[]" = 4), engine,
                                input = list(basedata = basedata))
      expect_equal(model$data$before, 2)
      expect_equal(model$data$after, 5)
      expect_equal(as.numeric(model$data$weight[, "home"]), c(2, 5, 7))
      expected = if (present) 11 else 2
      expect_equal(as.numeric(model$data$weight[, "world"]), c(expected, 2, 2))
      expect_equal(model$solution, c("x[]" = (2 + 5 + 9 + expected) * 4))
    }
    expect_error(
      load_from_tablo(lines, "a", engine,
                      input = list(basedata = list(wght = 1, limt = 9))),
      "READ weight.*has 1 values, expected 2"
    )
  }
})

test_that("undefined names fail in assertions and conditioned equations", {
  inputs = c(
    "set reg (r1,r2);", "set active (r2);",
    "coefficient (all,r,reg) weight(r);",
    "formula (initial)(all,r,reg) weight(r) = 2;",
    "variable (all,r,reg) a(r);", "variable (all,r,reg) x(r);"
  )
  equation = paste("equation example (all,r,reg)",
                   'x(r) = IF(r in active, weight("r1") * a(r), a(r));')
  bad_equation = paste("equation example (all,r,reg)",
                       "x(r) = IF(thresholdd gt 0, a(r), 2 * a(r));")
  shocks = c('a["r1"]' = 4, 'a["r2"]' = 4)
  for (engine in c("sparse", "legacy")) {
    for (vectorized in c(FALSE, TRUE)) {
      withr::local_options(list(GEModelR.sparse.vectorized = vectorized))
      model = solve_from_tablo(
        c(inputs, 'assertion (initial) weight("r1") ge 0;', equation),
        "a", shocks, engine
      )
      expect_equal(model$solution, c('x["r1"]' = 4, 'x["r2"]' = 8))
      expect_error(
        load_from_tablo(c(inputs, "assertion (initial) thresholdd gt 0;",
                          equation), "a", engine),
        "Undefined TABLO name 'thresholdd'"
      )
      expect_error(solve_from_tablo(c(inputs, bad_equation), "a", shocks, engine),
                   "thresholdd")
    }
  }
})

test_that("ZERODIVIDE defaults follow formula scope and type", {
  lines = c(
    "coefficient denominator;", "formula (initial) denominator = 0;",
    "coefficient replacement;", "formula (initial) replacement = 5;",
    "coefficient builtin;", "formula (initial) builtin = 0 / denominator;",
    "zerodivide (nonzero_by_zero) default replacement;",
    "zerodivide default 7;",
    "coefficient share;",
    "formula share = 1 / denominator + 0 / denominator;",
    "zerodivide (nonzero_by_zero) off;", "zerodivide off;",
    "coefficient guarded;",
    "formula guarded = IF(denominator gt 0, 1 / denominator, 2);",
    "variable a;", "variable x;",
    "equation example x = (share + builtin + guarded) * a;",
    "zerodivide default 9;",
    "postsim (begin);",
    "coefficient post;",
    "formula post = 0 / denominator;",
    "postsim (end);", "zerodivide off;"
  )
  for (engine in c("sparse", "legacy")) {
    model = solve_from_tablo(lines, "a", c("a[]" = 4), engine)
    expect_equal(model$solution, c("x[]" = 56))
    expect_equal(model$data$post, 0)
    for (numerator in c(0, 1)) {
      expect_error(
        load_from_tablo(c(
          lines, "coefficient forbidden;",
          sprintf("formula (initial) forbidden = %s / denominator;", numerator)
        ), "a", engine),
        "TABLO division by zero"
      )
    }
  }
})

test_that("division by zero is an error in active equations and updates", {
  lines = c(
    "set reg (r1,r2);",
    "coefficient (all,r,reg) denominator(r);",
    'read denominator from file basedata header "DENM";',
    "coefficient stock;", "formula (initial) stock = 100;",
    "zerodivide default 9;", "zerodivide (nonzero_by_zero) default 8;",
    "variable (all,r,reg) a(r);", "variable (all,r,reg) x(r);"
  )
  equation = "equation example (all,r,reg) x(r) = a(r) / denominator(r);"
  guarded = paste("equation example (all,r,reg) x(r) =",
                  "IF(denominator(r) ne 0, a(r) / denominator(r), a(r));")
  input = list(basedata = list(denm = c(0, 2)))
  shocks = c('a["r1"]' = 4, 'a["r2"]' = 4)
  for (engine in c("sparse", "legacy")) {
    for (vectorized in c(FALSE, TRUE)) {
      withr::local_options(list(GEModelR.sparse.vectorized = vectorized))
      expect_error(
        solve_from_tablo(c(lines, equation), "a", shocks, engine, input),
        "TABLO division by zero"
      )
      model = solve_from_tablo(c(lines, guarded), "a", shocks, engine, input)
      expect_equal(model$solution, c('x["r1"]' = 4, 'x["r2"]' = 2))
      failing = load_from_tablo(
        c(lines, guarded, 'update (change) stock = a("r1") / denominator("r1");'),
        "a", engine, input
      )
      failing$setShocks(shocks)
      expect_error(
        suppressMessages(failing$solveModel(engine = engine, iter = 1, steps = 1)),
        "TABLO division by zero"
      )
      expect_equal(failing$data$stock, 100)
      expect_length(failing$solution, 0L)
    }
  }
})

test_that("sparse coefficient references align subset labels with parent axes", {
  lines = c(
    "set reg (north,south,east);", "set active (south,east);",
    "subset active is subset of reg;",
    "coefficient (all,r,reg) weight(r);",
    'read weight from file basedata header "WGHT";',
    "variable a;", "variable (all,r,active) x(r);",
    "equation outcome (all,r,active) x(r) = weight(r) * a;"
  )
  input = list(basedata = list(wght = c(10, 20, 30)))
  expected = c('x["south"]' = 80, 'x["east"]' = 120)
  for (vectorized in c(FALSE, TRUE)) {
    withr::local_options(list(GEModelR.sparse.vectorized = vectorized))
    sparse = solve_from_tablo(lines, "a", c("a[]" = 4), input = input)
    expect_equal(sparse$solution, expected)
  }
  legacy = solve_from_tablo(lines, "a", c("a[]" = 4), "legacy", input)
  expect_equal(legacy$solution, expected)
})

test_that("Euler extrapolation retains updated coefficients across subintervals", {
  lines = c(
    "coefficient first;", "formula (initial) first = 2;",
    "coefficient second;", "formula (initial) second = 100;",
    "variable (change) a;", "variable (change) x;",
    "equation outcome x = a;",
    "update (change) first = a;", "update (change) second = first * a;"
  )
  for (engine in c("sparse", "legacy")) {
    for (iter in c(1L, 2L)) {
      model = solve_from_tablo(lines, "a", c("a[]" = 10), engine,
                                iter = iter, steps = c(1L, 2L))
      expect_equal(model$solution, c("x[]" = 10))
      expect_equal(model$data$first, 12)
      expect_equal(model$data$second, 170)
    }
  }
})

test_that("three Euler counts extrapolate the solution and updated data", {
  lines = c(
    "coefficient stock;", "formula (initial) stock = 1;",
    "variable (change) a;", "variable (change) x;",
    "equation outcome x = stock * a;", "update (change) stock = x;"
  )
  steps = c(1, 2, 4)
  by_count = (1 + 1 / steps) ^ steps - 1
  expected = sum(c(1 / 3, -2, 8 / 3) * by_count)
  for (engine in c("sparse", "legacy")) {
    for (order in list(steps, rev(steps))) {
      model = solve_from_tablo(lines, "a", c("a[]" = 1), engine, steps = order)
      expect_equal(model$solution, c("x[]" = expected), tolerance = 1e-12)
      expect_equal(model$data$stock, 1 + expected, tolerance = 1e-12)
    }
  }
})

test_that("explicit updates assign the calculated level", {
  lines = c(
    "coefficient stock;", "formula (initial) stock = 100;",
    "variable (change) a;", "variable (change) x;",
    "equation outcome x = a;", "update (explicit) stock = stock + a;"
  )
  for (engine in c("sparse", "legacy")) {
    model = solve_from_tablo(lines, "a", c("a[]" = 10), engine, steps = 2L)
    expect_equal(model$data$stock, 110)
  }
})

test_that("SET ranges expand and header lookup requires the exact name", {
  lines = c(
    "variable a;", "variable (all,r,reg) x(r);",
    "equation outcome (all,r,reg) x(r) = a;"
  )
  expected = c("r01", "r02", "r03", "other")
  for (engine in c("sparse", "legacy")) {
    model = solve_from_tablo(c("set reg (r01-r03,other);", lines),
                            "a", c("a[]" = 4), engine)
    expect_identical(model$data$reg, expected)
    expect_equal(model$solution, setNames(rep(4, 4), sprintf('x["%s"]', expected)))

    for (limit in c("", "maximum size 4 ")) {
      read = sprintf('set reg %sread elements from file basedata header "REGS";',
                     limit)
      expect_error(
        load_from_tablo(c(read, lines), "a", engine,
                        list(basedata = list(regs_backup = expected))),
        'SET reg from file basedata header "regs" is missing'
      )
      model = load_from_tablo(c(read, lines), "a", engine,
                             list(basedata = list(regs = expected)))
      expect_identical(model$data$reg, expected)
    }
  }
})

test_that("a recognizable HAR axis must appear in its declared position", {
  lines = c(
    "set origin (north,south);", "set destination (north,south);",
    "coefficient (all,o,origin)(all,d,destination) weight(o,d);",
    'read weight from file basedata header "WGHT";',
    "variable a;", "variable x;",
    'equation outcome x = weight("north","south") * a;'
  )
  header = matrix(c(2, 3, 5, 7), nrow = 2L,
                  dimnames = list(origin = c("north", "south"),
                                  destination = c("north", "south")))
  swapped = t(header)
  names(dimnames(swapped))[2L] = ""
  names(dimnames(header))[1L] = ""
  for (engine in c("sparse", "legacy")) {
    model = solve_from_tablo(lines, "a", c("a[]" = 4), engine,
                            list(basedata = list(wght = header)))
    expect_equal(model$solution, c("x[]" = 20))
    expect_error(
      load_from_tablo(lines, "a", engine, list(basedata = list(wght = swapped))),
      "named dimensions in the wrong order"
    )
  }
})

test_that("initial assertions run in source order and before a new simulation", {
  equation = c("variable (change) a;", "variable (change) x;",
               "equation outcome x = a;", "update (change) stock = a;")
  before = c("coefficient stock;", "formula (initial) stock = 1;",
             "assertion (initial) # positive stock # stock gt 0;")
  passing = c(before, "formula (initial) stock = -1;", equation)
  failing = c(before[1L], "formula (initial) stock = -1;",
              before[3L], "formula (initial) stock = 1;", equation)
  for (engine in c("sparse", "legacy")) {
    expect_error(load_from_tablo(failing, "a", engine), 'assertion "positive stock"')
    model = solve_from_tablo(passing, "a", c("a[]" = -1), engine)
    expect_equal(model$data$stock, -2)
    saved = withr::local_tempfile()
    model$saveState(saved)
    restored = GEModel$new()
    restored$loadState(saved)
    restored$setShocks(c("a[]" = 3))
    expect_error(
      suppressMessages(restored$solveModel(iter = 1, steps = 1, engine = engine)),
      'assertion "positive stock"'
    )

    model$setClosure("a")
    model$setShocks(c("a[]" = 3))
    expect_error(suppressMessages(model$solveModel(iter = 1, steps = 1, engine = engine)),
                 'assertion "positive stock"')
    expect_equal(model$data$stock, -2)
  }
})

test_that("PostSim assertions observe final values and their source position", {
  lines = c(
    "coefficient stock;", "formula (initial) stock = 100;",
    "variable (change) a;", "variable (change) x;", "equation outcome x = a;",
    "update (change) stock = a;",
    "postsim (begin);",
    "coefficient observed;", "formula observed = stock;",
    "assertion # final stock # observed gt 100;",
    "formula observed = -1;",
    "postsim (end);"
  )
  for (engine in c("sparse", "legacy")) {
    success = solve_from_tablo(lines, "a", c("a[]" = 10), engine)
    expect_equal(success$data$observed, -1)
    expect_error(solve_from_tablo(lines, "a", c("a[]" = -10), engine),
                 'assertion "final stock"')
    skipped = load_from_tablo(lines, "a", engine)
    skipped$setShocks(c("a[]" = -10))
    suppressMessages(skipped$solveModel(iter = 1, steps = 1, engine = engine,
                                       postsim = FALSE))
    expect_equal(skipped$solution, c("x[]" = -10))
  }
})

test_that("invalid coefficient updates leave both engines at their prior state", {
  lines = c(
    "coefficient first;", "formula (initial) first = 2;",
    "coefficient stock;", "formula (initial) stock = 100;",
    "coefficient multiplier;", 'read multiplier from file basedata header "MULT";',
    "variable (change) a;", "variable (change) x;", "equation outcome x = a;",
    "update (change) first = a;", "update (change) stock = multiplier * a;"
  )
  for (engine in c("sparse", "legacy")) {
    for (multiplier in c(NA_real_, 1e308)) {
      model = load_from_tablo(lines, "a", engine,
                             list(basedata = list(mult = multiplier)))
      before = model$data
      model$setShocks(c("a[]" = 4))
      expect_error(
        suppressMessages(model$solveModel(iter = 1, steps = 1, engine = engine)),
        "UPDATE of stock produced a non-finite"
      )
      expect_identical(model$data, before)
      expect_length(model$solution, 0L)
    }
  }
})

test_that("sparse compact output refreshes ordinary formula dependencies", {
  lines = c(
    "coefficient stock;", "formula (initial) stock = 2;",
    "coefficient scaled;", "formula scaled = stock * 2;",
    "coefficient report;", "formula (always) report = scaled * 5;",
    "variable (change) a;", "variable (change) x;", "equation outcome x = a;",
    "update (change) stock = a;"
  )
  model = load_from_tablo(lines, "a")
  model$setShocks(c("a[]" = 4))
  model$solveModel(iter = 1, steps = 1, engine = "sparse", output = "compact",
                   postsim = FALSE, variables = "report")
  expect_equal(model$compactOutput$report, 60)

  saved = withr::local_tempfile()
  model$saveState(saved)
  restored = GEModel$new()
  restored$loadState(saved)
  expect_equal(restored$compactOutput$report, 60)
})

test_that("required partial reads preserve closing delimiters inside labels", {
  base = c(
    'set reg read elements from file basedata header "REGS";',
    "coefficient (all,r,reg) stock(r);",
    "formula (initial)(all,r,reg) stock(r) = 2;",
    "variable (change) a;", "variable (change) x;",
    'equation outcome x = stock("a)b") * a;'
  )
  input = list(basedata = list(regs = c("plain", "a)b"), stok = 7))
  for (engine in c("sparse", "legacy")) {
    for (label in c('"a)b"', "'a)b'")) {
      lines = append(base, sprintf('read stock(%s) from file basedata header "STOK";',
                                   label), after = 3L)
      model = solve_from_tablo(lines, "a", c("a[]" = 1), engine, input)
      expect_equal(as.numeric(model$data$stock), c(2, 7))
      expect_equal(model$solution, c("x[]" = 7))
      expect_error(
        load_from_tablo(lines, "a", engine, list(basedata = input$basedata["regs"])),
        'READ stock from file basedata header "stok" is missing'
      )
    }
  }
})

test_that("PostSim writes can only target coefficients declared in PostSim", {
  base = c(
    "coefficient stock;", "formula (initial) stock = 2;",
    "variable (change) a;", "variable (change) x;", "equation outcome x = stock * a;",
    "postsim (begin);", "file (old) reports;", "coefficient report;"
  )
  input = list(reports = list(stok = 99))
  for (engine in c("sparse", "legacy")) {
    expect_error(load_from_tablo(c(base, "coefficient stock;", "postsim (end);"),
                                 "a", engine, input),
                 "PostSim declaration cannot reuse ordinary field stock")
    for (field in c("stock", "x", "undeclared")) {
      for (statement in c(sprintf("formula %s = 99;", field),
                          sprintf('read %s from file reports header "STOK";', field))) {
        expect_error(load_from_tablo(c(base, statement, "postsim (end);"),
                                     "a", engine, input),
                     sprintf("PostSim (FORMULA|READ).*%s.*declared in PostSim", field))
      }
    }
    for (statement in c("formula report = stock * x;",
                        'read report from file reports header "STOK";')) {
      model = solve_from_tablo(c(base, statement, "postsim (end);"),
                               "a", c("a[]" = 1), engine, input)
      expect_equal(model$data$report, if (startsWith(statement, "formula")) 4 else 99)
      expect_equal(model$data$stock, 2)
      expect_equal(model$solution, c("x[]" = 2))
      suppressMessages(model$solveModel(iter = 1L, steps = 1L, engine = engine,
                                         postsim = FALSE))
      expect_equal(model$solution, c("x[]" = 2))
    }
  }
})

test_that("updated coefficients cannot be assigned by an always formula", {
  base = c(
    "coefficient stock;", "formula (initial) stock = 2;",
    "variable (change) a;", "variable (change) x;", "equation outcome x = stock * a;"
  )
  for (engine in c("sparse", "legacy")) {
    for (statements in list(c("formula (always) stock = 2;", "update (change) stock = a;"),
                            c("update (change) stock = a;", "formula stock = 2;"))) {
      expect_error(load_from_tablo(c(base, statements), "a", engine),
                   "FORMULA\\(ALWAYS\\).*updated coefficient stock")
    }
    model = solve_from_tablo(c(base, "update (change) stock = a;"),
                             "a", c("a[]" = 4), engine, steps = 2L)
    expect_equal(model$data$stock, 6)
    expect_equal(model$solution, c("x[]" = 12))
  }
})

test_that("PostSim formulas can assign a mapping declared in PostSim", {
  lines = c(
    "variable (change) a;", "variable (change) x;", "equation outcome x = a;",
    "set dst (first,second);", "coefficient (all,k,dst) weight(k);",
    'read weight from file hdr header "WGHT";',
    "postsim (begin);",
    "set src (one,two);",
    "mapping route from src to dst;", "formula (all,i,src) route(i) = $pos(i);",
    "coefficient report;", "formula report = SUM(i,src, $pos(i) * weight(route(i)));",
    "postsim (end);"
  )
  input = list(hdr = list(wght = c(5, 6)))
  for (engine in c("sparse", "legacy")) {
    model = solve_from_tablo(lines, "a", c("a[]" = 1), engine, input)
    expect_equal(as.numeric(model$data$route), c(1, 2))
    expect_equal(unname(model$data$report), 17)
    expect_equal(model$solution, c("x[]" = 1))
  }
})

test_that("a quoted coefficient index can match a linear variable name", {
  lines = c(
    "set zone (a,b);", "coefficient (all,i,zone) weight(i);",
    'read weight from file hdr header "WGHT";',
    "variable (change) a;", "variable (change) x;",
    'equation test x = (weight("a") - weight("b")) * a;'
  )
  for (engine in c("sparse", "legacy")) {
    model = solve_from_tablo(lines, "a", c("a[]" = 2), engine,
                             list(hdr = list(wght = c(5, 2))))
    expect_equal(model$solution, c("x[]" = 6))
  }
})

test_that("a fixed quoted index selects the correct linear variable element", {
  lines = c(
    "set zone (west,east);",
    "variable (change)(all,k,zone) a(k);", "variable (change) x;",
    'equation test x = 2 * a("east");'
  )
  for (engine in c("sparse", "legacy")) {
    model = solve_from_tablo(lines, "a", c('a["east"]' = 3, 'a["west"]' = 5), engine)
    expect_equal(model$solution, c("x[]" = 6))
  }
})

test_that("formula assignments honor parameter and integer coefficients", {
  parameters = c(
    "coefficient stock;", "formula (initial) stock = 2;", "update (change) stock = a;",
    "coefficient (parameter) weight;", "variable (change) a;", "variable (change) x;",
    "equation outcome x = weight * a;"
  )
  integers = c(
    "set reg (north,south);", "coefficient (integer)(all,r,reg) count(r);",
    "coefficient fraction;", 'read fraction from file basedata header "FRAC";',
    "formula (initial)(all,r,reg) count(r) = fraction;",
    "variable (change) a;", "variable (change) x;",
    'equation outcome x = count("north") * a;'
  )
  for (engine in c("sparse", "legacy")) {
    expect_error(
      load_from_tablo(c(parameters, "formula (always) weight = stock;"), "a", engine),
      "FORMULA\\(ALWAYS\\).*PARAMETER coefficient weight"
    )
    model = solve_from_tablo(c(parameters, "formula (initial) weight = stock;"),
                             "a", c("a[]" = 4), engine, steps = 2L)
    expect_equal(model$data$weight, 2)
    expect_equal(model$solution, c("x[]" = 8))
    expect_error(load_from_tablo(integers, "a", engine,
                                 list(basedata = list(frac = 2.5))),
                 "FORMULA.*INTEGER coefficient count.*integer values")
    model = solve_from_tablo(integers, "a", c("a[]" = 1), engine,
                             list(basedata = list(frac = 2)))
    expect_equal(as.numeric(model$data$count), c(2, 2))
    expect_equal(model$solution, c("x[]" = 2))
  }
})

test_that("real coefficient READ rejects character header values before solving", {
  lines = c(
    "coefficient (ge 0) stock;", 'read stock from file basedata header "STOK";',
    "variable (change) a;", "variable (change) x;", "equation outcome x = stock * a;"
  )
  for (engine in c("sparse", "legacy")) {
    for (vectorized in if (engine == "sparse") c(TRUE, FALSE) else FALSE) {
      withr::local_options(list(GEModelR.sparse.vectorized = vectorized))
      expect_error(
        load_from_tablo(lines, "a", engine, list(basedata = list(stok = "-2"))),
        'READ stock from file basedata header "stok" requires numeric values'
      )
      expect_warning({
        model = solve_from_tablo(lines, "a", c("a[]" = 1), engine,
                                 list(basedata = list(stok = -2)))
      }, "stock is out of range after initialization")
      expect_equal(model$solution, c("x[]" = -2))
    }
  }
})

test_that("coefficient and set reads reject ambiguous header names", {
  lines = c(
    'set reg read elements from file basedata header "REGS";',
    "coefficient (all,r,reg) stock(r);",
    'read stock from file basedata header "STOK";',
    "variable (change) a;", "variable (change) x;",
    'equation outcome x = stock("north") * a;'
  )
  for (engine in c("sparse", "legacy")) {
    for (stock in list(c(2, 7), c(7, 2))) {
      input = list(basedata = list(regs = c("north", "south"),
                                   stok = stock, stok = rev(stock)))
      expect_error(load_from_tablo(lines, "a", engine, input),
                   'file basedata has duplicate header "stok"')
    }
    duplicated_set = list(basedata = list(regs = c("north", "south"),
                                          regs = c("south", "north"), stok = c(2, 7)))
    expect_error(load_from_tablo(lines, "a", engine, duplicated_set),
                 'file basedata has duplicate header "regs"')
  }
})

test_that("set labels read from in-memory data match TABLO case", {
  lines = c(
    'set reg read elements from file hdr header "REGS";',
    "coefficient (all,r,reg) weight(r);",
    "formula (initial)(all,r,reg) weight(r) = 2;",
    'read weight("North") from file hdr header "WGHT";',
    "variable (change)(all,r,reg) a(r);",
    "variable (change)(all,r,reg) x(r);",
    "equation test (all,r,reg) x(r) = weight(r) * a(r);"
  )
  input = list(hdr = list(regs = c("North", "SOUTH"), wght = 7))
  for (engine in c("sparse", "legacy")) {
    model = solve_from_tablo(lines, "a", c('a["north"]' = 3, 'a["south"]' = 2),
                             engine, input)
    expected = c('x["north"]' = 21, 'x["south"]' = 4)
    expect_equal(model$solution[names(expected)], expected)
    expect_equal(as.numeric(model$data$weight), c(7, 2))
  }
})

test_that("compact output accepts axes used only by selected coefficients", {
  lines = c(
    "set reg (north,south);", "coefficient (all,r,reg) weight(r);",
    'read weight from file basedata header "WGHT";',
    "variable (change) a;", "variable (change) x;", "equation outcome x = a;"
  )
  input = list(basedata = list(wght = c(7, 11)))
  for (postsim in c(TRUE, FALSE)) {
    model = load_from_tablo(lines, "a", "sparse", input)
    model$setShocks(c("a[]" = 1))
    expect_error(model$solveModel(iter = 1, steps = 1, engine = "sparse",
                                  postsim = postsim, output = "compact",
                                  variables = "weight", dimensions = list(reg = "absent")),
                 "dimension 'reg' has unknown label")
    suppressMessages(model$solveModel(iter = 1, steps = 1, engine = "sparse",
                                       postsim = postsim, output = "compact",
                                       variables = "weight", dimensions = list(reg = "south")))
    expect_identical(dimnames(model$compactOutput$weight), list(reg = "south"))
    expect_equal(as.numeric(model$compactOutput$weight), 11)
    expect_equal(unname(model$solution), 1)
  }
})

test_that("a summed left-hand side is solved without an unbound pivot index", {
  lines = c(
    "set zone (west,east);", "coefficient (all,k,zone)(all,j,zone) weight(k,j);",
    'read weight from file hdr header "WGHT";',
    "variable (change)(all,k,zone) a(k);", "variable (change)(all,k,zone) x(k);",
    "equation test (all,k,zone) SUM(j,zone,weight(k,j) * x(j)) = a(k);"
  )
  weight = rbind(c(3, 1), c(2, 4))
  input = list(hdr = list(wght = weight))
  for (engine in c("sparse", "legacy")) {
    model = solve_from_tablo(lines, "a", c('a["west"]' = 5, 'a["east"]' = 10),
                             engine, input)
    expect_equal(as.numeric(model$solution), solve(weight, c(5, 10)))
  }
})

test_that("SparseM compatibility preserves irregular sparse row entries", {
  lines = c(
    "set zone (west,east,central);",
    "coefficient (all,k,zone)(all,j,zone) weight(k,j);",
    'read weight from file hdr header "WGHT";',
    "variable (change)(all,k,zone) a(k);",
    "variable (change)(all,k,zone) x(k);",
    "equation test (all,k,zone) SUM(j,zone,weight(k,j) * x(j)) = a(k);"
  )
  weight = rbind(c(4, 0, 1), c(0, 5, 2), c(1, 2, 6))
  labels = c('a["west"]', 'a["east"]', 'a["central"]')
  model = load_from_tablo(lines, "a", "sparse", list(hdr = list(wght = weight)))
  model$setShocks(setNames(c(1, 2, 3), labels))
  suppressMessages(model$solveModel(iter = 1L, steps = 1L, engine = "sparse",
                                     backend = "SparseM", reduction = "off"))
  expect_equal(as.numeric(model$solution), solve(weight, c(1, 2, 3)))
  weight[2L, 3L] = 3
  model$loadData(list(hdr = list(wght = weight)), engine = "sparse")
  model$setShocks(setNames(c(1, 2, 3), labels))
  expect_error(model$solveModel(iter = 1L, steps = 1L, engine = "sparse",
                                backend = "SparseM", reduction = "off"),
               "SparseM.*requires a symmetric positive-definite coefficient matrix")
})

test_that("linear variables cannot be targets of ordinary assignments", {
  lines = c("variable (change) a;", "variable (change) x;", "equation test x = a;",
            "coefficient stock;", "formula (initial) stock = 2;")
  for (engine in c("sparse", "legacy")) {
    for (statement in c("formula (initial) a = 99;", "formula (always) x = 99;",
                        "update (change) x = a;")) {
      expect_error(load_from_tablo(c(lines, statement), "a", engine),
                   "cannot assign linear variable")
    }
    valid = c(lines, "update (change) stock = x;", "postsim (begin);",
              "coefficient report;", "formula report = x;", "postsim (end);")
    model = solve_from_tablo(valid, "a", c("a[]" = 3), engine)
    expect_equal(model$data$stock, 5)
    expect_equal(model$data$report, 3)
  }
})

test_that("PostSim statements preserve the ordinary declaration namespace", {
  lines = c("set zone (west,east);", "variable (change)(all,k,zone) a(k);",
            "variable (change) x;", "equation test x = sum(k,zone,a(k));",
            "coefficient stock;", "formula (initial) stock = 2;", "postsim (begin);")
  forbidden = c("update (change) stock = x;", "equation extra x = x;",
                "variable (change) extra;")
  for (engine in c("sparse", "legacy")) {
    for (statement in c("set zone (east,west);", "coefficient zone;",
                        "mapping zone from zone to zone;")) {
      expect_error(load_from_tablo(c(lines, statement, "postsim (end);"), "a", engine),
                   "PostSim declaration cannot reuse ordinary field zone")
    }
    for (statement in forbidden) {
      expect_error(load_from_tablo(c(lines, statement, "postsim (end);"), "a", engine),
                   "not allowed in PostSim")
    }
    valid = c(lines, "set selected (east);",
              "coefficient report;", 'formula report = a("east");', "postsim (end);")
    model = solve_from_tablo(valid, "a", c('a["east"]' = 3), engine)
    expect_equal(unname(model$data$report), 3)
    expect_equal(model$data$zone, c("west", "east"))
  }
})

test_that("variable component order follows the declaration indices", {
  variables = c(
    "variable (change)(all,d,dst)(all,o,orig) a(o,d);",
    "variable (change)(all,o,orig)(all,d,dst) x(d,o);"
  )
  lines = c(
    "set orig (west,east);", "set dst (one,two,three);", variables,
    "coefficient (all,d,dst)(all,o,orig) weight(o,d);",
    'read weight from file hdr header "WGHT";',
    "equation test (all,o,orig)(all,d,dst) x(d,o) = weight(o,d) * a(o,d);"
  )
  input = list(hdr = list(wght = matrix(c(11, 12, 21, 22, 31, 32), 2L, 3L)))
  shocks = c('a["west","three"]' = 2, 'a["east","one"]' = 3)
  expected = c('x["three","west"]' = 62, 'x["one","east"]' = 36)
  for (engine in c("sparse", "legacy")) {
    for (vectorized in if (engine == "sparse") c(TRUE, FALSE) else FALSE) {
      withr::local_options(list(GEModelR.sparse.vectorized = vectorized))
      model = solve_from_tablo(lines, "a", shocks, engine, input)
      expect_equal(model$solution[names(expected)], expected)
      expect_equal(sum(abs(model$solution)), sum(expected))
    }
  }
})

test_that("ordinary mappings can be assigned and used during initialization", {
  start = c("set origin (north,south);", "set destination (one,two);",
            "mapping route from origin to destination;",
            "coefficient (all,k,destination) weight(k);",
            'read weight from file hdr header "WGHT";')
  tail = c("variable (change) a;", "variable (change) x;",
           'equation test x = (2 * weight(route("north")) + weight(route("south"))) * a;')
  input = list(hdr = list(wght = c(3, 5), rout = c("one", "two")))
  for (engine in c("sparse", "legacy")) {
    assignments = c("formula (initial)(all,k,origin) route(k) = $pos(k);",
                    'read (by_elements) route from file hdr header "ROUT";')
    for (assignment in assignments) {
      model = solve_from_tablo(c(start, assignment, tail), "a", c("a[]" = 2),
                               engine, input)
      expect_equal(model$solution, c("x[]" = 22))
      expect_equal(as.numeric(model$data$route), c(1, 2))
    }
    bad = input
    bad$hdr$rout = c("one", "unknown")
    expect_error(load_from_tablo(c(start, assignments[[2L]], tail), "a", engine, bad),
                 "MAPPING route assigns an invalid member of SET destination")
  }
})

test_that("mapping targets require a member of their destination set", {
  start = c(
    "set destination (one,two);", "coefficient (all,k,destination) weight(k);",
    'read weight from file hdr header "WGHT";',
    "variable (change) a;", "variable (change) x;", "equation test x = a;",
    "postsim (begin);", "set origin (only);", "mapping route from origin to destination;"
  )
  tail = c("coefficient report;", 'formula report = weight(route("only"));', "postsim (end);")
  input = list(hdr = list(wght = c(3, 5)))
  for (engine in c("sparse", "legacy")) {
    for (value in c("1.5", "3", "0", '"unknown"')) {
      lines = c(start, sprintf('formula route("only") = %s;', value), tail)
      expect_error(solve_from_tablo(lines, "a", c("a[]" = 1), engine, input),
                   "MAPPING route assigns an invalid member of SET destination")
    }
    for (value in c("2", '"two"')) {
      lines = c(start, sprintf('formula route("only") = %s;', value), tail)
      model = solve_from_tablo(lines, "a", c("a[]" = 1), engine, input)
      expect_equal(unname(model$data$report), 5)
    }
  }
})

test_that("older checkpoints preserve label coordinates across case normalization", {
  lines = c(
    'set zone read elements from file hdr header "REGS";',
    "coefficient (all,k,zone) stock(k);", 'read stock from file hdr header "STOK";',
    "variable (change)(all,k,zone) a(k);", "variable (change)(all,k,zone) x(k);",
    "equation test (all,k,zone) x(k) = stock(k) * a(k);"
  )
  original = c("North", "South")
  input = list(hdr = list(regs = original, stok = c(3, 5)))
  old_names = function(labels) {
    gsub("south", "South", gsub("north", "North", labels, fixed = TRUE), fixed = TRUE)
  }
  old_fields = function(fields) {
    fields$zone = original
    for (field in c("stock", "a", "x")) {
      if (is.null(dim(fields[[field]]))) {
        names(fields[[field]]) = original
      } else {
        dimnames(fields[[field]]) = list(zone = original)
      }
    }
    for (field in intersect(c("equations", "variables"), names(fields))) {
      fields[[field]] = old_names(fields[[field]])
    }
    for (field in intersect(c("equationNumbers", "variableNumbers"), names(fields))) {
      names(fields[[field]]) = old_names(names(fields[[field]]))
    }
    fields
  }
  for (engine in c("sparse", "legacy")) {
    model = solve_from_tablo(lines, "a", c('a["north"]' = 2, 'a["south"]' = 1),
                             engine, input)
    path = withr::local_tempfile()
    model$saveState(path)
    old = readRDS(path)
    old$levels = old_fields(old$levels)
    old$accepted$data = old_fields(old$accepted$data)
    names(old$accepted$solution) = old_names(names(old$accepted$solution))
    old$shocks$labels = old_names(old$shocks$labels)
    names(old$shocks$values) = old_names(names(old$shocks$values))
    saveRDS(old, path)

    restored = GEModel$new()
    restored$loadState(path)
    expect_equal(restored$data$zone, c("north", "south"))
    expect_equal(restored$data$hdr$regs, original)
    labels = c('x["north"]', 'x["south"]')
    expected = setNames(c(6, 5), labels)
    expect_equal(restored$solution[labels], expected)
    suppressMessages(restored$solveModel(iter = 1L, steps = 1L, engine = engine))
    expect_equal(restored$solution[labels], expected)

    dimnames(old$levels$stock) = list(zone = rev(original))
    saveRDS(old, path)
    expect_error(restored$loadState(path), "levels\\$stock dimensions")
    expect_equal(restored$solution[labels], expected)
  }
})

test_that("legacy and sparse shocks distinguish punctuation in quoted labels", {
  lines = c(
    'set zone read elements from file hdr header "REGS";',
    "variable (change)(all,k,zone) a(k);", "variable (change)(all,k,zone) x(k);",
    "equation test (all,k,zone) x(k) = a(k);"
  )
  members = c("a'b", "ab", "a,b")
  input = list(hdr = list(regs = members))
  shocks = setNames(c(3, 5, -2), sprintf('a["%s"]', members))
  expected = setNames(unname(shocks), sprintf('x["%s"]', members))
  for (engine in c("sparse", "legacy")) {
    model = solve_from_tablo(lines, "a", shocks, engine, input)
    expect_equal(model$solution[names(expected)], expected)
  }
})

test_that("mappings are complete and onto before a report uses them", {
  lines = c(
    "set destination (first,second);", "coefficient (all,k,destination) weight(k);",
    'read weight from file hdr header "WGHT";',
    "variable (change) a;", "variable (change) x;", "equation test x = a;",
    "postsim (begin);", "set origin (one,two);"
  )
  used = c("coefficient report;", 'formula report = weight(route("two"));')
  input = list(hdr = list(wght = c(3, 5)))
  for (engine in c("sparse", "legacy")) {
    partial = c("mapping route from origin to destination;", 'formula route("one") = 1;')
    finish = 'formula route("two") = 2;'
    expect_error(
      solve_from_tablo(c(lines, partial, used, "postsim (end);"),
                       "a", c("a[]" = 1), engine, input),
      "MAPPING route is incomplete"
    )
    expect_error(
      solve_from_tablo(c(lines, partial, "postsim (end);"), "a", c("a[]" = 1),
                       engine, input),
      "MAPPING route is incomplete"
    )
    expect_error(
      solve_from_tablo(c(lines, "mapping (onto) route from origin to destination;",
                         "formula (all,k,origin) route(k) = 1;", used, "postsim (end);"),
                       "a", c("a[]" = 1), engine, input),
      "MAPPING route does not map onto SET destination"
    )
    valid = solve_from_tablo(
      c(lines, sub("mapping", "mapping (onto)", partial[1L]), partial[2L], finish,
        used, "postsim (end);"),
      "a", c("a[]" = 1), engine, input
    )
    expect_equal(unname(valid$data$report), 5)
  }
})

test_that("mapping indices carry destination labels across subset and nested references", {
  lines = c(
    "set parent (one,two,three);", "set destination (two,three);",
    "subset destination is subset of parent;", "set origin (only);", "set outer (item);",
    "coefficient (all,k,parent) weight(k);", 'read weight from file hdr header "WGHT";',
    "mapping route from origin to destination;", 'formula route("only") = 2;',
    "mapping first from outer to origin;", 'formula first("item") = 1;',
    "variable (change) a;", "variable (change) x;"
  )
  input = list(hdr = list(wght = c(3, 5, 11)))
  for (engine in c("sparse", "legacy")) {
    for (vectorized in if (engine == "sparse") c(TRUE, FALSE) else FALSE) {
      withr::local_options(list(GEModelR.sparse.vectorized = vectorized))
      for (index in c('route("only")', 'route(first("item"))')) {
        equation = sprintf("equation test x = weight(%s) * a;", index)
        model = solve_from_tablo(c(lines, equation), "a", c("a[]" = 1), engine, input)
        expect_equal(model$solution, c("x[]" = 11))
      }
    }
    invalid = c(lines, "coefficient report;",
                'formula (initial) report = weight(route("only"));',
                'formula route("only") = 1;', "equation test x = report * a;")
    expect_error(load_from_tablo(invalid, "a", engine, input),
                 "MAPPING route cannot be assigned after use")
  }
})

test_that("a set cannot be overwritten after levels have been aligned to it", {
  base = c(
    "set zone (west,east);", "coefficient (all,k,zone) weight(k);",
    'read weight from file hdr header "WGHT";'
  )
  tail = c("variable (change)(all,k,zone) a(k);", "variable (change) x;",
           "equation test x = SUM(k,zone,weight(k)*a(k));")
  input = list(hdr = list(wght = c(3, 5)))
  for (engine in c("sparse", "legacy")) {
    expect_error(load_from_tablo(c(base, "set zone (east,west);", tail), "a", engine, input),
                 "SET zone cannot be declared more than once")
    expect_error(load_from_tablo(c(base, "coefficient zone;", tail), "a", engine, input),
                 "SET zone conflicts with another ordinary declaration")
    post = c("postsim (begin);", "set detail (one,two);", "set detail (two,one);", "postsim (end);")
    expect_error(load_from_tablo(c(base, tail, post), "a", engine, input),
                 "SET detail cannot be declared more than once")
    assignments = c(
      FORMULA = "formula (initial) zone = 1;",
      READ = 'read zone from file hdr header "WGHT";',
      UPDATE = "update (change) zone = 1;"
    )
    for (command in names(assignments)) {
      expect_error(
        load_from_tablo(c(base, tail, assignments[[command]]), "a", engine, input),
        paste(command, "cannot assign SET zone")
      )
    }
    expect_error(
      load_from_tablo(c(base, tail, 'read a from file hdr header "WGHT";'), "a",
                      engine, input),
      "READ cannot assign linear variable a"
    )
    model = solve_from_tablo(c(base, "set extra (east,west);", tail), "a",
                             c('a["east"]' = 2), engine, input)
    expect_equal(model$solution, c("x[]" = 10))
  }
})

test_that("BY_ELEMENTS transfers and restores member identities", {
  lines = c(
    "set parent (one,two,three);", "set child (two,three);", "subset child is subset of parent;",
    "set origin (only);","coefficient (all,k,parent) weight(k);",
    'read weight from file hdr header "WGHT";',
    "mapping parent_map from origin to parent;", 'formula parent_map("only") = 2;',
    "mapping child_map from origin to child;",
    'formula (by_elements) child_map("only") = (parent_map("only"));',
    "variable (change) a;", "variable (change) x;",
    'equation test x = weight(child_map("only")) * a;'
  )
  input = list(hdr = list(wght = c(3, 5, 11)))
  checkpoint = tempfile(fileext = ".rds")
  invalid = tempfile(fileext = ".rds")
  on.exit(unlink(c(checkpoint, invalid)))
  for (engine in c("sparse", "legacy")) {
    for (vectorized in if (engine == "sparse") c(TRUE, FALSE) else FALSE) {
      withr::local_options(list(GEModelR.sparse.vectorized = vectorized))
      model = solve_from_tablo(lines, "a", c("a[]" = 1), engine, input)
      expect_equal(model$solution, c("x[]" = 5))
      expect_equal(as.numeric(model$data$child_map), 1)
      model$saveState(checkpoint)
      restored = GEModel$new()
      restored$loadState(checkpoint)
      expect_identical(restored$data$child_map, model$data$child_map)
      restored$setShocks(c("a[]" = 2))
      suppressMessages(restored$solveModel(iter = 1L, steps = 1L, engine = engine))
      expect_equal(restored$solution, c("x[]" = 10))

      payload = readRDS(checkpoint)
      storage.mode(payload$levels$child_map) =
        if (is.integer(payload$levels$child_map)) "double" else "integer"
      saveRDS(payload, invalid)
      expect_error(restored$loadState(invalid),
                   "levels\\$child_map type does not match")
    }
  }
})

test_that("checkpoints restore ordinary formula targets with integer input", {
  lines = c(
    "coefficient count;", 'read count from file hdr header "CNT0";',
    "coefficient (integer) total;", "formula (initial) total = count;",
    "variable (change) a;", "variable (change) x;", "equation test x = total * a;"
  )
  checkpoint = tempfile(fileext = ".rds")
  on.exit(unlink(checkpoint))
  for (engine in c("sparse", "legacy")) {
    for (value in list(3L, 3)) {
      model = solve_from_tablo(lines, "a", c("a[]" = 2), engine,
                               list(hdr = list(cnt0 = value)))
      model$saveState(checkpoint)
      restored = GEModel$new()
      restored$loadState(checkpoint)
      expect_identical(restored$data$total, model$data$total)
      expect_identical(restored$solution, c("x[]" = 6))
    }
  }
})

test_that("indexed assertions resolve named vectors left by one-dimensional formulas", {
  lines = c(
    "set zone (a,b);", "set selected (b);", "subset selected is subset of zone;",
    "coefficient (all,k,zone) gain(k);", 'read gain from file hdr header "GAIN";',
    'formula (initial) gain("a") = 2;',
    'assertion (initial)(all,k,zone: k ne "a") gain(k) eq 5;',
    "assertion (initial)(all,k,selected) gain(k) eq 5;",
    "variable (change)(all,k,zone) a(k);", "variable (change) x;",
    'equation test x = SUM(k,zone,IF(k ne "a",2*gain(k)*a(k))+IF(k eq "a",gain(k)*a(k)));'
  )
  input = list(hdr = list(gain = c(99, 5)))
  shocks = c('a["a"]' = 3, 'a["b"]' = -1)
  for (engine in c("sparse", "legacy")) {
    model = solve_from_tablo(lines, "a", shocks, engine, input)
    expect_equal(model$solution, c("x[]" = -4))
    wrong = sub("eq 5", "eq 2", lines, fixed = TRUE)
    expect_error(load_from_tablo(wrong, "a", engine, input), "TABLO assertion.*failed")
  }
})

test_that("new partial shocks replace old components in updates and reports", {
  lines = c(
    "set zone (west,east);", "coefficient (all,k,zone) stock(k);",
    'read stock from file hdr header "STOK";',
    "variable (change)(all,k,zone) a(k);", "variable (change)(all,k,zone) b(k);",
    "variable (change)(all,k,zone) x(k);",
    "equation test (all,k,zone) x(k) = a(k) + b(k);",
    "update (change)(all,k,zone) stock(k) = a(k) + b(k);",
    "postsim (begin);", "coefficient (all,k,zone) report(k);",
    "formula (all,k,zone) report(k) = stock(k) + a(k) + b(k);", "postsim (end);"
  )
  input = list(hdr = list(stok = c(10, 20)))
  first = c('a["west"]' = 3, 'b["east"]' = 5)
  checkpoint = tempfile(fileext = ".rds")
  on.exit(unlink(checkpoint))
  for (engine in c("sparse", "legacy")) {
    for (vectorized in if (engine == "sparse") c(TRUE, FALSE) else FALSE) {
      withr::local_options(list(GEModelR.sparse.vectorized = vectorized))
      model = solve_from_tablo(lines, c("a", "b"), first, engine, input)
      expect_equal(as.numeric(model$data$stock), c(13, 25))
      model$saveState(checkpoint)
      restored = GEModel$new()
      restored$loadState(checkpoint)
      restored$setShocks(c('a["east"]' = 2))
      suppressMessages(restored$solveModel(iter = 1L, steps = 1L, engine = engine))
      expect_equal(as.numeric(restored$solution), c(0, 2))
      expect_equal(as.numeric(restored$data$stock), c(13, 27))
      expect_equal(as.numeric(restored$data$report), c(13, 29))
      restored$setShocks(c('a["east"]' = 0))
      suppressMessages(restored$solveModel(iter = 1L, steps = 1L, engine = engine))
      expect_equal(as.numeric(restored$data$stock), c(13, 27))
      expect_equal(as.numeric(restored$data$report), c(13, 27))

      model$setShocks(NULL)
      model$variableValues = list(a = array(c(NA_real_, 2), 2,
                                           list(zone = c("west", "east"))))
      suppressMessages(model$solveModel(iter = 1L, steps = 1L, engine = engine))
      expect_equal(as.numeric(model$solution), c(0, 2))
      expect_equal(as.numeric(model$data$stock), c(13, 27))
      expect_equal(as.numeric(model$data$report), c(13, 29))
    }
  }
})

test_that("a singleton indexed variable keeps its shock coordinate", {
  lines = c(
    "set zone (west);", "variable (change)(all,k,zone) a(k);",
    "variable (change)(all,k,zone) x(k);", "equation test (all,k,zone) x(k) = 2*a(k);"
  )
  for (engine in c("sparse", "legacy")) {
    model = solve_from_tablo(lines, "a", c('a["west"]' = 2), engine)
    expect_equal(model$solution, c('x["west"]' = 4))

    model$setShocks(NULL)
    model$variableValues = list(a = array(-3, 1, list(zone = "west")))
    suppressMessages(model$solveModel(iter = 1L, steps = 1L, engine = engine))
    expect_equal(model$solution, c('x["west"]' = -6))
  }
})

test_that("a column permutation cannot admit a dependent system with a small residual", {
  lines = c(
    sprintf("variable (change) %s;", c("x", "y", "z", "a", "b", "c1")),
    "equation first 4 * x + 8 * y + 5 * z = a;",
    "equation second 3 * x + 8 * y + z = b;",
    "equation third 7 * x + 16 * y + 6 * z = c1;"
  )
  for (engine in c("sparse", "legacy")) {
    m = load_from_tablo(lines, c("x", "y", "z"), engine)
    m$swapClosure(c("x[]", "y[]", "z[]"), c("a[]", "b[]", "c1[]"))
    for (delta in c(0, 1e-8)) {
      m$setShocks(c("a[]" = 35, "b[]" = 22, "c1[]" = 57 + delta))
      before = list(m$data, m$solution, m$explicitShocks)
      err = tryCatch(suppressMessages(m$solveModel(
        iter = 1L, steps = 1L, engine = engine, postsim = FALSE
      )), error = identity)
      expect_s3_class(err, "GEModelR_numerical_error")
      expect_identical(list(m$data, m$solution, m$explicitShocks), before)
    }
  }
})

test_that("extreme choices of units can be rescaled without weakening the pivot check", {
  A = Matrix::sparseMatrix(i = c(1L,2L,1L,2L), j = c(1L,1L,2L,2L),
                           x = c(1,1,2,3))
  for (k in c(1e-18, 1e18)) {
    units = Matrix::Diagonal(x = c(1, k))
    row = units %*% A
    col = A %*% units
    expect_equal(.pivot_checked_solution(row, c(3, 5*k), Matrix::lu(row)), c(-1, 2))
    ans = .pivot_checked_solution(col, c(3, 5), Matrix::lu(col))
    expect_equal(ans * c(1, k), c(-1, 2))
  }
})

test_that("a change of column units cannot hide a tiny final pivot", {
  A = Matrix::Matrix(matrix(c(4, 8, 5, 3, 8, 1, 7, 16, 6), nrow = 3L,
                              byrow = TRUE), sparse = TRUE)
  for (scale in c(1, 2^20, 2^50)) {
    scaled = A %*% Matrix::Diagonal(x = c(1, 1, scale))
    expect_error(.pivot_checked_solution(scaled, c(35, 22, 57 + 1e-8), Matrix::lu(scaled)))
  }
})

test_that("balancing recovers a slowly converging change of units", {
  # Strictly diagonally dominant before independently changing row and column units.
  A = diag(c(8,7,6,6,6,6,8,6,6,7,7,7))
  A[cbind(1:11, 2:12)] = c(1,2,2,2,1,1,1,2,1,2,1)
  A[cbind(2:12, 1:11)] = -c(1,2,1,2,1,2,1,2,2,1,2)
  x = c(1,2,4,1,4,5,1,5,1,2,2,3)
  for (power in c(60,70,75,80,85,90,100,120,160)) {
    r = 2^(power * c(0,1,1,0,-1,0,1,1,0,-1,-1,1))
    k = 2^(power * c(-1,-1,0,-1,-1,-1,0,0,1,1,0,1))
    for (valid in c(TRUE, FALSE)) {
      B = A
      if (!valid) B[12, ] = B[10, ] + B[11, ]
      rhs = as.numeric(B %*% x) * r
      ij = which(B != 0, arr.ind = TRUE)
      M = Matrix::sparseMatrix(i = ij[, 1], j = ij[, 2],
        x = B[ij] * r[ij[, 1]] * k[ij[, 2]])
      evidence = .balancing_record()
      if (valid) {
        y = .pivot_checked_solution(M, rhs, Matrix::lu(M), evidence = evidence)
        expect_true(evidence$attempted)
        expect_true(evidence$passes >= 12L && evidence$passes <= 48L)
        expect_lt(max(abs(y * k - x)), 1e-6)
        expect_lt(sparse_true_residual(M, y, rhs)$relative_l2, 2e-7)
        z = solve_sparse_system(M, rhs)
        expect_lt(max(abs(z * k - x)), 1e-6)
      } else {
        expect_error(.pivot_checked_solution(M, rhs, Matrix::lu(M)))
        rhs[12] = rhs[12] + r[12]
        expect_error(solve_sparse_system(M, rhs))
      }
    }
  }
})

test_that("diagnostics describe the last Matrix or legacy linear solve", {
  for (engine in c("sparse", "legacy")) {
    lines = c("variable (change) a;", "variable (change) x;",
              "variable (change) y;", "equation first x + y = a;",
              "equation second x + 2 * y = 3 * a;")
    model = load_from_tablo(lines, "a", engine)
    model$setShocks(c("a[]" = 1))
    suppressMessages(model$solveModel(iter = 1L, steps = 1L, engine = engine,
                                    diagnostics = TRUE, postsim = FALSE))
    b = model$lastDiagnostics$balancing
    expect_true(b$accepted)
    expect_false(b$attempted)
    expect_identical(b$passes, 0L)
    checkpoint = tempfile()
    model$saveState(checkpoint)
    restored = GEModel$new()
    restored$loadState(checkpoint)
    expect_identical(restored$lastDiagnostics$balancing, b)
    lines[5] = "equation second x + y = 2 * a;"
    invalid = load_from_tablo(lines, "a", engine)
    invalid$setShocks(c("a[]" = 1))
    expect_error(suppressMessages(invalid$solveModel(iter = 1L, steps = 1L,
      diagnostics = TRUE, postsim = FALSE, engine = engine)),
      class = "GEModelR_numerical_error")
    expect_false(invalid$lastDiagnostics$balancing$accepted)
    expect_true(nzchar(invalid$lastDiagnostics$balancing$reason))
  }
})

test_that("a change of units preserves the solution of an anchored price network", {
  # Connected cycle, with an added level constraint on the first price.
  n = 8L
  weights = c(9, 3, 5, 6, 8, 24, 3, 7)
  nextNode = c(2:n, 1L)
  edges = Matrix::sparseMatrix(i = seq_len(n), j = nextNode, x = weights)
  edges = edges + Matrix::t(edges)
  A = Matrix::Diagonal(x = Matrix::rowSums(edges)) - edges
  A[1, 1] = A[1, 1] + 1
  price = seq_len(n) - 5
  rows = 2^c(19, -25, -2, 4, -26, 8, -9, 34)
  columns = 2^c(-34, 20, -23, -12, 31, 32, -19, 17)
  B = Matrix::Diagonal(x = rows) %*% A %*% Matrix::Diagonal(x = columns)
  rhs = as.numeric(A %*% price) * rows
  before = as.matrix(B)
  for (ord in 1:3) {
    y = .pivot_checked_solution(B, rhs, Matrix::lu(B, order = ord), ord)
    expect_equal(y * columns, price, tolerance = 1e-8)
  }
  expect_identical(as.matrix(B), before)
})
