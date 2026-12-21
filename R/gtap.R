# Optional GTAP v7 operations. Resolve data at call time so the same helper
# object works after a successful solve, data reload or checkpoint restore.
.gtap_data = function(model, required) {
  .gemodelr_require_runtime(model, "gtap")
  data = if (identical(model$loadedEngine, "sparse")) {
    sparse_state_data(model$sparseState)
  } else model$data
  missing = setdiff(required, names(data))
  if (length(missing)) stop("GTAP v7 fields unavailable: ",
                            paste(missing, collapse = ", "), call. = FALSE)
  for (name in required) {
    value = data[[name]]
    if (!is.numeric(value) || any(!is.finite(value))) {
      stop("Expected finite GTAP values for ", name, call. = FALSE)
    }
  }
  data
}

.gtap_standard_variables = function() {
  # GTAP v7 technology, endowments, policy instruments, slack variables
  # and world factor-price numeraire.
  c(
    "pfactwld", "pop", "qe", "qesf", "dpgov", "dppriv", "dpsave", "au",
    "profitslack", "incomeslack", "psaveslack", "cgdslack", "endwslack",
    "tradslack", "tm", "tms", "tx", "txs", "to", "tinc", "tfd", "tfm",
    "tfe", "tgd", "tgm", "tid", "tim", "tpdall", "tpmall", "tpreg",
    "ams", "atall", "atd", "atf", "atm", "ats",
    paste0("af", c("all", "com", "reg", "sec")),
    paste0("afe", c("all", "com", "reg", "sec")),
    paste0("aint", c("all", "reg", "sec")),
    paste0("ao", c("all", "reg", "sec")),
    paste0("ava", c("all", "reg", "sec"))
  )
}

.gtap_tariff = function(model, commodity, source, destination, points) {
  data = .gtap_data(model, c("vcif", "vmsb"))
  axes = dimnames(data$vcif)
  if (length(axes) != 3L || any(lengths(axes) == 0L) ||
      !identical(axes, dimnames(data$vmsb)) ||
      !identical(axes, dimnames(data$tms))) {
    stop("Expected matching GTAP commodity, source and destination axes",
         call. = FALSE)
  }
  selectors = list(commodity, source, destination)
  ids = lapply(seq_along(axes), function(i) {
    selector = selectors[[i]]
    id = match(tolower(selector), tolower(axes[[i]]))
    if (!is.character(selector) || !length(id) || anyNA(id) ||
        anyDuplicated(id)) stop("Invalid or repeated GTAP tariff coordinate",
                                call. = FALSE)
    id
  })
  grid = expand.grid(ids, KEEP.OUT.ATTRS = FALSE)
  positions = as.matrix(grid)
  cost = data$vcif[positions]
  paid = data$vmsb[positions]
  if (any(cost <= 0 | paid <= 0)) {
    stop("Tariff changes require strictly positive trade flows", call. = FALSE)
  }
  # The shock is a percentage change in the power of the tariff.
  power = paid / cost
  # Evaluate the change directly to preserve small nonzero shocks.
  if (is.null(points)) {
    shock = 100 * ((cost - paid) / paid)
  } else {
    if (!is.numeric(points) || length(points) != 1L || !is.finite(points)) {
      stop("percentagePoints must be a finite number", call. = FALSE)
    }
    points = as.numeric(points)
    target = power + points / 100
    if (any(!is.finite(target) | target <= 0)) stop("Invalid tariff power", call. = FALSE)
    shock = points / power
  }
  if (any(!is.finite(power) | power <= 0 | !is.finite(shock) | shock <= -100)) {
    stop("Invalid tariff power", call. = FALSE)
  }
  labels = sprintf('tms["%s","%s","%s"]', axes[[1]][grid[[1]]],
                   axes[[2]][grid[[2]]], axes[[3]][grid[[3]]])
  setNames(shock, labels)
}

# READ accepts flat input in storage order. Only named vectors read into
# a single axis participate in label matching. Preserve HAR attributes.
.gtap_restore_header = function(original, current, read) {
  target = original
  if (is.null(dim(target))) {
    # Legacy updates can drop dim() but keep the one-dimensional names.
    labelled_vector = is.null(dim(current)) && !is.null(names(current))
    if ((length(dim(current)) == 1L || labelled_vector) && !is.null(names(target))) {
      target = array(target, length(target), list(names(target)))
    } else {
      current = as.vector(current)
    }
  }
  aligned = .tablo_header_values(target, current, read$target, read$file, read$header)
  original[] = as.vector(aligned)
  original
}

.gtap_freight_read = function(model) {
  reads = list()
  for (statement in model$tabloStatements) {
    if (statement$class != "read" || isTRUE(statement$postsim)) next
    read = .parse_header_read(statement)
    if (identical(read$file, "gtapdata")) reads[[length(reads) + 1L]] = read
  }
  freight = Filter(function(x) identical(x$target, "vtmfsd"), reads)
  if (length(freight) != 1L || length(freight[[1L]]$indices) ||
      sum(vapply(reads, function(x) x$header == freight[[1L]]$header, logical(1))) != 1L) {
    stop("Expected one unshared whole-header GTAPDATA READ for VTMFSD", call. = FALSE)
  }
  freight[[1L]]
}

.gtap_database = function(model) {
  result = model$sourceData$loaded_data
  if (!is.list(result$gtapdata)) stop("Missing gtapdata input", call. = FALSE)
  data = .gtap_data(model, c("vcif", "vmsb"))
  # Use actual READ declarations, including aliased headers. Reverse any
  # reordering performed at load and retain the original HAR attributes.
  updated = .tablo_updated_coefficients(model$sparseSpec)
  for (statement in model$tabloStatements) {
    if (statement$class != "read" || isTRUE(statement$postsim)) next
    read = .parse_header_read(statement)
    if (!identical(read$file, "gtapdata") || !read$target %in% updated) next
    if (length(read$indices)) stop("Cannot export sliced GTAP READ", call. = FALSE)
    original = result$gtapdata[[read$header]]
    if (is.null(original) && read$optional) next
    current = data[[read$target]]
    if (is.null(original) || !is.numeric(current) || any(!is.finite(current))) {
      stop("Missing or invalid GTAP coefficient ", read$target, call. = FALSE)
    }
    result$gtapdata[[read$header]] = .gtap_restore_header(original, current, read)
  }
  result
}

.gtap_helpers = function(model) {
  force(model)
  list(
    setStandardClosure = function() model$setClosure(.gtap_standard_variables()),
    tariffShock = function(commodity, source, destination, percentagePoints) {
      if (is.null(percentagePoints)) stop("Supply percentagePoints or use removeTariff()")
      .gtap_tariff(model, commodity, source, destination, percentagePoints)
    },
    removeTariff = function(commodity, source, destination) {
      .gtap_tariff(model, commodity, source, destination, NULL)
    },
    collectResults = function() {
      fields = c("ev", "qgdp", "qo", "qxs", "walraslack")
      .gtap_data(model, fields)[fields]
    },
    updatedDatabase = function() .gtap_database(model),
    checkScenario = function(shocks, strict = FALSE) .gtap_scenario(model, shocks, strict),
    reconcileFreight = function() .gtap_reconcile_freight(model),
    checkReplay = function(scenario, targets = numeric(), tolerance = 1e-5) {
      .gtap_replay(model, scenario, targets, tolerance)
    },
    screenClosure = function(instruments, targets, fixed = NULL, backend = "Matrix",
                             relativeCutoff = 1e-10, relativeTolerance = 1e-7) {
      .gtap_screen(model, instruments, targets, fixed, backend,
                   relativeCutoff, relativeTolerance)
    },
    checkBalance = function(atol = 1e-6, rtol = 1e-6) {
      .gtap_balance(model, atol, rtol)
    }
  )
}

# Resolve to canonical coordinates before combining aliases. For bilateral
# variables the local offset is the linear position in the GTAP trade arrays.
.gtap_coordinates = function(labels, index) {
  if (!is.character(labels) || !length(labels) || anyNA(labels) ||
      any(!nzchar(trimws(labels)))) stop("Supply named GTAP coordinates", call. = FALSE)
  x = .closure_coordinates(labels, index)
  x$local = x$position - vapply(x$id, function(i) {
    index$variables[[i]]$global_start
  }, numeric(1)) + 1
  x$exogenous = vapply(seq_along(labels), function(i) {
    .closure_is_exogenous(index$variables[[x$id[i]]], x$position[i])
  }, logical(1))
  x
}

.gtap_scenario = function(model, shocks, strict = FALSE) {
  if (!is.logical(strict) || length(strict) != 1L || !is.null(dim(strict)) || is.na(strict)) {
    stop("strict must be TRUE or FALSE", call. = FALSE)
  }
  if (length(model$solution) || length(model$compactOutput)) {
    stop("Check the scenario on a freshly loaded baseline", call. = FALSE)
  }
  if (!is.numeric(shocks) || !is.null(dim(shocks)) || any(!is.finite(shocks))) {
    stop("Supply finite named shocks", call. = FALSE)
  }
  active = numeric()
  power = numeric()
  flows = logical()
  loc = integer()
  d = .gtap_balance_inputs(model)
  accounts = .gtap_accounts(d)
  if (length(shocks)) {
    x = .gtap_coordinates(names(shocks), .closure_index(model))
    combined = .shock_totals(x$position, shocks)
    if (any(!x$exogenous[combined$first])) stop("Shock outside the closure", call. = FALSE)
    active = setNames(combined$values, x$label[combined$first])
    routes = combined$first[startsWith(names(active), "tms[") |
                              startsWith(names(active), "qxs[")]
    if (length(routes)) {
      for (field in unique(sub("\\[.*", "", x$label[routes]))) {
        if (!identical(unname(dimnames(d[[field]])), unname(dimnames(d$vcif)))) {
          stop("Expected GTAP trade axes for ", field, call. = FALSE)
        }
      }
      loc = x$local[routes]
      flows = setNames(d$vcif[loc] > 0 & d$vmsb[loc] > 0, x$label[routes])
      duty = combined$first[startsWith(names(active), "tms[")]
      at = x$local[duty]
      power = setNames(d$vmsb[at] / d$vcif[at], x$label[duty])
      if (any(active[names(power)] <= -100)) stop("Invalid tariff power", call. = FALSE)
    }
  }
  gaps = .gtap_freight_gaps(d)
  gaps$report$shocked = gaps$index %in% loc
  valid_power = is.finite(power) & power > 0
  report = list(
    passed = length(active) > 0 && all(accounts$passed) && all(flows) && all(valid_power),
    activeCount = length(active), shocks = active, accounts = accounts,
    positiveFlows = flows, power = power, freight = gaps$report,
    closure = model$closure, swaps = model$.closureSwaps,
    source = model$sourceData$tablo_fingerprint,
    baseline = model$sourceData$data_fingerprint
  )
  if (strict && !report$passed) {
    failed = accounts[!accounts$passed, ]
    reasons = c(
      if (nrow(failed)) sprintf("%s (%s %s, worst at %s)", failed$identity,
                                failed$failedCells, ifelse(failed$failedCells == 1, "cell", "cells"),
                                failed$coordinate),
      if (!length(active)) "no active shocks",
      if (!all(flows)) "nonpositive trade flows",
      if (!all(valid_power)) "invalid tariff powers"
    )
    .gemodelr_abort_validation(
      paste("GTAP preflight failed.", paste(reasons, collapse = ", ")),
      "checkScenario", "checkScenario", "Review the baseline and active shocks",
      fields = list(report = report)
    )
  }
  report
}

.gtap_replay = function(model, scenario, targets, tolerance) {
  if (!is.numeric(tolerance) || length(tolerance) != 1L ||
      !is.finite(tolerance) || tolerance < 0 ||
      !is.numeric(targets) || !is.null(dim(targets)) || any(!is.finite(targets))) {
    stop("Check replay targets and tolerance", call. = FALSE)
  }
  if (!is.list(scenario) || !identical(scenario$source, model$sourceData$tablo_fingerprint) ||
      !identical(scenario$baseline, model$sourceData$data_fingerprint) ||
      !identical(scenario$closure, model$closure) ||
      !identical(scenario$swaps, model$.closureSwaps) ||
      !is.logical(scenario$passed) || !is.numeric(scenario$power) ||
      !(length(model$solution) || length(model$compactOutput))) {
    stop("Use a checkScenario result and a solved model from the same baseline", call. = FALSE)
  }
  d = .gtap_data(model, c("vcif", "vmsb", "qxs"))
  index = .closure_index(model)
  explicit = model$explicitShocks
  if (!length(explicit$labels)) stop("Replay the scenario with setShocks()", call. = FALSE)
  x = .gtap_coordinates(explicit$labels, index)
  total = .shock_totals(x$position, explicit$values)
  applied = setNames(total$values, x$label[total$first])
  if (!setequal(names(applied), names(scenario$shocks)) ||
      !identical(applied, scenario$shocks[names(applied)])) {
    stop("Scenario and replay shocks differ", call. = FALSE)
  }
  power = scenario$power
  expected = actual = numeric()
  if (length(power)) {
    routes = .gtap_coordinates(names(power), index)
    loc = routes$local
    if (any(!routes$exogenous) || any(!is.finite(power) | power <= 0) ||
        any(d$vcif[loc] <= 0 | d$vmsb[loc] <= 0)) {
      stop("Replay requires exogenous tariffs and positive trade flows", call. = FALSE)
    }
    expected = power * scenario$shocks[names(power)]
    actual = 100 * (d$vmsb[loc] / d$vcif[loc] - power)
  }
  if (length(targets)) {
    x = .gtap_coordinates(names(targets), index)
    if (any(!startsWith(x$label, "qxs[")) || anyDuplicated(x$position) ||
        any(x$exogenous) || !identical(unname(dimnames(d$qxs)), unname(dimnames(d$vcif)))) {
      stop("Replay needs distinct endogenous qxs coordinates on the trade axes", call. = FALSE)
    }
    expected = c(expected, setNames(as.numeric(targets), x$label))
    actual = c(actual, as.numeric(d$qxs[x$local]))
  }
  if (!length(expected) || any(!is.finite(c(actual, expected)))) {
    stop("Supply a finite tariff or quantity comparison", call. = FALSE)
  }
  gaps = data.frame(coordinate = names(expected), expected = unname(expected),
                    actual = unname(actual), gap = unname(actual - expected))
  gaps$passed = abs(gaps$gap) <= tolerance
  accounts = .gtap_balance(model, 1e-6, 1e-6)
  list(passed = isTRUE(scenario$passed) && all(gaps$passed) && all(accounts$passed),
       comparisons = gaps, accounts = accounts)
}

# Always rebuild the original, unswapped baseline on a disposable instance.
.gtap_screen = function(model, instruments, targets, fixed, backend,
                        relativeCutoff, relativeTolerance) {
  .gemodelr_require_runtime(model, "screenClosure", model$loadedEngine)
  if (length(model$.closureSwaps) || !length(model$closure) ||
      length(model$solution) || length(model$compactOutput)) {
    stop("Use a freshly loaded model with the unswapped closure", call. = FALSE)
  }
  index = .closure_index(model)
  a = .gtap_coordinates(instruments, index)
  b = .gtap_coordinates(names(targets), index)
  if (any(!a$exogenous) || any(b$exogenous)) {
    stop("Use exogenous instruments and endogenous targets", call. = FALSE)
  }
  instruments = a$label
  names(targets) = b$label
  if (length(fixed)) {
    f = .gtap_coordinates(names(fixed), index)
    if (any(!f$exogenous)) stop("Fixed shocks must be exogenous", call. = FALSE)
    names(fixed) = f$label
  }
  path = tempfile(fileext = ".tab")
  on.exit(unlink(path))
  writeBin(model$sourceData$tablo_source, path)
  probe = GEModel$new()
  probe$loadTablo(path)
  probe$setClosure(model$closure)
  probe$setMemoryBudget(model$memoryBudget)
  prepare = function() {
    probe$setShocks(NULL)
    probe$loadData(model$sourceData$loaded_data, engine = "sparse")
    probe
  }
  checkNames = function(x) {
    is.character(x) && length(x) > 0L && !anyNA(x) &&
      all(nzchar(trimws(x))) && !anyDuplicated(x)
  }
  checkVector = function(x) {
    is.numeric(x) && is.null(dim(x)) && length(x) > 0L &&
      all(is.finite(x)) && checkNames(names(x))
  }
  checkTolerance = function(x) {
    is.numeric(x) && length(x) == 1L && is.finite(x) && x > 0 && x < 1
  }
  if (!checkNames(instruments) ||
      !checkVector(targets) || length(instruments) != length(targets)) {
    stop("Supply distinct instrument names and equally many named target values")
  }
  if (!is.null(fixed) && (!checkVector(fixed) ||
      length(intersect(c(instruments, names(targets)), names(fixed))))) {
    stop("Supply finite named fixed shocks distinct from the instruments and targets")
  }
  if (length(intersect(instruments, names(targets))) ||
      !checkTolerance(relativeCutoff) || !checkTolerance(relativeTolerance)) {
    stop("Check instrument and target names and relative tolerances")
  }
  n = length(targets)
  readResponse = function(shocks) {
    trial = prepare()
    if (!length(shocks)) shocks = setNames(0, instruments[1])
    trial$setShocks(shocks)
    suppressMessages(trial$solveModel(iter = 1L, steps = 1L, engine = "sparse",
      backend = backend, output = "full", postsim = FALSE))
    if (anyDuplicated(names(trial$solution)) ||
        !all(names(targets) %in% names(trial$solution))) {
      stop("Use exact names from the full baseline solution for targets")
    }
    value = unname(trial$solution[names(targets)])
    if (length(value) != n || any(!is.finite(value))) stop("Invalid response")
    value
  }
  # Subtract the intercept to allow a nonzero response under zero shocks.
  intercept = readResponse(NULL)
  reference = if (length(fixed)) readResponse(fixed) else intercept
  response = matrix(0, n, n, dimnames = list(names(targets), instruments))
  for (j in seq_len(n)) {
    response[, j] = readResponse(setNames(1, instruments[j])) - intercept
  }
  decomposition = svd(response)
  singular = decomposition$d
  rank = sum(singular > max(singular) * relativeCutoff)
  gap = as.numeric(targets) - reference
  perpendicular = if (rank == n) numeric(0) else
    as.numeric(crossprod(decomposition$u[, (rank + 1L):n, drop = FALSE], gap))
  norm2 = sparse_scaled_l2
  scale = max(norm2(targets), norm2(reference), norm2(gap))
  distance = norm2(perpendicular)
  prediction = replay = error = NULL
  if (rank == n) {
    # Full rank under the specified cutoff. Independently replay the result.
    prediction = setNames(as.numeric(decomposition$v %*%
      (crossprod(decomposition$u, gap) / singular)), instruments)
    if (any(!is.finite(prediction))) stop("Invalid inferred shock")
    replay = setNames(readResponse(c(fixed, prediction)), names(targets))
    error = norm2(replay - targets)
  }
  list(rank = rank, size = n, singular = singular, condition = if (rank == n)
         max(singular) / min(singular) else Inf,
       distance = distance, scale = scale,
       feasible = distance <= relativeTolerance * scale, unique = rank == n,
       inferred = prediction, replay = replay, replayError = error,
       passed = rank == n && error <= relativeTolerance * scale,
       response = response, reference = setNames(reference, names(targets)))
}
