# Arithmetic on R arrays is positional. Equal dimensions alone cannot
# distinguish a permuted region or commodity axis from a valid account.
.gtap_balance_axes = function(d) {
  commodity = rownames(d$vcif)
  region = dimnames(d$vcif)[[2L]]
  activity = dimnames(d$makeb)[[2L]]
  margin = rownames(d$vst)
  factor = rownames(d$evfb)
  check = function(fields, ...) {
    expected = list(...)
    for (field in fields) {
      value = d[[field]]
      axes = unname(dimnames(value))
      if (is.null(dim(value)) && length(expected) == 1L) axes = list(names(value))
      if (!identical(axes, expected) || any(!lengths(expected))) {
        stop("Incompatible GTAP balance axes for ", field, call. = FALSE)
      }
    }
  }
  check(c("vcif", "vmsb", "vxsb", "vfob"), commodity, region, region)
  check("vtmfsd", margin, commodity, region, region)
  check("vst", margin, region)
  check(c("makeb", "makes", "vdfb", "vmfb", "vdfp", "vmfp"),
        commodity, activity, region)
  check(c("evfb", "evfp"), factor, activity, region)
  check(c("vmpb", "vmgb", "vmib", "vdpb", "vdgb", "vdib",
          "vdpp", "vmpp", "vdgp", "vmgp", "vdip", "vmip"), commodity, region)
  check(c("vdep", "save"), region)
  invisible(NULL)
}

.gtap_balance_inputs = function(model) {
  d = .gtap_data(model, c(
    "vmsb", "vcif", "vfob", "vxsb", "vtmfsd", "vst", "makeb", "makes",
    "vdfb", "vmfb", "vdfp", "vmfp", "evfp", "vdep", "save",
    "vmpb", "vmgb", "vmib", "vdpb", "vdgb", "vdib",
    "vdpp", "vmpp", "vdgp", "vmgp", "vdip", "vmip", "evfb"
  ))
  .gtap_balance_axes(d)
  d
}

.gtap_balance = function(model, atol, rtol) {
  for (tol in list(atol, rtol)) {
    if (!is.numeric(tol) || length(tol) != 1L || !is.finite(tol) || tol < 0) {
      stop("Balance tolerances must be finite nonnegative numbers", call. = FALSE)
    }
  }
  .gtap_accounts(.gtap_balance_inputs(model), atol, rtol)
}

# Use the same cell test for the account summary and the adjustment list.
.gtap_differences = function(lhs, rhs, atol = 1e-6, rtol = 1e-6) {
  if (length(lhs) != length(rhs)) stop("Incompatible GTAP balance dimensions")
  lhs = as.numeric(lhs)
  rhs = as.numeric(rhs)
  delta = lhs - rhs
  if (!length(delta) || any(!is.finite(delta))) stop("Invalid balance totals")
  scale = pmax(abs(lhs), abs(rhs))
  limit = atol + rtol * scale
  list(delta = delta, scale = scale, limit = limit, failed = which(abs(delta) > limit))
}

.gtap_accounts = function(d, atol = 1e-6, rtol = 1e-6) {
  # Summarize each identity in its own units. Report the cell with the
  # largest excess over its absolute plus relative tolerance.
  check = function(name, lhs, rhs) {
    test = .gtap_differences(lhs, rhs, atol, rtol)
    worst = which.max(abs(test$delta) - test$limit)
    address = "world"
    if (!is.null(dimnames(lhs))) {
      indices = arrayInd(worst, dim(lhs))
      address = paste(mapply(function(axis, i) axis[i], dimnames(lhs),
                             as.vector(indices)), collapse = ",")
    } else if (!is.null(names(lhs))) address = names(lhs)[worst]
    data.frame(identity = name, maxAbsolute = max(abs(test$delta)),
               maxRelative = max(abs(test$delta) / pmax(test$scale, .Machine$double.xmin)),
               coordinate = address, residual = test$delta[worst],
               tolerance = test$limit[worst], passed = !length(test$failed),
               failedCells = length(test$failed),
               stringsAsFactors = FALSE, row.names = NULL)
  }
  byRegion = function(a) colSums(a, dims = 2L)
  byGood = function(a) apply(a, c(1L, 3L), sum)
  imported = byGood(d$vmfb) + d$vmpb + d$vmgb + d$vmib
  exported = rowSums(d$vxsb, dims = 2L)
  domestic = byGood(d$vdfb) + d$vdpb + d$vdgb + d$vdib + exported
  margins = dimnames(d$vst)[[1L]]
  if (!length(margins) || !all(margins %in% rownames(domestic))) {
    stop("Missing GTAP margin commodities", call. = FALSE)
  }
  domestic[margins, ] = domestic[margins, , drop = FALSE] + d$vst
  inputs = colSums(d$vdfp + d$vmfp) + colSums(d$evfp)
  investment = colSums(d$vdip + d$vmip)
  consumption = colSums(d$vdpp + d$vmpp + d$vdgp + d$vmgp)
  finalTax = consumption + investment -
    colSums(d$vdpb + d$vmpb + d$vdgb + d$vmgb + d$vdib + d$vmib)
  productionTax = byRegion(d$vdfp + d$vmfp - d$vdfb - d$vmfb) +
    byRegion(d$makeb - d$makes) + byRegion(d$evfp - d$evfb)
  borderTax = colSums(rowSums(d$vfob - d$vxsb, dims = 2L)) +
    byRegion(d$vmsb - d$vcif)
  income = byRegion(d$evfb) - as.numeric(d$vdep) + finalTax + productionTax + borderTax
  rbind(
    check("imports", byGood(d$vmsb), imported),
    check("domestic", byGood(d$makeb), domestic),
    check("zeroProfit", colSums(d$makes), inputs),
    check("cif", d$vcif, d$vfob + colSums(d$vtmfsd)),
    check("margins", rowSums(d$vst), rowSums(d$vtmfsd)),
    check("income", income, consumption + as.numeric(d$save)),
    check("savingInvestment", sum(d$save), sum(investment) - sum(d$vdep))
  )
}

# The transport mode is the fastest moving axis of VTMFSD. Each trade
# coordinate therefore identifies one consecutive group of mode values.
.gtap_freight_gaps = function(d) {
  freight = colSums(d$vtmfsd)
  test = .gtap_differences(d$vcif, d$vfob + freight)
  index = test$failed
  cells = arrayInd(index, dim(d$vcif))
  labels = dimnames(d$vcif)
  report = data.frame(
    commodity = labels[[1L]][cells[, 1L]], source = labels[[2L]][cells[, 2L]],
    destination = labels[[3L]][cells[, 3L]], residual = test$delta[index],
    tolerance = test$limit[index], currentFreight = freight[index],
    requiredFreight = d$vcif[index] - d$vfob[index],
    stringsAsFactors = FALSE, row.names = NULL
  )
  list(index = index, report = report)
}

.gtap_reconcile_freight = function(model) {
  if (length(model$solution) || length(model$compactOutput)) {
    stop("Reconcile freight on a freshly loaded baseline", call. = FALSE)
  }
  d = .gtap_balance_inputs(model)
  if (any(d$vtmfsd < 0) || any(d$vcif < 0) || any(d$vfob < 0)) {
    stop("GTAP freight, CIF and FOB must be nonnegative", call. = FALSE)
  }
  db = model$sourceData$loaded_data
  if (!is.list(db$gtapdata)) stop("Missing gtapdata input", call. = FALSE)
  gaps = .gtap_freight_gaps(d)
  changes = gaps$report
  if (nrow(changes)) {
    # Adjust only the transport header in a copy of the input database.
    # Never update runtime coefficients without recalculating their dependents.
    read = .gtap_freight_read(model)
    original = db$gtapdata[[read$header]]
    if (!is.numeric(original) || !identical(as.numeric(original),
        as.numeric(.gtap_restore_header(original, d$vtmfsd, read)))) {
      stop("Transport header does not match the loaded baseline", call. = FALSE)
    }
    invalid = which(changes$currentFreight <= 0 | changes$requiredFreight <= 0)
    if (length(invalid)) {
      first = changes[invalid[1L], ]
      stop("Cannot preserve mode shares without positive current and required freight at ",
           paste(first$commodity, first$source, first$destination, sep = ","), call. = FALSE)
    }
    modes = dim(d$vtmfsd)[1L]
    at = rep((gaps$index - 1) * modes, each = modes) + seq_len(modes)
    old = d$vtmfsd[at]
    multiplier = changes$requiredFreight / changes$currentFreight
    adjusted = old * rep(multiplier, each = modes)
    if (any(!is.finite(adjusted)) || any((adjusted > 0) != (old > 0))) {
      stop("Freight adjustment cannot preserve the active modes", call. = FALSE)
    }
    d$vtmfsd[at] = adjusted
    db$gtapdata[[read$header]] = .gtap_restore_header(original, d$vtmfsd, read)
  }
  accounts = .gtap_accounts(d)
  if (!all(accounts$passed)) {
    failed = accounts[!accounts$passed, ]
    .gemodelr_abort_validation(
      paste("GTAP accounts still fail after checking freight for",
            paste(failed$identity, "at", failed$coordinate, collapse = ", ")),
      "reconcileFreight", "loadData", "Review the original GTAP inputs",
      fields = list(accounts = accounts, changes = changes)
    )
  }
  list(database = db, changes = changes, accounts = accounts)
}
