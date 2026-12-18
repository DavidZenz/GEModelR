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

.gtap_balance = function(model, atol, rtol) {
  for (tol in list(atol, rtol)) {
    if (!is.numeric(tol) || length(tol) != 1L || !is.finite(tol) || tol < 0) {
      stop("Balance tolerances must be finite nonnegative numbers", call. = FALSE)
    }
  }
  d = .gtap_data(model, c(
    "vmsb", "vcif", "vfob", "vxsb", "vtmfsd", "vst", "makeb", "makes",
    "vdfb", "vmfb", "vdfp", "vmfp", "evfp", "vdep", "save",
    "vmpb", "vmgb", "vmib", "vdpb", "vdgb", "vdib",
    "vdpp", "vmpp", "vdgp", "vmgp", "vdip", "vmip", "evfb"
  ))
  .gtap_balance_axes(d)
  # Summarize each identity in its own units. Report the cell with the
  # largest excess over its absolute plus relative tolerance.
  check = function(name, lhs, rhs) {
    if (length(lhs) != length(rhs)) stop("Incompatible GTAP balance dimensions")
    delta = as.numeric(lhs) - as.numeric(rhs)
    scale = pmax(abs(as.numeric(lhs)), abs(as.numeric(rhs)))
    limit = atol + rtol * scale
    if (!length(delta) || any(!is.finite(delta))) stop("Invalid balance totals")
    worst = which.max(abs(delta) - limit)
    address = "world"
    if (!is.null(dimnames(lhs))) {
      indices = arrayInd(worst, dim(lhs))
      address = paste(mapply(function(axis, i) axis[i], dimnames(lhs),
                             as.vector(indices)), collapse = ",")
    } else if (!is.null(names(lhs))) address = names(lhs)[worst]
    data.frame(identity = name, maxAbsolute = max(abs(delta)),
               maxRelative = max(abs(delta) / pmax(scale, .Machine$double.xmin)),
               coordinate = address, residual = delta[worst],
               tolerance = limit[worst], passed = all(abs(delta) <= limit),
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
