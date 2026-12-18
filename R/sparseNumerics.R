# Keep norms factored until a ratio has been formed. The Euclidean norm
# itself need not be representable even when every entry and the ratio are.
sparse_l2_parts = function(value) {
  if (any(!is.finite(value))) {
    stop("Norm received non-finite values", call. = FALSE)
  }
  scale = if (length(value)) max(abs(value)) else 0
  list(scale = scale, unit = if (scale == 0) 0 else
    sqrt(sum((value / scale)^2)))
}

sparse_scaled_l2 = function(value) {
  parts = sparse_l2_parts(value)
  parts$scale * parts$unit
}

# A zero right hand side requires an exactly zero residual. Keep the
# numerator and denominator factored even for subnormal shocks.
sparse_relative_l2 = function(residual, rhs, absolute_floor = 0) {
  r = sparse_l2_parts(residual)
  b = sparse_l2_parts(rhs)
  if (r$scale == 0) return(0)
  if (b$scale == 0 && absolute_floor == 0) return(Inf)
  common = max(absolute_floor, r$scale, b$scale)
  ratio = ((r$scale / common) * r$unit) /
    max(absolute_floor / common, (b$scale / common) * b$unit)
  if (ratio == 0) .Machine$double.xmin * .Machine$double.eps else ratio
}

sparse_compound_percent = function(value, current) {
  if (any(!is.finite(value)) || any(!is.finite(current))) {
    stop("Compounded changes contain non-finite values", call. = FALSE)
  }
  result = value + current + value * (current / 100)
  result[value == -100 | current == -100] = -100
  if (any(!is.finite(result))) {
    stop("Compounded changes contain non-finite values", call. = FALSE)
  }
  result
}

sparse_remaining_percent = function(total, applied) {
  if (any(!is.finite(total)) || any(!is.finite(applied))) {
    stop("Remaining shocks contain non-finite values", call. = FALSE)
  }
  # Add before dividing: 1 + applied / 100 loses accuracy near -100%.
  base = (100 + applied) / 100
  remaining = (total - applied) / base
  remaining[base == 0 & total == applied] = 0
  if (any(!is.finite(remaining))) {
    stop("Remaining shocks cannot be represented as finite changes",
         call. = FALSE)
  }
  remaining
}

.remaining_shock_changes = function(total, applied, ordinary) {
  remaining = total - applied
  percent = !ordinary
  remaining[percent] = sparse_remaining_percent(total[percent], applied[percent])
  if (any(!is.finite(remaining))) {
    stop("Remaining shocks cannot be represented as finite changes",
         call. = FALSE)
  }
  remaining
}

.accumulate_shock_changes = function(applied, current, ordinary) {
  result = applied + current
  percent = !ordinary
  result[percent] = sparse_compound_percent(applied[percent], current[percent])
  if (any(!is.finite(result))) {
    stop("Accumulated shocks contain non-finite changes", call. = FALSE)
  }
  result
}

sparse_compound_rows = function(value) {
  result = setNames(numeric(nrow(value)), rownames(value))
  for (column in seq_len(ncol(value))) {
    result = sparse_compound_percent(result, value[, column])
  }
  result
}

# Schur and BTF blocks are already scaled by their respective builders.
# Never pass a suspect factor on to a native solve or the zero-RHS shortcut.
.checked_block_lu = function(block, order) {
  factor = Matrix::lu(Matrix::drop0(block), order = order)
  pivots = abs(Matrix::diag(factor@U, names = FALSE))
  scale = max(pivots, abs(block@x))
  if (!length(pivots) || !is.finite(scale) || scale == 0 ||
      min(pivots) / scale < 1e-12) {
    stop("Singular or ill-conditioned block. Check closure rank and units.",
         call. = FALSE)
  }
  factor
}

# Keep only scalar evidence from the most recent linear system. The mutable
# record is private to one call and never enters a checkpoint.
.balancing_record = function() {
  list2env(list(attempted = FALSE, passes = 0L, change = NA_real_,
                initial_pivot = NA_real_, balanced_pivot = NA_real_,
                limit_reached = FALSE, accepted = FALSE,
                reason = "factorization failed"), parent = emptyenv())
}

.balancing_result = function(record, accepted) {
  result = as.list(record)
  result$accepted = accepted
  if (accepted) result$reason = if (record$attempted) {
    "accepted after balancing"
  } else "accepted without balancing"
  result[sort(names(result), method = "radix")]
}

# A small LU pivot can reflect the choice of units. For a suspect
# factorization only, retry with scaled equations and unknowns. Keep the
# check on the original, unscaled residual before applying any updates.
.pivot_checked_solution = function(A, rhs, factor, order = NULL, evidence = NULL) {
  limit = 1e-12
  d = abs(Matrix::diag(factor@U, names = FALSE))
  if (!length(d) || any(!is.finite(d)) || any(d == 0)) {
    stop("Missing or invalid LU pivots", call. = FALSE)
  }
  # Comparing pivots only to other pivots misses a nearly dependent
  # column when its units magnify both the column and the final pivot.
  magnitude = max(max(d), Matrix::norm(A, type = "M"))
  if (!is.finite(magnitude)) stop("Invalid matrix scale", call. = FALSE)
  initial = min(d) / magnitude
  if (!is.null(evidence)) {
    evidence$initial_pivot = initial
    evidence$reason = "candidate rejected"
  }
  if (initial >= limit) {
    return(as.numeric(Matrix::solve(factor, as.numeric(rhs), tol = limit)))
  }

  # Balance geometric means of the stored nonzero entries. Multiplying
  # an equation or changing a column's units adds a row or column offset
  # to the log magnitudes. Fit those offsets by alternating averages.
  if (!is.null(evidence)) {
    evidence$attempted = TRUE
    evidence$reason = "invalid scaling"
  }
  B = Matrix::drop0(methods::as(A, "generalMatrix"))
  if (!inherits(B, "dgCMatrix")) B = methods::as(B, "CsparseMatrix")
  if (!inherits(B, "dgCMatrix") || !all(is.finite(B@x))) {
    stop("Expected a finite real compressed sparse matrix", call. = FALSE)
  }
  pattern = B
  pattern@x = log2(abs(B@x))
  byRow = Matrix::rowSums(pattern)
  byColumn = Matrix::colSums(pattern)
  pattern@x = rep(1, length(pattern@x))
  rowCount = Matrix::rowSums(pattern)
  columnCount = Matrix::colSums(pattern)
  if (any(rowCount == 0) || any(columnCount == 0)) {
    stop("Cannot scale an empty equation or column", call. = FALSE)
  }
  logColumns = numeric(ncol(B))
  # Slowly connected patterns may need more than twelve sweeps. The
  # stopping rule only bounds scaling work. Acceptance still requires
  # the pivot test below and a residual in the original units.
  logRows = numeric(nrow(B))
  for (pass in seq_len(48L)) {
    nextRows = (byRow - as.numeric(pattern %*% logColumns)) / rowCount
    fromRows = as.numeric(Matrix::crossprod(pattern, nextRows))
    nextColumns = (byColumn - fromRows) / columnCount
    change = max(abs(nextRows - logRows), abs(nextColumns - logColumns))
    if (!is.finite(change)) stop("Non-finite balancing step", call. = FALSE)
    logRows = nextRows
    logColumns = nextColumns
    if (pass >= 12L && change < 1e-8) break
  }
  if (!is.null(evidence)) {
    evidence$passes = pass
    evidence$change = change
    evidence$limit_reached = pass == 48L
  }
  rows = 2^logRows
  columns = 2^logColumns
  inverse = c(1 / rows, 1 / columns)
  if (any(!is.finite(inverse)) || any(inverse <= 0)) {
    stop("Cannot represent the equation or column scaling", call. = FALSE)
  }
  B = Matrix::Diagonal(x = 1 / rows) %*% B %*% Matrix::Diagonal(x = 1 / columns)
  if (any(!is.finite(B@x)) || any(B@x == 0) || length(B@x) != length(pattern@x)) {
    stop("Invalid coefficient after rescaling", call. = FALSE)
  }
  if (!is.null(evidence)) evidence$reason = "balanced factorization failed"
  refactor = if (is.null(order)) Matrix::lu(B) else Matrix::lu(B, order = order)
  pivots = abs(Matrix::diag(refactor@U, names = FALSE))
  relative = if (length(pivots)) min(pivots) / max(pivots, abs(B@x)) else NA_real_
  if (!is.null(evidence)) {
    evidence$balanced_pivot = relative
    evidence$reason = "small or invalid balanced pivot"
  }
  if (!is.finite(relative) || relative < limit) {
    stop("Small pivot after balancing the equations", call. = FALSE)
  }
  if (!is.null(evidence)) evidence$reason = "balanced candidate rejected"
  y = Matrix::solve(refactor, as.numeric(rhs) / rows, tol = limit)
  as.numeric(y) / columns
}
