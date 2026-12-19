# Exact structured elimination for large GTAP-like TABLO systems.

sparse_elimination_cpp = function() {
  list(
    eliminate = GEModelR_eliminate_blocks,
    reconstruct = GEModelR_reconstruct_blocks
  )
}

sparse_elimination_sequence = function(domains, index, selected_sets, n,
                                       variable = FALSE) {
  n = as.integer(n)
  if (!length(domains)) return(integer(n))
  lengths = vapply(domains, function(domain) {
    length(index$sets[[domain$set]]$values)
  }, integer(1))
  seen = list()
  values = vector("list", length(selected_sets))
  for (id in seq_along(selected_sets)) {
    set_name = selected_sets[[id]]
    occurrence = if (is.null(seen[[set_name]])) 1L else seen[[set_name]] + 1L
    seen[[set_name]] = occurrence
    positions = which(vapply(domains, function(domain) {
      identical(domain$set, set_name)
    }, logical(1)))
    if (length(positions) < occurrence) return(integer(n))
    position = positions[[occurrence]]
    before = if (position == 1L) 1 else {
      prod(lengths[seq_len(position - 1L)])
    }
    after = if (position == length(lengths)) 1 else {
      prod(lengths[(position + 1L):length(lengths)])
    }
    values[[id]] = if (variable) {
      as.integer(rep(rep(seq_len(lengths[[position]]), each = before),
                     times = after))
    } else {
      as.integer(rep(rep(seq_len(lengths[[position]]), each = after),
                     times = before))
    }
  }
  code = numeric(n)
  multiplier = 1
  for (id in seq_along(selected_sets)) {
    code = code + values[[id]] * multiplier
    multiplier = multiplier * (
      length(index$sets[[selected_sets[[id]]]]$values) + 1
    )
  }
  as.integer(code)
}

sparse_elimination_family = function(index, state, selected_sets,
                                     variable_names, equation_names) {
  inverse = integer(index$endogenous_count)
  inverse[index$column_order] = seq_along(index$column_order)
  row_group = rep.int(-1L, index$equation_count)
  column_group = rep.int(-1L, index$endogenous_count)
  for (equation in index$equations) {
    if (!(equation$name %in% equation_names)) next
    if (any(vapply(equation$domains, function(domain) {
      !is.null(domain$predicate)
    }, logical(1)))) {
      stop(sprintf(
        "Structured elimination does not support conditional block %s",
        equation$name
      ), call. = FALSE)
    }
    rows = seq.int(equation$row_start, equation$row_end)
    values = sparse_elimination_sequence(
      equation$domains, index, selected_sets, equation$n
    )
    if (length(values) != equation$n || any(values == 0L)) {
      stop(sprintf("Cannot map equation family %s to elimination blocks",
                   equation$name), call. = FALSE)
    }
    row_group[rows] = values
  }
  for (variable in index$variables) {
    if (isTRUE(variable$exogenous) ||
        !(variable$name %in% variable_names)) next
    positions = seq.int(variable$endo_start, length.out = variable$n)
    columns = inverse[positions]
    values = sparse_elimination_sequence(
      variable$domains, index, selected_sets, variable$n, variable = TRUE
    )
    if (length(values) != variable$n || any(values == 0L)) {
      stop(sprintf("Cannot map variable family %s to elimination blocks",
                   variable$name), call. = FALSE)
    }
    column_group[columns] = values
  }
  row_values = sort(unique(row_group[row_group >= 0L]))
  column_values = sort(unique(column_group[column_group >= 0L]))
  if (!identical(row_values, column_values)) {
    stop("Structured elimination row/column block IDs do not match",
         call. = FALSE)
  }
  if (!length(row_values)) {
    stop("No matching structured elimination blocks. Use backend = 'Matrix' for this layout.",
         call. = FALSE)
  }
  remap = integer(max(row_values) + 1L)
  remap[row_values + 1L] = seq_along(row_values) - 1L
  row_group[row_group >= 0L] = remap[row_group[row_group >= 0L] + 1L]
  column_group[column_group >= 0L] =
    remap[column_group[column_group >= 0L] + 1L]
  list(
    row_group = as.integer(row_group),
    column_group = as.integer(column_group),
    n_groups = length(row_values)
  )
}

sparse_compact_elimination_partition = function(row_group, column_group,
                                                n_groups) {
  row_group = as.integer(row_group)
  column_group = as.integer(column_group)
  n_groups = as.integer(n_groups)
  if (length(row_group) != length(column_group) || n_groups < 1L) {
    stop("Invalid structured elimination partition", call. = FALSE)
  }
  if (any(row_group < -1L | row_group >= n_groups) ||
      any(column_group < -1L | column_group >= n_groups)) {
    stop("Structured elimination partition contains an invalid block",
         call. = FALSE)
  }
  row_counts = tabulate(row_group[row_group >= 0L] + 1L,
                        nbins = n_groups)
  column_counts = tabulate(column_group[column_group >= 0L] + 1L,
                           nbins = n_groups)
  if (any(row_counts != column_counts)) {
    stop("Structured elimination partition has non-square blocks",
         call. = FALSE)
  }
  keep = which(row_counts > 0L)
  if (!length(keep)) return(NULL)
  remap = rep.int(-1L, n_groups)
  remap[keep] = seq_along(keep) - 1L
  take = row_group >= 0L
  row_group[take] = remap[row_group[take] + 1L]
  take = column_group >= 0L
  column_group[take] = remap[column_group[take] + 1L]
  list(
    row_group = row_group,
    column_group = column_group,
    n_groups = as.integer(length(keep))
  )
}

sparse_gtap_elimination_partition = function(index, state) {
  production = sparse_elimination_family(
    index, state, c("comm", "acts", "reg"),
    c("qfd", "qfm", "pfd", "pfm", "ps", "qca", "pca", "pfa",
      "qfa", "afa"),
    c("e_qfa", "e_qfd", "e_qfm", "e_pfa", "e_afa", "e_qca",
      "e_ps", "e_pca", "e_pfd", "e_pfm")
  )
  bilateral = sparse_elimination_family(
    index, state, c("comm", "reg", "reg"),
    c("qxs", "pfob", "pcif", "pmds", "ptrans", "qtmfsd", "atmfsd"),
    c("e_qxs", "e_ptrans", "e_pfob", "e_pcif", "e_pmds",
      "e_qtmfsd", "e_atmfsd")
  )
  row_group = production$row_group
  column_group = production$column_group
  offset = production$n_groups
  take = bilateral$row_group >= 0L
  if (any(row_group[take] >= 0L)) {
    stop("Production and bilateral elimination families overlap",
         call. = FALSE)
  }
  row_group[take] = bilateral$row_group[take] + offset
  take = bilateral$column_group >= 0L
  if (any(column_group[take] >= 0L)) {
    stop("Production and bilateral elimination variables overlap",
         call. = FALSE)
  }
  column_group[take] = bilateral$column_group[take] + offset
  first = list(
    row_group = as.integer(row_group),
    column_group = as.integer(column_group),
    n_groups = as.integer(production$n_groups + bilateral$n_groups),
    production_groups = production$n_groups,
    bilateral_groups = bilateral$n_groups
  )
  endowment = tryCatch(
    sparse_elimination_family(
      index, state, c("acts", "reg"),
      c("pes", "qes", "peb", "qfe", "pfe", "afe"),
      c("e_qfe", "e_afe", "e_pfe", "e_pes", "e_peb",
        "e_qes1", "e_qes2", "e_qes3")
    ),
    error = function(error) NULL
  )
  list(
    swap_columns = match(index$swaps$column, index$column_order),
    row_group = first$row_group,
    column_group = first$column_group,
    n_groups = first$n_groups,
    production_groups = production$n_groups,
    bilateral_groups = bilateral$n_groups,
    stages = c(
      list(first = first),
      if (is.null(endowment)) list() else list(endowment = endowment)
    ),
    external = tryCatch(
      sparse_external_block_partition(index, state),
      error = function(error) NULL
    )
  )
}

# Keep a replacement in its original slot when its nonzeros are local.
# A cross-block column instead stays in the reduced system with its paired
# equation. If the permutation lacks such a pair, retain that local block.
.sparse_match_swapped_columns = function(A, rows, columns, swapped) {
  swapped = swapped[!is.na(swapped)]
  local = swapped[columns[swapped] >= 0L]
  retained = integer()
  for (j in local) {
    first = A@p[j] + 1L
    last = A@p[j + 1L]
    group = columns[j]
    if (group < 0L) next
    if (first <= last) {
      neighbors = rows[A@i[first:last] + 1L]
      if (all(neighbors < 0L | neighbors == group)) next
    }
    if (rows[j] == group) {
      rows[j] = columns[j] = -1L
    } else {
      rows[rows == group] = -1L
      columns[columns == group] = -1L
    }
    retained = c(retained, group)
  }
  list(rows = rows, columns = columns, swapped = length(local),
       retained = length(unique(retained)))
}

sparse_btf_solve = function(A, rhs, lu_order = 3L) {
  if (!inherits(A, "sparseMatrix") || nrow(A) != ncol(A)) {
    stop("BTF solver requires a square sparse matrix", call. = FALSE)
  }
  check_rank = is.null(rhs)
  rhs = as.numeric(rhs)
  if (!check_rank && (length(rhs) != nrow(A) || any(!is.finite(rhs)))) {
    stop("BTF solver received an invalid right-hand side", call. = FALSE)
  }
  decomposition = Matrix::dmperm(A, nAns = 4L, seed = 0L)
  row_sizes = diff(decomposition$r)
  column_sizes = diff(decomposition$s)
  if (!identical(row_sizes, column_sizes)) {
    stop("BTF decomposition has non-square diagonal blocks", call. = FALSE)
  }
  permuted = A[decomposition$p, decomposition$q, drop = FALSE]
  permuted_rhs = if (!check_rank) rhs[decomposition$p]
  solution = if (!check_rank) numeric(nrow(A))
  for (block in rev(seq_along(row_sizes))) {
    row_start = decomposition$r[[block]] + 1L
    row_end = decomposition$r[[block + 1L]]
    column_start = decomposition$s[[block]] + 1L
    column_end = decomposition$s[[block + 1L]]
    size = row_end - row_start + 1L
    if (size == 1L) {
      column = column_start
      row = row_start
      first = permuted@p[[column]] + 1L
      last = permuted@p[[column + 1L]]
      if (first > last) stop("BTF singleton has no coefficient", call. = FALSE)
      positions = first:last
      diagonal = sum(permuted@x[positions][
        permuted@i[positions] == row - 1L
      ])
      if (!is.finite(diagonal) || diagonal == 0) {
        stop(sprintf("BTF singleton block %s has a zero pivot", block),
             call. = FALSE)
      }
      if (check_rank) next
      value = permuted_rhs[[row]] / diagonal
      solution[[column]] = value
      earlier = positions[permuted@i[positions] < row - 1L]
      if (length(earlier)) {
        permuted_rhs[permuted@i[earlier] + 1L] =
          permuted_rhs[permuted@i[earlier] + 1L] -
          permuted@x[earlier] * value
      }
    } else {
      rows = row_start:row_end
      columns = column_start:column_end
      local = permuted[rows, columns, drop = FALSE]
      factor = tryCatch(
        .checked_block_lu(local, lu_order),
        error = function(error) error
      )
      if (inherits(factor, "error")) {
        stop(sprintf(
          "BTF factorization failed in block %s (size %s): %s",
          block, size, conditionMessage(factor)
        ), call. = FALSE)
      }
      if (check_rank) {
        rm(local, factor)
        next
      }
      local_solution = tryCatch(
        as.numeric(Matrix::solve(factor, permuted_rhs[rows])),
        error = function(error) error
      )
      if (inherits(local_solution, "error") ||
          any(!is.finite(local_solution))) {
        message = if (inherits(local_solution, "error")) {
          conditionMessage(local_solution)
        } else "non-finite block solution"
        stop(sprintf("BTF solve failed in block %s: %s", block, message),
             call. = FALSE)
      }
      solution[columns] = local_solution
      if (row_start > 1L) {
        update = permuted[seq_len(row_start - 1L), columns, drop = FALSE] %*%
          local_solution
        permuted_rhs[seq_len(row_start - 1L)] =
          permuted_rhs[seq_len(row_start - 1L)] - as.numeric(update)
      }
      rm(local, factor, local_solution)
    }
  }
  if (check_rank) return(invisible(TRUE))
  result = numeric(length(solution))
  result[decomposition$q] = solution
  if (any(!is.finite(result))) stop("BTF returned a non-finite solution",
                                   call. = FALSE)
  result
}

sparse_exact_structured_solve = function(A, rhs, partition,
                                         lu_order = 3L,
                                         pivot_tolerance = 1e-12,
                                         reduced_solver = c("btf", "schur")) {
  reduced_solver = match.arg(reduced_solver)
  if (identical(reduced_solver, "schur")) {
    .identity_guard_old_options(c(
      "tabloToR.sparse.schur_region_batch_size",
      "tabloToR.sparse.schur_panel_size",
      "tabloToR.sparse.schur_restart",
      "tabloToR.sparse.schur_max_iterations",
      "tabloToR.sparse.schur_tolerance"
    ))
  }
  compiled = sparse_elimination_cpp()
  rhs = as.numeric(rhs)
  if (length(rhs) != nrow(A) || nrow(A) != ncol(A)) {
    stop("Structured sparse solve received incompatible dimensions",
         call. = FALSE)
  }
  stages = if (!is.null(partition$stages) &&
               length(partition$stages)) {
    partition$stages
  } else list(partition)
  current_A = A
  current_rhs = rhs
  original_rows = seq_len(nrow(A))
  original_columns = seq_len(ncol(A))
  records = list()
  stage_diagnostics = vector("list", length(stages))
  product_upper = 0
  max_block = 0L
  for (stage_id in seq_along(stages)) {
    stage = stages[[stage_id]]
    if (is.null(stage) || is.null(stage$row_group)) next
    if (length(stage$row_group) != nrow(A) ||
        length(stage$column_group) != ncol(A)) {
      stop("Structured elimination stages must use original coordinates",
           call. = FALSE)
    }
    row_group = stage$row_group[original_rows]
    column_group = stage$column_group[original_columns]
    matched = .sparse_match_swapped_columns(
      current_A, row_group, column_group,
      if (length(partition$swap_columns)) {
        match(partition$swap_columns, original_columns)
      } else integer()
    )
    row_group = matched$rows
    column_group = matched$columns
    effective = tryCatch(
      sparse_compact_elimination_partition(
        row_group, column_group, stage$n_groups
      ),
      error = function(error) error
    )
    if (inherits(effective, "error")) {
      if (stage_id == 1L) stop(conditionMessage(effective), call. = FALSE)
      stage_diagnostics[[stage_id]] = list(
        applied = FALSE, reason = conditionMessage(effective)
      )
      next
    }
    if (is.null(effective)) {
      stage_diagnostics[[stage_id]] = list(applied = FALSE,
                                           reason = "empty")
      next
    }
    if (length(partition$product_budget)) {
      attr(effective$row_group, "product_budget") = partition$product_budget
    }
    result = tryCatch(
      compiled$eliminate(
        current_A, current_rhs, effective$row_group,
        effective$column_group, effective$n_groups,
        as.numeric(pivot_tolerance)
      ),
      error = function(error) error
    )
    if (inherits(result, "error")) {
      if (stage_id == 1L) stop(conditionMessage(result), call. = FALSE)
      stage_diagnostics[[stage_id]] = list(
        applied = FALSE, reason = conditionMessage(result)
      )
      next
    }
    singular = if (isTRUE(result$ok)) integer() else {
      sort(unique(as.integer(result$singular_groups)))
    }
    if (length(singular)) {
      effective$row_group[effective$row_group %in% singular] = -1L
      effective$column_group[effective$column_group %in% singular] = -1L
      effective = sparse_compact_elimination_partition(
        effective$row_group, effective$column_group,
        effective$n_groups
      )
      if (is.null(effective)) {
        stage_diagnostics[[stage_id]] = list(
          applied = FALSE, reason = "all local blocks singular",
          singular_groups = length(singular)
        )
        next
      }
      if (length(partition$product_budget)) {
        attr(effective$row_group, "product_budget") = partition$product_budget
      }
      result = tryCatch(
        compiled$eliminate(
          current_A, current_rhs, effective$row_group,
          effective$column_group, effective$n_groups,
          as.numeric(pivot_tolerance)
        ),
        error = function(error) error
      )
      if (inherits(result, "error") || !isTRUE(result$ok)) {
        message = if (inherits(result, "error")) {
          conditionMessage(result)
        } else sprintf("%s singular local block(s)", result$singular_count)
        if (stage_id == 1L) stop(message, call. = FALSE)
        stage_diagnostics[[stage_id]] = list(
          applied = FALSE, reason = message,
          singular_groups = length(singular)
        )
        next
      }
    }
    records[[length(records) + 1L]] = list(
      A = current_A, rhs = current_rhs,
      row_group = effective$row_group,
      column_group = effective$column_group,
      n_groups = effective$n_groups
    )
    stage_diagnostics[[stage_id]] = list(
      applied = TRUE, eliminated_groups = effective$n_groups,
      swapped_columns = matched$swapped,
      unmatched_groups = matched$retained,
      eliminated_dimension = nrow(current_A) - result$kept_dimension,
      fill_ratio = length(result$A@x) / max(1, length(current_A@x)),
      estimated_product_bytes = result$product_bytes,
      reduced_dimension = result$kept_dimension,
      reduced_nnz = length(result$A@x),
      singular_groups = length(singular)
    )
    product_upper = product_upper + result$product_upper
    max_block = max(max_block, result$max_block)
    current_A = result$A
    current_rhs = result$rhs
    original_rows = original_rows[effective$row_group < 0L]
    original_columns = original_columns[effective$column_group < 0L]
    rm(result)
  }
  reduced_diagnostics = list()
  if (identical(reduced_solver, "schur")) {
    external = partition$external
    if (is.null(external)) {
      stop("Structured Schur solver requires an external comm/reg partition",
           call. = FALSE)
    }
    external_rows = external$row_group[original_rows]
    external_columns = external$column_group[original_columns]
    if (any(external_rows < 0L) || any(external_columns < 0L)) {
      stop("Structured Schur solver found mixed groups after elimination",
           call. = FALSE)
    }
    # A replacement that survived local elimination can now couple
    # different commodities or remove a regional pivot. Move it and the
    # corresponding equation together, keeping each remaining block square.
    # Row and column offsets can differ after the local elimination stages.
    promoted = 0L
    if (length(partition$swap_columns)) {
      rows = match(partition$swap_columns, original_rows)
      columns = match(partition$swap_columns, original_columns)
      keep = !is.na(rows) & !is.na(columns)
      rows = rows[keep]
      columns = columns[keep]
      paired = external_rows[rows] == external_columns[columns] &
        external_columns[columns] != external$global_group
      external_rows[rows[paired]] = external$global_group
      external_columns[columns[paired]] = external$global_group
      promoted = sum(paired)
    }
    memory = .sparse_reduced_memory(
      partition, records, current_A, current_rhs, external_rows
    )
    # Elimination preserves the residual on the kept rows, but can
    # increase the RHS norm. Budget its relative error in original units.
    requested_tolerance = getOption("GEModelR.sparse.schur_tolerance")
    tolerance = if (!is.null(requested_tolerance)) requested_tolerance else 2e-7
    if (!is.numeric(tolerance) || length(tolerance) != 1L ||
        !is.finite(tolerance) || tolerance <= 0) {
      stop("GEModelR.sparse.schur_tolerance must be a positive finite number",
           call. = FALSE)
    }
    if (length(records)) {
      growth = max(1, sparse_relative_l2(current_rhs, rhs))
      limit = getOption("GEModelR.sparse.structured_residual_tolerance", 2e-7)
      tolerance = min(tolerance, max(10 * .Machine$double.eps, limit / growth))
    }
    reduced_result = sparse_exact_schur_solve(
      current_A, current_rhs, external_rows, external_columns,
      external$commodity_count, external$region_count,
      external$global_group,
      lu_order = lu_order,
      region_batch_size = getOption("GEModelR.sparse.schur_region_batch_size", 8L),
      panel_size = getOption("GEModelR.sparse.schur_panel_size", 64L),
      restart = getOption("GEModelR.sparse.schur_restart", 80L),
      max_iterations = getOption("GEModelR.sparse.schur_max_iterations", 500L),
      tolerance = tolerance,
      iteration_tolerance = if (is.null(requested_tolerance)) {
        min(tolerance, 1e-12)
      } else tolerance,
      true_residual_frequency = getOption(
        "GEModelR.sparse.schur_true_residual_frequency", 1L
      )
    )
    if (!isTRUE(reduced_result$converged)) {
      stop(sprintf(
        "Structured Schur FGMRES did not converge: true residual %.3e",
        reduced_result$diagnostics$true_relative_residual
      ), call. = FALSE)
    }
    reduced_solution = reduced_result$solution
    reduced_diagnostics = reduced_result$diagnostics
    reduced_diagnostics$global_swap_pairs = promoted
    reduced_diagnostics$reduced_tolerance = tolerance
    rm(reduced_result)
    gc(verbose = FALSE)
  } else {
    memory = .sparse_reduced_memory(partition, records, current_A, current_rhs)
    reduced_solution = sparse_btf_solve(current_A, current_rhs, lu_order)
  }
  solution = reduced_solution
  if (length(records)) for (stage_id in rev(seq_along(records))) {
    record = records[[stage_id]]
    solution = compiled$reconstruct(
      record$A, record$rhs, solution,
      record$row_group, record$column_group,
      as.integer(record$n_groups), as.numeric(pivot_tolerance)
    )
  }
  list(
    solution = as.numeric(solution),
    reduced_memory = memory,
    reduced_dimension = nrow(current_A),
    reduced_nnz = length(current_A@x),
    eliminated_groups = if (length(records)) {
      sum(vapply(records, function(record) record$n_groups, integer(1)))
    } else 0L,
    product_upper = product_upper,
    max_block = max_block,
    stage_count = length(records),
    reduced_solver = reduced_solver,
    reduced_diagnostics = reduced_diagnostics,
    stage_diagnostics = stage_diagnostics
  )
}
