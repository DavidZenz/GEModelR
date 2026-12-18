.sparse_backend_ids = c(
  "Matrix", "SuiteSparse", "SparseM", "StructuredSchur",
  "StructuredSchurFGMRES", "StructuredSchurFGMRESCpp"
)

.sparse_validate_controls = function(backend) {
  for (key in c("GEModelR.sparse.auto_order", "GEModelR.sparse.cache_positions")) {
    value = getOption(key, FALSE)
    if (!is.logical(value) || length(value) != 1L || !is.null(dim(value)) || is.na(value)) {
      stop(key, " must be TRUE or FALSE", call. = FALSE)
    }
  }
  limit = getOption("GEModelR.sparse.structured_residual_tolerance", 2e-7)
  if (!is.numeric(limit) || length(limit) != 1L || !is.null(dim(limit)) ||
      !is.finite(limit) || limit < 0 || limit > 2e-7) {
    stop("GEModelR.sparse.structured_residual_tolerance must be between 0 and 2e-7",
         call. = FALSE)
  }
  if (backend == "Matrix" || startsWith(backend, "StructuredSchur")) {
    order = .sparse_integer_control(getOption("GEModelR.sparse.lu_order", 3L))
    if (is.na(order) || order > 3L) {
      stop("GEModelR.sparse.lu_order must be an integer from 0 to 3", call. = FALSE)
    }
  }
  if (startsWith(backend, "StructuredSchurFGMRES")) {
    controls = c("panel_size", "region_batch_size", "restart", "max_iterations",
                 "true_residual_frequency", "validation_chunk_size", "refinement_iterations")
    if (backend == "StructuredSchurFGMRESCpp") controls = c(controls, "cpp_threads")
    for (field in controls) {
      key = paste0("GEModelR.sparse.schur_", field)
      value = .sparse_integer_control(getOption(key, 1L))
      if (is.na(value) || (value == 0L && field != "refinement_iterations") ||
          (field == "restart" && value == .Machine$integer.max)) {
        stop(key, " must be a supported scalar integer", call. = FALSE)
      }
    }
    tol = getOption("GEModelR.sparse.schur_tolerance", 2e-7)
    if (!is.numeric(tol) || length(tol) != 1L || !is.null(dim(tol)) ||
        !is.finite(tol) || tol <= 0) {
      stop("GEModelR.sparse.schur_tolerance must be a positive finite number", call. = FALSE)
    }
  }
  invisible(NULL)
}

# Share partition construction and accounting between the public estimate
# and the budget check. An estimate never assembles or factors the system.
.sparse_memory_preflight = function(model, index, state, budget, postsim, backend) {
  .sparse_validate_controls(backend)
  partition = NULL
  if (backend %in% c("StructuredSchur", "StructuredSchurFGMRES",
                     "StructuredSchurFGMRESCpp")) {
    index$column_order = sparse_lhs_column_order(index, state)
    if (is.null(index$column_order)) {
      stop("StructuredSchur backend could not construct a column order",
           call. = FALSE)
    }
    partition = sparse_gtap_elimination_partition(index, state)
  }
  estimate = sparse_estimate_memory(
    model, index, budget = budget, postsim = postsim, state = state,
    backend = backend, structured_partition = partition
  )
  if (!is.null(partition)) partition$preflight = estimate
  list(index = index, partition = partition, estimate = estimate)
}

# Simultaneously live storage for the structured Schur construction. Counts
# use the original partition, conservatively including rows later eliminated.
# Sparse LU fill remains an estimate; dense blocks and worker buffers are
# explicit allocations and must not be omitted from the preflight guard.
sparse_schur_memory = function(partition, backend) {
  zero = list(dense_matrix_bytes = 0, dense_factor_bytes = 0,
              dense_workspace_bytes = 0, coupling_bytes = 0,
              worker_workspace_bytes = 0, krylov_bytes = 0,
              sparse_factor_scratch_bytes = 0)
  external = partition$external
  if (is.null(external) || !backend %in%
      c("StructuredSchurFGMRES", "StructuredSchurFGMRESCpp")) return(zero)
  counts = tabulate(external$row_group + 1L,
                    nbins = external$global_group + 1L)
  local = counts[seq_len(external$commodity_count)]
  regional = counts[external$commodity_count + seq_len(external$region_count)]
  # Every swapped pair may survive local elimination and become global.
  global = as.double(counts[external$global_group + 1L]) + length(partition$swap_columns)
  panel = .sparse_integer_control(getOption("GEModelR.sparse.schur_panel_size", 64L))
  threads = if (backend == "StructuredSchurFGMRESCpp")
    .sparse_integer_control(getOption("GEModelR.sparse.schur_cpp_threads", 1L)) else 1
  restart = .sparse_integer_control(getOption("GEModelR.sparse.schur_restart", 80L))
  if (any(!is.finite(c(panel, threads, restart))) ||
      any(c(panel, threads, restart) < 1)) {
    stop("Schur workspace options must be positive finite integers", call. = FALSE)
  }
  list(
    dense_matrix_bytes = 8 * (sum(as.double(regional)^2) + global^2),
    dense_factor_bytes = 8 * (sum(as.double(regional)^2) + global^2) +
      4 * (sum(regional) + global),
    dense_workspace_bytes = 16 * (max(c(0, regional))^2 + global^2),
    coupling_bytes = 8 * 4 * sum(regional) * global,
    worker_workspace_bytes = 8 * min(threads, max(1, length(regional))) * panel *
      (2 * max(c(0, local)) + sum(regional) + global),
    krylov_bytes = 8 * (sum(regional) + global) * (2 * restart + 4),
    # Sparse factor payload/fill is estimated separately from triplet capacity
    # in sparse_estimate_memory(). Add permutations, diagonal views and the
    # bounded 32-RHS native workspace here. Original group counts can include
    # millions of rows removed before Schur construction; do not assume dense
    # factors of those original dimensions will be allocated.
    sparse_factor_scratch_bytes = (24 + 8 * 32) * sum(local)
  )
}

# Recheck allocation after elimination and global promotion. The first
# reconstruction record references the original matrix and right hand side.
.sparse_reduced_memory = function(partition, records, A, rhs, groups = NULL) {
  pre = partition$preflight
  if (is.null(pre)) return(NULL)
  schur = pre$estimated_schur_bytes
  if (!is.null(groups)) {
    partition$external$row_group = groups
    partition$swap_columns = NULL
    schur = sparse_schur_memory(partition, pre$backend)
  }
  retained = 0
  if (length(records)) {
    first = records[[1L]]
    first$A = first$rhs = NULL
    retained = as.numeric(object.size(first)) + as.numeric(object.size(records[-1L]))
  }
  reduced = as.numeric(object.size(A)) + as.numeric(object.size(rhs))
  # Keep the original factor allowance. The observed reduced matrix may
  # require more space than predicted by the original triplet capacity.
  extra = max(0, 4 * reduced - pre$estimated_factor_workspace_bytes)
  peak = pre$estimated_peak_bytes - sum(unlist(pre$estimated_schur_bytes)) +
    sum(unlist(schur)) + retained + extra
  estimate = list(stage = "post-elimination", backend = pre$backend,
                  reduced_bytes = reduced, reconstruction_bytes = retained,
                  extra_factor_bytes = extra, estimated_schur_bytes = schur,
                  estimated_peak_bytes = peak, budget_bytes = pre$budget_bytes)
  sparse_check_budget(estimate, pre$budget_bytes)
  estimate
}
