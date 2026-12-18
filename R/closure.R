# Each incoming endogenous coordinate takes the column of its outgoing
# counterpart. This keeps the original block layout and avoids dense masks.
.closure_index = function(model) {
  if (length(model$sparseIndex)) return(model$sparseIndex)
  sparse_rebuild_columns(sparse_build_index(model$sparseSpec, model$data),
                         model$closure, model$.closureSwaps)
}

# Fast path for batches from the GTAP helpers and other canonical producers.
# Quotes are required. Bare numeric indices have different ordinal semantics.
# Unusual labels or an unknown member take the existing parser and error path.
.closure_quoted_batch = function(labels, index) {
  count = length(labels)
  if (count < 32L || !is.character(labels) || !is.null(attributes(labels)) ||
      anyNA(labels)) return(NULL)
  name = sub("\\[.*$", "", labels[[1L]])
  if (!grepl("\\A[a-z][a-z0-9_.]*\\z", name, perl = TRUE)) return(NULL)
  id = index$variable_by_name[[name]]
  if (is.null(id)) return(NULL)
  v = index$variables[[id]]
  axes = length(v$sets)
  prefix = paste0(name, '["')
  if (!axes || !all(startsWith(labels, prefix) & endsWith(labels, '"]'))) {
    return(NULL)
  }
  body = substring(labels, nchar(prefix) + 1L, nchar(labels) - 2L)
  if (!all(grepl('\\A[A-Za-z0-9_.-]+(?:","[A-Za-z0-9_.-]+)*\\z',
                 body, perl = TRUE))) return(NULL)
  parts = strsplit(body, '","', fixed = TRUE)
  if (any(lengths(parts) != axes)) return(NULL)
  members = matrix(unlist(parts, use.names = FALSE), nrow = axes)
  offset = integer(count)
  stride = 1L
  for (axis in seq_len(axes)) {
    pos = match(members[axis, ], index$sets[[v$sets[[axis]]]]$values)
    if (anyNA(pos)) return(NULL)
    offset = offset + (pos - 1L) * stride
    stride = stride * v$lengths[[axis]]
  }
  list(
    position = as.integer(v$global_start + offset), id = rep.int(id, count),
    label = labels, exogenous = rep.int(isTRUE(v$exogenous), count),
    column = as.integer(v$endo_start + offset),
    change = rep.int(isTRUE(v$change), count)
  )
}

.closure_coordinates = function(labels, index) {
  batch = .closure_quoted_batch(labels, index)
  if (!is.null(batch)) return(batch)
  refs = lapply(labels, sparse_parse_label, include_positions = TRUE)
  position = vapply(refs, sparse_global_for_ref, integer(1),
                    state = list(), bindings = list(), index = index)
  ids = vapply(refs, function(ref) index$variable_by_name[[ref$name]], integer(1))
  vars = index$variables[ids]
  local = position - vapply(vars, function(v) v$global_start, 0) + 1
  list(
    position = position, id = ids,
    label = vapply(seq_along(vars), function(i) {
      sparse_variable_label(vars[[i]], local[i], index)
    }, ""),
    exogenous = vapply(vars, function(v) isTRUE(v$exogenous), TRUE),
    column = as.integer(vapply(vars, function(v) v$endo_start, 0) + local - 1),
    change = vapply(vars, function(v) isTRUE(v$change), TRUE)
  )
}

.closure_compile = function(index, swaps) {
  index$swaps = NULL
  if (!length(swaps)) return(index)
  incoming = .closure_coordinates(swaps$endo, index)
  outgoing = .closure_coordinates(swaps$exo, index)
  if (!all(incoming$exogenous) || any(outgoing$exogenous) ||
      anyDuplicated(c(incoming$position, outgoing$position))) {
    stop("Invalid coordinate closure for the loaded model", call. = FALSE)
  }
  index$swaps = list(
    incoming = incoming$position, outgoing = outgoing$position,
    column = outgoing$column, change = incoming$change,
    labels = incoming$label, released = outgoing$label
  )
  for (id in unique(c(incoming$id, outgoing$id))) {
    v = index$variables[[id]]
    take = incoming$id == id
    v$exceptions = if (v$exogenous) incoming$position[take] else
      outgoing$position[outgoing$id == id]
    v$replacement = outgoing$column[take]
    index$variables[[id]] = v
  }
  index
}

.closure_columns = function(variable, positions) {
  if (variable$exogenous) {
    return(variable$replacement[match(positions, variable$exceptions)])
  }
  columns = as.integer(variable$endo_start + (positions - variable$global_start))
  columns[positions %in% variable$exceptions] = NA_integer_
  columns
}

.closure_is_exogenous = function(variable, positions) {
  xor(variable$exogenous, positions %in% variable$exceptions)
}

# Dropping overrides on a data reload or a new base closure must also
# remove shocks on the coordinates that become endogenous.
.closure_retire_shocks = function(model, exogenous_variables) {
  retired_variables = setdiff(c(model$closure,
    sub("\\[.*$", "", model$.closureSwaps$exo)), exogenous_variables)
  # Direct shock input survives setClosure(). In particular, legacy
  # inference would add a retired variable back to the base closure.
  direct = model$variableValues
  retired = which(tolower(names(direct)) %in% retired_variables)
  if (length(retired)) {
    for (i in retired) {
      if (length(direct[[i]])) direct[[i]][] = NA
    }
    model$variableValues = direct
  }
  explicit = model$explicitShocks
  if (length(retired_variables) && length(explicit$labels)) {
    shock_variables = tolower(sub("\\[.*$", "", trimws(explicit$labels)))
    keep = !shock_variables %in% retired_variables
    if (any(!keep)) {
      sparse_set_shocks_state(model, list(labels = explicit$labels[keep],
                                         values = explicit$values[keep]))
    }
  }
  invisible(NULL)
}

.closure_swap = function(model, makeEndogenous, makeExogenous) {
  .gemodelr_require_runtime(model, "swapClosure", model$loadedEngine)
  if (!length(model$closure)) stop("Call setClosure() before swapClosure()", call. = FALSE)
  if (!is.character(makeEndogenous) || !is.character(makeExogenous) ||
      !length(makeEndogenous) || length(makeEndogenous) != length(makeExogenous) ||
      anyNA(c(makeEndogenous, makeExogenous))) {
    stop("Supply equal, nonempty vectors of indexed coordinate labels", call. = FALSE)
  }
  index = .closure_index(model)
  a = .closure_coordinates(makeEndogenous, index)
  b = .closure_coordinates(makeExogenous, index)
  if (anyDuplicated(c(a$position, b$position))) {
    stop("Duplicate coordinate in closure swap", call. = FALSE)
  }
  old = model$.closureSwaps
  changed = c(old$endo, old$exo)
  if (!all(xor(a$exogenous, a$label %in% changed)) ||
      any(xor(b$exogenous, b$label %in% changed))) {
    stop("Swap requires currently exogenous then currently endogenous coordinates",
         call. = FALSE)
  }
  shocks = sparse_resolve_shocks(model, model$sparseState, index)
  if (any(a$position %in% shocks$positions)) {
    stop("Clear the nonzero shock before making its coordinate endogenous",
         call. = FALSE)
  }
  # Cancel reversed exceptions, including swaps between two mixed arrays.
  endo = c(setdiff(old$endo, b$label), a$label[a$exogenous])
  exo = c(setdiff(old$exo, a$label), b$label[!b$exogenous])
  swaps = if (length(endo)) list(endo = endo, exo = exo) else list()
  replacement = sparse_rebuild_columns(index, model$closure, swaps)
  if (identical(model$loadedEngine, "sparse")) model$sparseIndex = replacement
  model$.closureSwaps = swaps
  model$sparseState$.emission_cache = NULL
  model$sparseState$.solver_cache = list()
  model$solution = numeric()
  model$compactOutput = list()
  model$.postsimRecord = list()
  model$lastDiagnostics = list()
  invisible(model)
}
