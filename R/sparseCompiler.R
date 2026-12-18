# Integer-indexed TABLO compilation used by the sparse execution engine.

normalizeTabloExpression = function(text) {
  text = paste(as.character(text), collapse = " ")
  .tablo_transform_unquoted(text, .normalize_tablo_operators)
}

.normalize_tablo_operators = function(text) {
  text = gsub("<>", "!=", text, fixed = TRUE)
  text = gsub("\\bge\\b", ">=", text, ignore.case = TRUE, perl = TRUE)
  text = gsub("\\ble\\b", "<=", text, ignore.case = TRUE, perl = TRUE)
  text = gsub("\\bgt\\b", ">", text, ignore.case = TRUE, perl = TRUE)
  text = gsub("\\blt\\b", "<", text, ignore.case = TRUE, perl = TRUE)
  text = gsub("\\bne\\b", "!=", text, ignore.case = TRUE, perl = TRUE)
  text = gsub("\\beq\\b", "==", text, ignore.case = TRUE, perl = TRUE)
  text = gsub("\\band\\b", "&", text, ignore.case = TRUE, perl = TRUE)
  text = gsub("\\bor\\b", "|", text, ignore.case = TRUE, perl = TRUE)
  text = gsub("([A-Za-z][A-Za-z0-9_.]*)\\s+in\\s+([A-Za-z][A-Za-z0-9_.]*)", "isin(\\1,\\2)", text, ignore.case = TRUE, perl = TRUE)
  text = gsub("\\$pos\\s*\\(", "setpos(", text, ignore.case = TRUE, perl = TRUE)
  text = gsub("\\bIF\\s*\\[", "ifelse(", text, ignore.case = TRUE, perl = TRUE)
  text = gsub("\\bIF\\s*\\(", "ifelse(", text, ignore.case = TRUE, perl = TRUE)
  text
}

.tablo_parse_all = function(element) {
  element = trimws(element)
  element = sub("^\\(", "", element)
  element = sub("\\)$", "", element)
  element = normalizeTabloExpression(element)
  element = .tablo_transform_unquoted(element, function(text) {
    text = sub("^(all\\s*,[^,]+,[[:space:]]*[a-z0-9_.]+[[:space:]]*):",
               "\\1,", text, ignore.case = TRUE, perl = TRUE)
    gsub("(?<![<>=!])=(?!=)", "==", text, perl = TRUE)
  })
  if (grepl("^all\\s*,", element, ignore.case = TRUE)) {
    element = paste0(sub("^all\\s*,", "all(", element, ignore.case = TRUE), ")")
  }
  parsed = tryCatch(.tablo_parse_expression(element), error = function(e) NULL)
  if (is.null(parsed) || length(parsed) < 3 ||
      !identical(as.character(parsed[[1]]), "all")) {
    stop(sprintf("Unsupported TABLO qualifier: %s", element), call. = FALSE)
  }
  parsed
}

sparse_parse_qualifier = function(element, mappings = NULL) {
  parsed = .tablo_parse_all(element)
  predicate = if (length(parsed) >= 4L) parsed[[4L]] else NULL
  if (!is.null(predicate) && length(mappings)) {
    predicate = correctFormula(predicate, preserve_assignment = FALSE, mappings = mappings)
  }
  list(
    index = as.character(parsed[[2]]),
    set = tolower(as.character(parsed[[3]])),
    predicate = predicate
  )
}

sparse_parse_ref = function(expr) {
  if (is.name(expr) || (is.atomic(expr) && length(expr) == 1L)) {
    return(list(name = tolower(as.character(expr)), indices = list()))
  }
  if (is.language(expr) && identical(as.character(expr[[1]]), "[")) {
    return(list(
      name = tolower(as.character(expr[[2]])),
      indices = if (length(expr) > 2L) as.list(expr[3:length(expr)]) else list()
    ))
  }
  stop(sprintf("Expected an indexed TABLO reference, got %s",
               paste(deparse(expr), collapse = " ")), call. = FALSE)
}

sparse_validate_equation_refs = function(expr, ranks, indices, equation,
                                         variables, in_guard = FALSE) {
  if (is.name(expr) && !as.character(expr) %in% indices ||
      is.call(expr) && identical(expr[[1L]], as.name("["))) {
    ref = sparse_parse_ref(expr)
    if (in_guard && ref$name %in% variables) {
      stop(sprintf("Equation %s: linear variable %s is forbidden in a guard",
                   equation, ref$name), call. = FALSE)
    }
    expected = ranks[[ref$name]]
    if (!is.null(expected) && length(ref$indices) != expected) {
      stop(sprintf("Equation %s: %s expects %s indices, got %s",
                   equation, ref$name, expected, length(ref$indices)),
           call. = FALSE)
    }
  }
  if (!is.call(expr)) return(invisible(NULL))
  op = as.character(expr[[1L]])
  if (op == "sum" && length(expr) == 4L) {
    next_indices = c(indices, as.character(expr[[2L]]))
    return(sparse_validate_equation_refs(expr[[4L]], ranks, next_indices,
                                         equation, variables, in_guard))
  }
  args = switch(op, "[" = seq_along(expr)[-(1:2)],
                "setpos" = 2L, "isin" = 2L, seq_along(expr)[-1L])
  for (i in args) {
    if (!identical(expr[[i]], quote(expr = ))) {
      sparse_validate_equation_refs(expr[[i]], ranks, indices, equation,
                                    variables, in_guard || (op == "ifelse" && i == 2L))
    }
  }
  invisible(NULL)
}

sparse_ref_is_variable = function(expr, variable_names) {
  if (!is.name(expr) && !is.call(expr)) return(FALSE)
  ref = tryCatch(sparse_parse_ref(expr), error = function(e) NULL)
  !is.null(ref) && ref$name %in% variable_names
}

sparse_expr_has_variable = function(expr, variable_names) {
  if (sparse_ref_is_variable(expr, variable_names)) return(TRUE)
  if (!is.language(expr) || length(expr) <= 1L) return(FALSE)
  any(vapply(as.list(expr)[-1L], sparse_expr_has_variable,
             logical(1), variable_names = variable_names))
}
sparse_expr_set_names = function(expr) {
  if (!is.language(expr) || is.name(expr) || length(expr) == 0L) return(character())
  op = tolower(as.character(expr[[1]]))
  result = character()
  if (op %in% c("isin", "sum", "setpos") && length(expr) >= 3L) {
    result = c(result, tolower(as.character(expr[[3]])))
  }
  if (length(expr) > 1L) result = c(result, unlist(lapply(as.list(expr)[-1L], sparse_expr_set_names), use.names = FALSE))
  unique(result)
}

sparse_expr_data_names = function(expr) {
  if (is.null(expr)) return(character())
  if (is.name(expr)) return(tolower(as.character(expr)))
  if (!is.language(expr) || length(expr) == 0L) return(character())
  op = tolower(as.character(expr[[1]]))
  if (op == "[" && length(expr) >= 2L) {
    ref = expr[[2]]
    result = if (is.name(ref) || (is.atomic(ref) && length(ref) == 1L)) {
      tolower(as.character(ref))
    } else character()
    if (length(expr) > 2L) {
      result = c(
        result,
        unlist(lapply(as.list(expr)[-c(1L, 2L)], sparse_expr_data_names),
               use.names = FALSE)
      )
    }
    return(unique(result))
  }
  arguments = unlist(lapply(as.list(expr)[-1L], sparse_expr_data_names),
                     use.names = FALSE)
  unique(c(op, arguments))
}

.sparse_term_expressions = function(term) {
  c(list(term$coefficient), term$guards, term$ref$indices)
}

.sparse_update_expressions = function(update) {
  c(list(update$expression), update$target$indices,
    lapply(update$domains, function(domain) domain$predicate))
}

sparse_required_formula_names = function(equations, updates,
                                         additional = character()) {
  formulas = Filter(function(update) update$class == "formula", updates)
  if (!length(formulas)) return(character())
  formula_names = unique(vapply(
    formulas, function(update) update$target$name, character(1)
  ))
  formula_targets = vapply(
    formulas, function(update) update$target$name, character(1)
  )
  dependencies = lapply(
    split(seq_along(formulas), formula_targets),
    function(ids) unique(unlist(lapply(formulas[ids], function(update) {
      intersect(unlist(lapply(.sparse_update_expressions(update),
                              sparse_expr_data_names), use.names = FALSE),
                formula_names)
    }), use.names = FALSE))
  )
  needed = unique(unlist(lapply(equations, function(equation) {
    expressions = c(lapply(equation$domains, function(domain) domain$predicate),
                    unlist(lapply(equation$terms, .sparse_term_expressions),
                           recursive = FALSE))
    unlist(lapply(expressions, sparse_expr_data_names), use.names = FALSE)
  }), use.names = FALSE))
  update_needed = unique(unlist(lapply(
    Filter(function(update) update$class == "update", updates),
    function(update) unlist(lapply(.sparse_update_expressions(update),
                                   sparse_expr_data_names), use.names = FALSE)
  ), use.names = FALSE))
  read_defaults = vapply(Filter(function(update) {
    isTRUE(update$read_default)
  }, formulas), function(update) update$target$name, character(1))
  needed = intersect(union(c(needed, read_defaults, additional), update_needed),
                     formula_names)
  repeat {
    more = unique(unlist(dependencies[needed], use.names = FALSE))
    next_needed = union(needed, more)
    if (length(next_needed) == length(needed)) break
    needed = next_needed
  }
  needed
}
sparse_order_domains = function(domains, indices) {
  if (!length(domains) || !length(indices)) return(domains)
  domain_indices = vapply(domains, function(domain) {
    tolower(domain$index)
  }, character(1))
  index_names = vapply(indices, function(index) {
    tolower(as.character(index))
  }, character(1))
  if (length(domain_indices) == length(index_names) &&
      all(index_names %in% domain_indices)) {
    return(unname(domains[match(index_names, domain_indices)]))
  }
  domains
}
sparse_mul_expr = function(left, right) {
  if (identical(left, quote(1))) return(right)
  if (identical(right, quote(1))) return(left)
  call("*", left, right)
}

sparse_neg_expr = function(expr) call("-", expr)

sparse_terms_from_expr = function(expr,
                                  variable_names,
                                  coefficient = quote(1),
                                  guards = list(),
                                  sums = list()) {
  if (is.null(expr) || identical(expr, 0) || identical(expr, 0L)) return(list())

  if (sparse_ref_is_variable(expr, variable_names)) {
    return(list(list(
      ref = sparse_parse_ref(expr),
      coefficient = coefficient,
      guards = guards,
      sums = sums
    )))
  }

  if (!is.call(expr)) {
    stop(sprintf("Linear equation term has no linear variable: %s", deparse1(expr)),
         call. = FALSE)
  }
  op = as.character(expr[[1]])

  if (op == "=" && length(expr) >= 3L) {
    return(c(
      sparse_terms_from_expr(expr[[2]], variable_names, coefficient, guards, sums),
      sparse_terms_from_expr(expr[[3]], variable_names,
                             sparse_neg_expr(coefficient), guards, sums)
    ))
  }

  if (op == "+" && length(expr) >= 3L) {
    return(c(
      sparse_terms_from_expr(expr[[2]], variable_names, coefficient, guards, sums),
      sparse_terms_from_expr(expr[[3]], variable_names, coefficient, guards, sums)
    ))
  }

  if (op == "-" && length(expr) == 3L) {
    return(c(
      sparse_terms_from_expr(expr[[2]], variable_names, coefficient, guards, sums),
      sparse_terms_from_expr(expr[[3]], variable_names,
                             sparse_neg_expr(coefficient), guards, sums)
    ))
  }

  if (op == "-" && length(expr) == 2L) {
    return(sparse_terms_from_expr(expr[[2]], variable_names,
                                  sparse_neg_expr(coefficient), guards, sums))
  }

  if (op == "(" && length(expr) >= 2L) {
    return(sparse_terms_from_expr(expr[[2]], variable_names,
                                  coefficient, guards, sums))
  }

  if (op == "sum" && length(expr) >= 4L) {
    sum_spec = list(
      index = as.character(expr[[2]]),
      set = tolower(as.character(expr[[3]]))
    )
    return(sparse_terms_from_expr(
      expr[[4]], variable_names, coefficient, guards,
      c(sums, list(sum_spec))
    ))
  }

  if (op == "ifelse" && length(expr) >= 4L) {
    yes_terms = sparse_terms_from_expr(
      expr[[3]], variable_names, coefficient,
      c(guards, list(expr[[2]])), sums
    )
    no_terms = sparse_terms_from_expr(
      expr[[4]], variable_names, coefficient,
      c(guards, list(call("!", expr[[2]]))), sums
    )
    return(c(yes_terms, no_terms))
  }

  if (op == "/" && length(expr) == 3L &&
      !sparse_expr_has_variable(expr[[3L]], variable_names)) {
    return(sparse_terms_from_expr(
      expr[[2L]], variable_names, call("/", coefficient, expr[[3L]]),
      guards, sums
    ))
  }

  if (op == "*" && length(expr) == 3L) {
    left_has = sparse_expr_has_variable(expr[[2]], variable_names)
    right_has = sparse_expr_has_variable(expr[[3]], variable_names)
    if (left_has && !right_has) {
      return(sparse_terms_from_expr(
        expr[[2]], variable_names,
        sparse_mul_expr(coefficient, expr[[3]]), guards, sums
      ))
    }
    if (!left_has && right_has) {
      return(sparse_terms_from_expr(
        expr[[3]], variable_names,
        sparse_mul_expr(coefficient, expr[[2]]), guards, sums
      ))
    }
    stop(sprintf(
      "Non-linear or ambiguous variable product in TABLO expression: %s",
      paste(deparse(expr), collapse = " ")
    ), call. = FALSE)
  }

  if (sparse_expr_has_variable(expr, variable_names)) {
    stop(sprintf(
      "Unsupported variable expression in sparse compiler: %s",
      paste(deparse(expr), collapse = " ")
    ), call. = FALSE)
  }

  stop(sprintf("Linear equation term has no linear variable: %s", deparse1(expr)),
       call. = FALSE)
}

.tablo_assertion_expressions = function(assertion) {
  c(list(assertion$expression),
    lapply(assertion$domains, function(domain) domain$predicate))
}

.compile_tablo_assertion = function(statement) {
  elements = trimws(unlist(statement$parsed$elements, use.names = FALSE))
  list(
    class = "assertion",
    label = statement$comment,
    postsim = isTRUE(statement$postsim),
    expression = .tablo_statement_formula(statement, preserve_assignment = FALSE),
    domains = lapply(elements[grepl("^\\(\\s*all\\s*,", elements)],
                     sparse_parse_qualifier, mappings = statement$mapping_dependencies),
    initial = any(grepl("^\\(\\s*initial\\s*\\)$", elements))
  )
}

sparse_compile_spec = function(statements) {
  for (statement in statements) {
    if (isTRUE(statement$mapping_write_after_use)) {
      stop(sprintf("TABLO MAPPING %s cannot be assigned after use",
                   statement$mapping$name), call. = FALSE)
    }
    if (isTRUE(statement$postsim) &&
        statement$class %in% c("variable", "equation", "update", "formula_default")) {
      stop(sprintf("TABLO %s is not allowed in PostSim",
                   toupper(statement$class)), call. = FALSE)
    }
  }
  variable_statements = Filter(function(s) s$class == "variable", statements)
  equation_statements = Filter(function(s) s$class == "equation", statements)
  update_ids = which(vapply(statements, function(s) {
    s$class %in% c("update", "formula")
  }, logical(1)))
  assertion_ids = which(vapply(statements, function(s) s$class == "assertion",
                               logical(1)))
  assertions = lapply(assertion_ids, function(id) {
    assertion = .compile_tablo_assertion(statements[[id]])
    assertion$statement_id = id
    assertion
  })

  variable_names = unique(vapply(variable_statements, function(s) {
    ref = correctFormula(s$parsed$equation)
    sparse_parse_ref(ref)$name
  }, character(1)))
  target_name = "^([a-z][a-z0-9_.]*).*$"
  ordinary_sets = vapply(Filter(function(statement) {
    statement$class == "set" && !isTRUE(statement$postsim)
  }, statements), function(statement) {
    sub(target_name, "\\1", statement$parsed$equation)
  }, "")
  protected_targets = as.list(c(
    setNames(rep("SET", length(ordinary_sets)), ordinary_sets),
    setNames(rep("linear variable", length(variable_names)), variable_names)
  ))
  ordinary_assignments = Filter(function(statement) {
    statement$class %in% c("formula", "read", "update") && !isTRUE(statement$postsim)
  }, statements)
  for (statement in ordinary_assignments) {
    target = sub(target_name, "\\1", statement$parsed$equation)
    kind = protected_targets[[target]]
    if (!is.null(kind)) {
      stop(sprintf("TABLO %s cannot assign %s %s",
                   toupper(statement$class), kind, target), call. = FALSE)
    }
  }

  variables = list()
  variable_by_name = list()
  for (s in variable_statements) {
    ref = sparse_parse_ref(correctFormula(s$parsed$equation))
    domains = lapply(
      s$parsed$elements[grepl("^\\s*\\(all,", s$parsed$elements, ignore.case = TRUE)],
      sparse_parse_qualifier
    )
    domains = sparse_order_domains(domains, ref$indices)
    if (is.null(variable_by_name[[ref$name]])) {
      variable = list(
        name = ref$name,
        indices = ref$indices,
        domains = domains,
        change = "change" %in% .tablo_qualifiers(s)
      )
      variables[[length(variables) + 1L]] = variable
      variable_by_name[[ref$name]] = length(variables)
    } else {
      old = variables[[variable_by_name[[ref$name]]]]
      old_sets = vapply(old$domains, function(x) x$set, "")
      new_sets = vapply(domains, function(x) x$set, "")
      if (length(old$domains) != length(domains) ||
          !identical(old_sets, new_sets)) {
        stop(sprintf("Variable %s has incompatible TABLO declarations",
                     ref$name), call. = FALSE)
      }
      old$change = old$change || "change" %in% .tablo_qualifiers(s)
      variables[[variable_by_name[[ref$name]]]] = old
    }
  }

  variable_ranks = setNames(lapply(variables, function(variable) {
    length(variable$indices)
  }), names(variable_by_name))
  product_variables = variable_ranks[!vapply(variables, function(variable) {
    variable$change
  }, logical(1))]
  equation_ranks = variable_ranks
  coefficient_bounds = list()
  locked_coefficients = list()
  parameter_coefficients = character()
  for (s in Filter(function(s) s$class == "coefficient" && !isTRUE(s$postsim),
                   statements)) {
    ref = tryCatch(sparse_parse_ref(correctFormula(s$parsed$equation)),
                   error = function(e) NULL)
    if (is.null(ref)) next
    equation_ranks[[ref$name]] = length(ref$indices)
    qualifiers = .tablo_qualifiers(s)
    bounds = .tablo_coefficient_bounds(qualifiers, ref$name)
    if (length(bounds)) coefficient_bounds[[ref$name]] = bounds
    locked = intersect(c("integer", "parameter"), qualifiers)
    if (length(locked)) locked_coefficients[[ref$name]] = toupper(locked[[1L]])
    if ("parameter" %in% qualifiers ||
        ("integer" %in% qualifiers && !"non_parameter" %in% qualifiers)) {
      parameter_coefficients = c(parameter_coefficients, ref$name)
    }
  }

  equations = list()
  compile_errors = character()
  for (s in equation_statements) {
    domains = lapply(
      s$parsed$elements[grepl("^\\s*\\(all,", s$parsed$elements, ignore.case = TRUE)],
      sparse_parse_qualifier
    )
    formula = tryCatch(
      .tablo_statement_formula(s),
      error = function(e) {
        compile_errors <<- c(
          compile_errors,
          sprintf("%s: %s", s$parsed$equationName, conditionMessage(e))
        )
        NULL
      }
    )
    if (!is.null(formula) && length(formula) >= 3L) {
      indices = vapply(domains, function(domain) domain$index, "")
      sparse_validate_equation_refs(formula, equation_ranks, indices,
                                    s$parsed$equationName, variable_names)
      for (domain in domains) {
        sparse_validate_equation_refs(domain$predicate, equation_ranks,
                                      indices, s$parsed$equationName,
                                      variable_names, in_guard = TRUE)
      }
      equation_ref = tryCatch(sparse_parse_ref(formula[[2]]),
                              error = function(e) NULL)
      if (!is.null(equation_ref)) {
        domains = sparse_order_domains(domains, equation_ref$indices)
      }
    }
    terms = if (is.null(formula)) list() else tryCatch(
      sparse_terms_from_expr(formula, variable_names),
      error = function(e) {
        compile_errors <<- c(
          compile_errors,
          sprintf("%s: %s", s$parsed$equationName, conditionMessage(e))
        )
        list()
      }
    )
    lhs_terms = if (!is.null(formula) && length(formula) >= 3L) {
      tryCatch(
        sparse_terms_from_expr(formula[[2]], variable_names),
        error = function(e) list()
      )
    } else list()
    equations[[length(equations) + 1L]] = list(
      name = tolower(s$parsed$equationName),
      domains = domains,
      terms = terms,
      lhs_terms = lhs_terms
    )
  }

  updates = list()
  for (statement_id in update_ids) {
    s = statements[[statement_id]]
    is_initial = s$class == "formula" && .tablo_formula_is_initial(s)
    formula = tryCatch(.tablo_statement_formula(s),
                       error = function(e) NULL)
    if (is.null(formula) || length(formula) < 3L) next
    target = tryCatch(sparse_parse_ref(formula[[2]]),
                      error = function(e) NULL)
    if (is.null(target)) next
    rhs = formula[[3]]
    if (s$class == "update") {
      if (!is.null(s$mapping)) {
        stop(sprintf("TABLO UPDATE cannot assign mapping %s", target$name), call. = FALSE)
      }
      locked = locked_coefficients[[target$name]]
      if (!is.null(locked)) {
        stop(sprintf("TABLO UPDATE cannot change %s coefficient %s", locked,
                     target$name), call. = FALSE)
      }
      rhs = .tablo_update_expression(formula[[2L]], rhs, s$parsed$elements,
                                     product_variables)
    } else {
      if (!isTRUE(s$postsim) && !is_initial && target$name %in% parameter_coefficients) {
        stop(sprintf("TABLO FORMULA(ALWAYS) cannot change PARAMETER coefficient %s",
                     target$name), call. = FALSE)
      }
      rhs = .tablo_with_division(rhs, s$division)
    }
    update_domains = lapply(
      s$parsed$elements[grepl("^\\s*\\(all,", s$parsed$elements,
                              ignore.case = TRUE)],
      sparse_parse_qualifier, mappings = s$mapping_dependencies
    )
    update_domains = sparse_order_domains(update_domains, target$indices)
    if (s$class == "formula") {
      update_domains = lapply(update_domains, function(domain) {
        domain["predicate"] = list(
          .tablo_with_division(domain$predicate, s$division)
        )
        domain
      })
    }
    updates[[length(updates) + 1L]] = list(
      class = s$class,
      target = target,
      expression = rhs,
      initial = is_initial,
      mapping = s$mapping,
      integer = isTRUE(s$integer_coefficient),
      postsim = isTRUE(s$postsim),
      read_default = isTRUE(s$read_default),
      step_reload = isTRUE(s$step_reload),
      statement_id = statement_id,
      domains = update_domains
    )
  }

  formula_names = unique(vapply(
    Filter(function(update) update$class == "formula", updates),
    function(update) update$target$name, character(1)
  ))
  ordinary_formulas = Filter(function(update) {
    update$class == "formula" && !isTRUE(update$postsim)
  }, updates)
  formula_targets = vapply(ordinary_formulas, function(update) {
    update$target$name
  }, "")
  formula_inputs = lapply(ordinary_formulas, function(update) {
    inputs = unlist(lapply(.sparse_update_expressions(update),
                           sparse_expr_data_names), use.names = FALSE)
    setdiff(inputs, vapply(update$domains, function(domain) domain$index, ""))
  })
  # Older models also use ordinary-looking formulas to compute reports
  # from solved variables. Those formulas must wait for the post-solve pass.
  deferred = variable_names
  repeat {
    uses_solution = vapply(formula_inputs, function(inputs) {
      any(inputs %in% deferred)
    }, logical(1))
    next_deferred = union(deferred, formula_targets[uses_solution])
    if (length(next_deferred) == length(deferred)) break
    deferred = next_deferred
  }
  ordinary_names = setdiff(formula_targets, deferred)
  setup_inputs = unique(unlist(lapply(statements, function(statement) {
    if (statement$class != "set" || isTRUE(statement$postsim) ||
        !grepl("=\\s*\\(\\s*all\\s*,", statement$command)) return(NULL)
    all.vars(processSetStatement(statement)[[3L]])
  }), use.names = FALSE))
  normal_assertions = Filter(function(assertion) !assertion$postsim, assertions)
  assertion_inputs = unlist(lapply(normal_assertions, function(assertion) {
    unlist(lapply(.tablo_assertion_expressions(assertion),
                  sparse_expr_data_names), use.names = FALSE)
  }), use.names = FALSE)
  required_formula_names = sparse_required_formula_names(
    equations, updates, additional = assertion_inputs
  )
  initial_formula_names = vapply(Filter(function(update) {
    update$class == "formula" && !update$postsim && isTRUE(update$initial)
  }, updates), function(update) update$target$name, "")
  initialization_formula_names = sparse_required_formula_names(
    equations, updates,
    additional = c(setup_inputs, assertion_inputs, initial_formula_names,
                   intersect(names(coefficient_bounds), ordinary_names))
  )
  initial_updates = Filter(function(update) {
    update$class == "formula" && !isTRUE(update$postsim) &&
      isTRUE(update$initial) &&
      update$target$name %in% required_formula_names
  }, updates)
  simulation_updates = Filter(function(update) {
    update$class == "update" ||
      (update$class == "formula" &&
         !isTRUE(update$initial) && !isTRUE(update$postsim) &&
         update$target$name %in% required_formula_names)
  }, updates)
  reads = which(vapply(statements, function(s) {
    s$class == "read" && isTRUE(s$step_reload)
  }, logical(1)))
  reloads = lapply(reads, function(id) {
    read = .parse_header_read(statements[[id]])
    list(class = "reload_read", target = list(name = read$target),
         read = read, statement_id = id)
  })
  reloads = c(reloads, lapply(Filter(function(update) update$step_reload, updates),
                             function(update) {
    update$class = "reload_formula"
    update$expression = correctFormula(
      statements[[update$statement_id]]$parsed$equation
    )[[2L]]
    update
  }))
  ordered_actions = function(formulas, assertions = list()) {
    targets = vapply(formulas, function(update) update$target$name, "")
    actions = c(formulas, assertions, Filter(function(reload) {
      reload$target$name %in% targets
    }, reloads))
    actions[order(vapply(actions, function(action) action$statement_id, integer(1)))]
  }
  simulation_actions = ordered_actions(
    Filter(function(update) update$class == "formula", simulation_updates),
    Filter(function(assertion) !assertion$initial, normal_assertions)
  )
  formula_initialization_updates = Filter(function(update) {
    update$class == "formula" && !isTRUE(update$postsim) &&
      update$target$name %in% initialization_formula_names
  }, updates)
  post_updates = Filter(function(update) {
    update$class == "formula" &&
      (!isTRUE(update$initial) || isTRUE(update$postsim))
  }, updates)
  deferred_output_actions = ordered_actions(Filter(function(update) {
    !update$postsim && !update$target$name %in% required_formula_names
  }, post_updates))
  post_structure = lapply(seq_along(statements), function(id) {
    statement = statements[[id]]
    expression = .tablo_postsim_structure(statement)
    if (is.null(expression)) return(NULL)
    list(class = statement$class, statement_id = id,
         field = as.character(expression[[2L]]), expression = expression)
  })
  post_structure = Filter(Negate(is.null), post_structure)
  post_declarations = Filter(function(action) action$class != "read",
                             post_structure)
  ordinary_mappings = unlist(lapply(statements, function(statement) {
    if (!isTRUE(statement$postsim)) .tablo_parse_mapping(statement)$name
  }), use.names = FALSE)
  post_sets = vapply(Filter(function(action) action$class == "set",
                            post_declarations), function(action) action$field, "")
  repeated_sets = c(ordinary_sets[duplicated(ordinary_sets)], post_sets[duplicated(post_sets)])
  if (length(repeated_sets)) {
    stop(sprintf("TABLO SET %s cannot be declared more than once",
                 repeated_sets[[1L]]), call. = FALSE)
  }
  set_collisions = intersect(ordinary_sets, c(names(equation_ranks), ordinary_mappings))
  if (length(set_collisions)) {
    stop(sprintf("TABLO SET %s conflicts with another ordinary declaration",
                 set_collisions[[1L]]), call. = FALSE)
  }
  post_fields = unique(vapply(post_declarations, function(action) action$field, ""))
  collisions = intersect(post_fields, c(names(equation_ranks), ordinary_sets,
                                        ordinary_mappings))
  if (length(collisions)) {
    stop(sprintf("TABLO PostSim declaration cannot reuse ordinary field %s",
                 collisions[[1L]]), call. = FALSE)
  }
  post_targets = vapply(
    Filter(function(action) action$class %in% c("coefficient", "mapping"), post_declarations),
    function(action) action$field, ""
  )
  post_actions = c(
    post_structure,
    Filter(function(update) isTRUE(update$postsim), post_updates),
    Filter(function(assertion) assertion$postsim, assertions)
  )
  post_actions = post_actions[order(vapply(post_actions, function(action) {
    action$statement_id
  }, integer(1)))]
  post_actions = lapply(post_actions, function(action) {
    action$mapping_dependencies = statements[[action$statement_id]]$mapping_dependencies
    if (action$class %in% c("formula", "read")) {
      target = if (action$class == "formula") action$target$name else action$field
      if (!target %in% post_targets) {
        stop(sprintf("TABLO PostSim %s target %s must be a coefficient or mapping declared in PostSim",
                     toupper(action$class), target), call. = FALSE)
      }
    }
    action$sets = switch(action$class,
      set = action$field,
      coefficient = {
        elements = statements[[action$statement_id]]$parsed$elements
        domains = lapply(elements[grepl("^\\s*\\(all,", elements)],
                         sparse_parse_qualifier)
        vapply(domains, function(domain) domain$set, "")
      },
      formula = .tablo_sets_for_expressions(action$domains,
                                            .sparse_update_expressions(action)),
      assertion = .tablo_sets_for_expressions(action$domains,
                                             .tablo_assertion_expressions(action)),
      character()
    )
    action
  })
  coefficient_updates = Filter(function(update) update$class == "update",
                               simulation_updates)
  updated = vapply(coefficient_updates, function(update) update$target$name, "")
  always = vapply(Filter(function(formula) !formula$initial, ordinary_formulas),
                  function(formula) formula$target$name, "")
  conflicts = intersect(updated, always)
  if (length(conflicts)) {
    stop(sprintf("TABLO FORMULA(ALWAYS) cannot assign updated coefficient %s",
                 conflicts[[1L]]), call. = FALSE)
  }
  updated_bounds = coefficient_bounds[intersect(names(coefficient_bounds), updated)]
  list(
    variables = variables,
    variable_by_name = variable_by_name,
    equations = equations,
    assertions = assertions,
    updates = updates,
    initial_updates = initial_updates,
    simulation_updates = simulation_updates,
    simulation_actions = simulation_actions,
    coefficient_updates = coefficient_updates,
    coefficient_bounds = coefficient_bounds,
    updated_coefficient_bounds = updated_bounds,
    formula_initialization_updates = formula_initialization_updates,
    ordinary_output_formulas = Filter(function(update) {
      update$target$name %in% ordinary_names && !isTRUE(update$initial)
    }, ordinary_formulas),
    post_updates = post_updates,
    deferred_output_actions = deferred_output_actions,
    post_actions = post_actions,
    post_fields = post_fields,
    post_mappings = lapply(Filter(function(statement) {
      statement$class == "mapping" && isTRUE(statement$postsim)
    }, statements), function(statement) statement$mapping),
    ordinary_sets = ordinary_sets,
    post_sets = unique(post_sets),
    post_dimensions = unique(unlist(lapply(post_actions, `[[`, "sets"),
                                    use.names = FALSE)),
    formula_names = formula_names,
    required_formula_names = required_formula_names,
    variable_names = variable_names,
    compile_errors = unique(compile_errors),
    statements = statements
  )
}

sparse_find_set_values = function(data, set_name) {
  set_name = tolower(set_name)
  if (!is.null(data[[set_name]])) {
    value = data[[set_name]]
  } else if (!is.null(data[[toupper(set_name)]])) {
    value = data[[toupper(set_name)]]
  } else {
    value = NULL
    for (candidate in names(data)) {
      item = data[[candidate]]
      if (is.list(item) && !is.null(item[[set_name]])) {
        value = item[[set_name]]
        break
      }
      if (is.list(item) && !is.null(item[[toupper(set_name)]])) {
        value = item[[toupper(set_name)]]
        break
      }
    }
  }
  if (is.null(value)) {
    stop(sprintf("TABLO set %s is missing from loaded data",
                 set_name), call. = FALSE)
  }
  .tablo_unique_set_members(as.character(value), set_name)
}

.tablo_sets_for_expressions = function(domains, expressions) {
  unique(c(vapply(domains, function(domain) domain$set, character(1)),
           unlist(lapply(expressions, sparse_expr_set_names), use.names = FALSE)))
}

.tablo_index_sets = function(data, set_names) {
  setNames(lapply(set_names, function(set_name) {
    values = sparse_find_set_values(data, set_name)
    list(name = set_name, values = values,
         positions = setNames(seq_along(values), values))
  }), set_names)
}

sparse_build_index = function(spec, data) {
  assertions = Filter(function(assertion) !assertion$postsim, spec$assertions)
  definitions = c(spec$variables, spec$equations, assertions)
  all_domains = unlist(lapply(definitions, function(x) x$domains),
                       recursive = FALSE)
  set_names = unique(vapply(all_domains, function(x) x$set, ""))
  set_expressions = lapply(assertions, function(assertion) assertion$expression)
  for (definition in definitions) {
    for (domain in definition$domains) {
      if (!is.null(domain$predicate)) {
        set_expressions[[length(set_expressions) + 1L]] = domain$predicate
      }
    }
  }
  for (equation in spec$equations) {
    for (term in equation$terms) {
      set_names = c(set_names, vapply(term$sums, function(sum_spec) {
        sum_spec$set
      }, character(1)))
      set_expressions = c(set_expressions, .sparse_term_expressions(term))
    }
  }
  set_names = unique(c(
    set_names,
    unlist(lapply(set_expressions, sparse_expr_set_names), use.names = FALSE)
  ))
  for (update in spec$updates) {
    if (update$postsim) next
    for (domain in update$domains) {
      set_names = c(set_names, domain$set)
    }
    set_expressions = c(set_expressions, .sparse_update_expressions(update))
  }
  set_names = unique(c(
    set_names, unlist(lapply(set_expressions, sparse_expr_set_names),
                      use.names = FALSE)))
  sets = .tablo_index_sets(data, set_names)

  variables = list()
  global_start = 1L
  for (id in seq_along(spec$variables)) {
    definition = spec$variables[[id]]
    set_names_for_var = vapply(definition$domains, function(x) x$set, "")
    lengths = if (length(set_names_for_var)) {
      vapply(set_names_for_var, function(s) length(sets[[s]]$values), integer(1))
    } else integer()
    n = if (length(lengths)) prod(lengths) else 1L
    variables[[id]] = c(
      definition,
      list(
        id = id,
        sets = set_names_for_var,
        lengths = lengths,
        n = as.integer(n),
        global_start = as.integer(global_start),
        global_end = as.integer(global_start + n - 1L)
      )
    )
    global_start = global_start + n
  }

  equations = list()
  equation_start = 1L
  for (id in seq_along(spec$equations)) {
    definition = spec$equations[[id]]
    set_names_for_eq = vapply(definition$domains, function(x) x$set, "")
    lengths = if (length(set_names_for_eq)) {
      vapply(set_names_for_eq, function(s) length(sets[[s]]$values), integer(1))
    } else integer()
    n = if (length(lengths)) prod(lengths) else 1L
    equations[[id]] = c(
      definition,
      list(
        id = id,
        sets = set_names_for_eq,
        lengths = lengths,
        n = as.integer(n),
        row_start = as.integer(equation_start),
        row_end = as.integer(equation_start + n - 1L)
      )
    )
    equation_start = equation_start + n
  }

  index = list(
    sets = sets,
    variables = variables,
    equations = equations,
    variable_by_name = spec$variable_by_name,
    equation_count = as.integer(equation_start - 1L),
    variable_count = as.integer(global_start - 1L),
    closure_names = character(),
    endogenous_count = as.integer(global_start - 1L),
    pattern_cache = NULL,
    column_order = NULL,
    row_layout_ready = FALSE
  )
  sparse_rebuild_columns(index, character())
}

sparse_rebuild_columns = function(index, closure_names, swaps = list()) {
  closure_names = tolower(unique(as.character(closure_names)))
  unknown = setdiff(closure_names, names(index$variable_by_name))
  if (length(unknown)) {
    stop(sprintf("Unknown closure variable(s): %s",
                 paste(unknown, collapse = ", ")), call. = FALSE)
  }

  endo_start = 1L
  for (id in seq_along(index$variables)) {
    variable = index$variables[[id]]
    variable$exceptions = variable$replacement = NULL
    variable$exogenous = variable$name %in% closure_names
    if (variable$exogenous) {
      variable$endo_start = NA_integer_
    } else {
      variable$endo_start = as.integer(endo_start)
      endo_start = endo_start + variable$n
    }
    index$variables[[id]] = variable
  }
  index$closure_names = closure_names
  index$endogenous_count = as.integer(endo_start - 1L)
  index$pattern_cache = NULL
  index$column_order = NULL
  index$row_layout_ready = FALSE
  .closure_compile(index, swaps)
}

sparse_parse_label = function(label, include_positions = FALSE) {
  label = trimws(as.character(label))
  match = regexec("^([A-Za-z][A-Za-z0-9_.]*)\\[(.*)\\]$", label)
  parts = regmatches(label, match)[[1]]
  if (!length(parts)) {
    stop(sprintf("Shock name is not an indexed TABLO label: %s", label),
         call. = FALSE)
  }
  text = trimws(parts[[3]])
  token = "(?:\"[^\"]+\"|'[^']+'|[^,\"'\\[\\][:space:]]+)"
  if (nzchar(text) && !grepl(paste0("^", token, "(?:\\s*,\\s*", token, ")*$"),
                            text, perl = TRUE)) {
    stop(sprintf("Invalid indices in shock label: %s", label), call. = FALSE)
  }
  tokens = regmatches(text, gregexpr(token, text, perl = TRUE))[[1L]]
  ref = list(name = tolower(parts[[2]]),
             indices = gsub("^['\"]|['\"]$", "", tokens))
  if (include_positions) {
    ordinals = ifelse(grepl("^[0-9]+$", tokens), tokens, NA_character_)
    ref$positions = suppressWarnings(as.integer(ordinals))
  }
  ref
}

sparse_position_for_label = function(label, set_name, index) {
  if (length(label) == 0L || is.na(label)) return(NA_integer_)
  set = index$sets[[tolower(set_name)]]
  if (!is.null(set$positions[[label]])) {
    return(as.integer(set$positions[[label]]))
  }
  numeric_label = suppressWarnings(as.integer(label))
  if (!is.na(numeric_label) && numeric_label >= 1L &&
      numeric_label <= length(set$values)) {
    return(numeric_label)
  }
  NA_integer_
}

sparse_ref_global_position = function(ref, bindings, index) {
  id = index$variable_by_name[[ref$name]]
  if (is.null(id)) {
    stop(sprintf("Unknown variable in sparse expression: %s", ref$name),
         call. = FALSE)
  }
  variable = index$variables[[id]]
  if (!length(variable$sets)) return(variable$global_start)
  if (length(ref$indices) != length(variable$sets)) {
    stop(sprintf("Variable %s expects %s indices, got %s",
                 ref$name, length(variable$sets), length(ref$indices)),
         call. = FALSE)
  }
  positions = integer(length(variable$sets))
  for (d in seq_along(variable$sets)) {
    expr = ref$indices[[d]]
    value = if (is.name(expr) && !is.null(bindings[[as.character(expr)]])) {
      bindings[[as.character(expr)]]
    } else if (is.character(expr) && length(expr) == 1L) {
      expr
    } else if (!is.language(expr) && length(expr) == 1L) {
      expr
    } else {
      sparse_eval_expr(expr, NULL, bindings, index)
    }
    source_set = if (is.name(expr)) {
      bindings[[paste0(".set:", as.character(expr))]]
    } else NULL
    target_set = variable$sets[[d]]
    if (!is.null(source_set) && !identical(source_set, target_set) &&
        !is.null(index$sets[[source_set]]) &&
        !is.null(index$sets[[target_set]]) &&
        is.numeric(value) && length(value) == 1L && !is.na(value) &&
        value >= 1L && value <= length(index$sets[[source_set]]$values)) {
      value = index$sets[[source_set]]$values[[as.integer(value)]]
    }
    if (is.numeric(value) && length(value) == 1L && !is.na(value)) {
      set = index$sets[[variable$sets[[d]]]]
      if (value >= 1 && value <= length(set$values) &&
          identical(as.numeric(value), as.numeric(as.integer(value)))) {
        positions[[d]] = as.integer(value)
      } else {
        positions[[d]] = sparse_position_for_label(as.character(value),
                                                   variable$sets[[d]], index)
      }
    } else {
      positions[[d]] = sparse_position_for_label(as.character(value),
                                                 variable$sets[[d]], index)
    }
    if (is.na(positions[[d]])) {
      stop(sprintf("Cannot resolve index %s of %s",
                   paste(deparse(expr), collapse = " "), ref$name),
           call. = FALSE)
    }
  }
  stride = 1L
  local = 1L
  for (d in seq_along(positions)) {
    local = local + (positions[[d]] - 1L) * stride
    stride = stride * variable$lengths[[d]]
  }
  as.integer(variable$global_start + local - 1L)
}

sparse_implicit_exogenous_zero = function(value, name, index, local = NULL) {
  variable_id = index$variable_by_name[[tolower(name)]]
  if (is.null(variable_id) || !anyNA(value)) return(value)
  variable = index$variables[[variable_id]]
  if (length(variable$exceptions)) {
    if (is.null(local)) local = seq_along(value)
    zero = .closure_is_exogenous(variable, variable$global_start + local - 1L)
    value[is.na(value) & zero] = 0
  } else if (isTRUE(variable$exogenous)) value[is.na(value)] = 0
  value
}

.sparse_set_position = function(expr, state, bindings, index, n = NULL) {
  member = expr[[2L]]
  source = if (is.name(member)) bindings[[paste0(".set:", as.character(member))]]
  target = if (length(expr) == 3L) as.character(expr[[3L]]) else source
  if (is.null(target) || is.null(index$sets[[target]])) {
    stop("$POS requires a known index set", call. = FALSE)
  }
  position = if (is.null(n)) {
    sparse_eval_expr(member, state, bindings, index)
  } else {
    sparse_eval_expr_vectorized(member, state, bindings, index, n)
  }
  if (!is.null(source) && is.numeric(position)) {
    labels = index$sets[[source]]$values
    if (anyNA(position) || any(position < 1 | position > length(labels)) ||
        any(position != floor(position))) {
      stop(sprintf("$POS cannot resolve an index in SET %s", source), call. = FALSE)
    }
    if (identical(source, target)) return(position)
    position = labels[as.integer(position)]
  }
  .tablo_set_position(position, index$sets[[target]]$values, target)
}

.sparse_compare_indices = function(op, operands, values, bindings, index) {
  sets = vapply(operands, function(operand) {
    if (is.name(operand)) {
      set = bindings[[paste0(".set:", as.character(operand))]]
      if (!is.null(set)) return(set)
    }
    ""
  }, "")
  # Positions are comparable within one set. Across sets or against a
  # quoted element, compare the labels carried by the index bindings.
  if (!identical(sets[[1L]], sets[[2L]])) {
    for (i in seq_along(sets)) {
      if (nzchar(sets[[i]]) &&
          (nzchar(sets[[3L - i]]) || is.character(values[[3L - i]]))) {
        values[[i]] = index$sets[[sets[[i]]]]$values[values[[i]]]
      }
    }
  }
  if (any(nzchar(sets)) && all(vapply(values, is.character, logical(1)))) {
    values = lapply(values, tolower)
  }
  do.call(op, values)
}

sparse_eval_expr = function(expr, state, bindings, index) {
  if (is.null(expr)) return(NA_real_)
  if (is.name(expr)) {
    name = as.character(expr)
    if (!is.null(bindings[[name]])) return(bindings[[name]])
    if (!is.null(state) && !is.null(sparse_state_data(state)[[tolower(name)]])) {
      return(sparse_implicit_exogenous_zero(
        sparse_state_data(state)[[tolower(name)]], name, index
      ))
    }
    stop(sprintf("Undefined TABLO name '%s'", name), call. = FALSE)
  }
  if (!is.language(expr)) return(expr)
  if (length(expr) == 0L) return(NA_real_)

  op = as.character(expr[[1]])
  builtin_ops = c(
    "[", "(", "setpos", "sum", "isin", "ifelse", "!", ".tablo_divide",
    ".tablo_mapping_member",
    "+", "-", "*", "/", "^", "==", "!=", "<", ">",
    "<=", ">=", "&", "|", "exp", "loge", "log", "sqrt", "abs"
  )
  if (!(tolower(op) %in% builtin_ops) && !is.null(state) &&
      !is.null(sparse_state_data(state)[[tolower(op)]])) {
    ref = as.call(c(
      list(as.name("["), as.name(tolower(op))),
      as.list(expr)[-1L]
    ))
    return(sparse_eval_expr(ref, state, bindings, index))
  }
  if (op == "[") {
    ref = sparse_parse_ref(expr)
    array = if (is.null(state)) NULL else {
      if (is.environment(state)) state$data[[ref$name]] else state[[ref$name]]
    }
    if (is.null(array)) {
      stop(sprintf("Data array %s is missing", ref$name), call. = FALSE)
    }
    if (!length(ref$indices)) {
      return(sparse_implicit_exogenous_zero(array, ref$name, index))
    }
    dims = dim(array)
    if (is.null(dims) && is.null(names(array))) {
      return(sparse_implicit_exogenous_zero(
        as.numeric(array), ref$name, index
      ))
    }
    linear = sparse_data_linear_index(ref, state, bindings, index)
    return(sparse_implicit_exogenous_zero(
      as.numeric(array[[linear]]), ref$name, index, linear
    ))
  }

  if (op == "(") return(sparse_eval_expr(expr[[2L]], state, bindings, index))
  if (op == "setpos") return(.sparse_set_position(expr, state, bindings, index))
  if (op == "sum" && length(expr) >= 4L) {
    set_name = tolower(as.character(expr[[3]]))
    set = index$sets[[set_name]]
    if (is.null(set)) stop(sprintf("Unknown sum set %s", set_name),
                           call. = FALSE)
    total = 0
    for (position in seq_along(set$values)) {
      next_bindings = bindings
      next_bindings[[as.character(expr[[2]])]] = position
      next_bindings[[paste0(".set:", as.character(expr[[2]]))]] = set_name
      value = sparse_eval_expr(expr[[4]], state, next_bindings, index)
      if (length(value) != 1L) value = sum(value)
      total = total + value
    }
    return(total)
  }
  if (op == "isin" && length(expr) >= 3L) {
    index_value = sparse_eval_expr(expr[[2]], state, bindings, index)
    set_name = tolower(as.character(expr[[3]]))
    set = index$sets[[set_name]]
    if (is.null(set)) stop(sprintf("Unknown membership set %s", set_name),
                           call. = FALSE)
    source_name = bindings[[paste0(".set:", as.character(expr[[2]]))]]
    if (is.numeric(index_value) && length(index_value) == 1L &&
        !is.null(source_name) && !is.null(index$sets[[source_name]])) {
      source_set = index$sets[[source_name]]
      if (index_value >= 1L && index_value <= length(source_set$values)) {
        index_value = source_set$values[[as.integer(index_value)]]
      }
    }
    return(as.character(index_value) %in% as.character(set$values))
  }

  if (op == "ifelse") {
    condition = sparse_eval_expr(expr[[2]], state, bindings, index)
    if (is.na(condition)) return(NA_real_)
    if (condition) return(sparse_eval_expr(expr[[3L]], state, bindings, index))
    if (length(expr) >= 4L) {
      return(sparse_eval_expr(expr[[4L]], state, bindings, index))
    }
    return(0)
  }

  if (op == ".tablo_divide") {
    return(.tablo_divide(
      sparse_eval_expr(expr[[2L]], state, bindings, index),
      sparse_eval_expr(expr[[3L]], state, bindings, index),
      if (!is.null(expr[[4L]])) sparse_eval_expr(expr[[4L]], state, bindings, index),
      if (!is.null(expr[[5L]])) sparse_eval_expr(expr[[5L]], state, bindings, index)
    ))
  }
  if (op == ".tablo_mapping_member") {
    return(.tablo_mapping_member(
      sparse_eval_expr(expr[[2L]], state, bindings, index),
      sparse_state_data(state)[[as.character(expr[[3L]])]]
    ))
  }

  if (op == "!") return(!sparse_eval_expr(expr[[2]], state, bindings, index))

  if (op %in% c("+", "-", "*", "/", "^", "==", "!=", "<", ">",
                "<=", ">=", "&", "|")) {
    operands = as.list(expr)[-1L]
    args = lapply(operands, sparse_eval_expr,
                  state = state, bindings = bindings, index = index)
    if (op %in% c("==", "!=")) {
      return(.sparse_compare_indices(op, operands, args, bindings, index))
    }
    if (op == "-" && length(args) == 1L) return(-args[[1]])
    if (op == "/" && length(args) == 2L) {
      return(.tablo_divide(args[[1]], args[[2]]))
    }
    return(do.call(op, args))
  }

  if (op %in% c("exp", "loge", "log", "sqrt", "abs")) {
    value = sparse_eval_expr(expr[[2]], state, bindings, index)
    if (op == "loge") op = "log"
    return(get(op)(value))
  }

  stop(sprintf("Unsupported sparse expression operator: %s", op),
       call. = FALSE)
}

sparse_for_each_domain = function(domains, state, index, bindings = list(),
                                  callback, position = 1L) {
  if (position > length(domains)) {
    callback(bindings)
    return(invisible(NULL))
  }
  domain = domains[[position]]
  set = index$sets[[domain$set]]
  if (is.null(set)) stop(sprintf("Unknown domain set %s", domain$set),
                         call. = FALSE)
  for (value in seq_along(set$values)) {
    next_bindings = bindings
    next_bindings[[domain$index]] = value
    next_bindings[[paste0(".set:", domain$index)]] = domain$set
    valid = TRUE
    if (!is.null(domain$predicate)) {
      valid = .tablo_condition(
        sparse_eval_expr(domain$predicate, state, next_bindings, index),
        sprintf("TABLO qualifier (%s in %s)", domain$index, domain$set)
      )
    }
    if (valid) {
      sparse_for_each_domain(domains, state, index, next_bindings,
                             callback, position + 1L)
    }
  }
  invisible(NULL)
}

sparse_for_each_sum = function(sums, state, index, bindings, callback,
                               position = 1L) {
  if (position > length(sums)) {
    callback(bindings)
    return(invisible(NULL))
  }
  sum_spec = sums[[position]]
  set = index$sets[[sum_spec$set]]
  if (is.null(set)) stop(sprintf("Unknown sum set %s", sum_spec$set),
                         call. = FALSE)
  for (value in seq_along(set$values)) {
    next_bindings = bindings
    next_bindings[[sum_spec$index]] = value
    next_bindings[[paste0(".set:", sum_spec$index)]] = sum_spec$set
    sparse_for_each_sum(sums, state, index, next_bindings, callback,
                        position + 1L)
  }
  invisible(NULL)
}

sparse_build_row_layout = function(spec, index, state) {
  next_row = 1L
  for (id in seq_along(index$equations)) {
sparse_domain_count = function(domains, state, index) {
  if (!length(domains)) return(1L)
  simple = all(vapply(domains, function(domain) {
    is.null(domain$predicate)
  }, logical(1)))
  if (simple) {
    return(as.integer(prod(vapply(domains, function(domain) {
      length(index$sets[[domain$set]]$values)
    }, numeric(1)))))
  }
  count = 0L
  sparse_for_each_domain(
    domains, state, index,
    callback = function(bindings) count <<- count + 1L
  )
  count
}

    equation = index$equations[[id]]
    count = sparse_domain_count(equation$domains, state, index)
    equation$row_start = as.integer(next_row)
    equation$row_end = as.integer(next_row + count - 1L)
    equation$n = as.integer(count)
    index$equations[[id]] = equation
    next_row = next_row + count
  }
  index$equation_count = as.integer(next_row - 1L)
  index$row_layout_ready = TRUE
  index$pattern_cache = NULL
  index$column_order = NULL
  index
}

sparse_array_labels = function(array, base_name) {
  if (length(array) == 1L) return(sprintf("%s[]", base_name))
  dn = dimnames(array)
  if (is.null(dn)) return(sprintf("%s[%s]", base_name, seq_along(array)))
  if (length(dn) == 1L) return(sprintf("%s[%s]", base_name, dn[[1]]))
  combinations = expand.grid(dn, KEEP.OUT.ATTRS = FALSE,
                              stringsAsFactors = FALSE)
  labels = apply(combinations, 1L, function(row) {
    sprintf("%s[%s]", base_name,
            paste(sprintf("\"%s\"", row), collapse = ","))
  })
  as.character(labels)
}

sparse_materialize_labels = function(state, index, equations = TRUE,
                                     variables = TRUE) {
  data = if (is.environment(state)) state$data else state
  if (variables) {
    variable_labels = unlist(lapply(index$variables, function(variable) {
      sparse_array_labels(data[[variable$name]], variable$name)
    }), use.names = FALSE)
    data$variables = variable_labels
    numbers = seq_along(variable_labels)
    names(numbers) = variable_labels
    data$variableNumbers = numbers
  }
  if (equations) {
    equation_labels = unlist(lapply(index$equations, function(equation) {
      if (!length(equation$domains)) return(sprintf("%s[]", equation$name))
      domains = lapply(equation$domains, function(domain) {
        index$sets[[domain$set]]$values
      })
      combinations = expand.grid(domains, KEEP.OUT.ATTRS = FALSE,
                                 stringsAsFactors = FALSE)
      apply(combinations, 1L, function(row) {
        sprintf("%s[%s]", equation$name,
                paste(sprintf("\"%s\"", row), collapse = ","))
      })
    }), use.names = FALSE)
    data$equations = equation_labels
    numbers = seq_along(equation_labels)
    names(numbers) = equation_labels
    data$equationNumbers = numbers
  }
  data
}

sparse_estimate_index_bytes = function(index) {
  variable_bytes = sum(vapply(index$variables, function(v) 8 * v$n,
                              numeric(1)))
  equation_bytes = 8 * index$equation_count
  list(
    variable_storage = variable_bytes,
    equation_storage = equation_bytes,
    metadata = as.numeric(object.size(index))
  )
}

sparse_pattern_key = function(index) {
  paste(
    vapply(index$sets, function(set) paste(set$values, collapse = "\u001f"),
           character(1)),
    paste(index$closure_names, collapse = ","),
    paste(c(index$swaps$incoming, index$swaps$outgoing), collapse = ","),
    paste(index$equation_count, index$endogenous_count, sep = ":"),
    sep = "|"
  )
}

sparse_invalidate_pattern = function(index) {
  index$pattern_cache = NULL
  index
}
