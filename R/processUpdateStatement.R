.tablo_sum_product_factors = function(expression, product_variables = NULL) {
  if (is.call(expression) && identical(expression[[1L]], as.name("("))) {
    return(.tablo_sum_product_factors(expression[[2L]], product_variables))
  }
  if (is.call(expression) && identical(expression[[1L]], as.name("*"))) {
    return(call("+", .tablo_sum_product_factors(expression[[2L]], product_variables),
                .tablo_sum_product_factors(expression[[3L]], product_variables)))
  }
  if (!is.null(product_variables)) {
    ref = if (is.name(expression) ||
              is.call(expression) && identical(expression[[1L]], as.name("["))) {
      sparse_parse_ref(expression)
    } else NULL
    rank = if (!is.null(ref)) product_variables[[ref$name]]
    if (is.null(rank) || length(ref$indices) != rank) {
      stop(sprintf("UPDATE (PRODUCT) requires percentage-change variable factors, got %s",
                   deparse1(expression)), call. = FALSE)
    }
  }
  expression
}

.tablo_update_expression = function(target, expression, qualifiers,
                                    product_variables = NULL) {
  if (any(grepl("^\\(\\s*explicit\\s*\\)$", qualifiers, ignore.case = TRUE))) {
    return(expression)
  }
  if (any(grepl("^\\(\\s*change\\s*\\)$", qualifiers, ignore.case = TRUE))) {
    return(call("+", target, expression))
  }
  if (any(grepl("^\\(\\s*percent_change\\s*\\)$", qualifiers,
                ignore.case = TRUE))) {
    return(call("*", target, call("+", 1, call("/", expression, 100))))
  }
  change = .tablo_sum_product_factors(expression, product_variables)
  call("*", target, call("+", 1, call("/", change, 100)))
}

processUpdateStatement = function(s, target = NULL) {
  dimensions = s$parsed$elements[grep('\\(all,', s$parsed$elements)]
  qualifiers = lapply(dimensions, .tablo_parse_all)



  frm = .tablo_statement_formula(s)

  if (s$class == "update") {
    frm[[3L]] = .tablo_update_expression(
      frm[[2L]], frm[[3L]], s$parsed$elements
    )
  }
  frm[[3L]] = .tablo_with_division(frm[[3L]])
  if (s$class == "update") {
    name = sparse_parse_ref(frm[[2L]])$name
    frm[[3L]] = call(".tablo_finite_update", frm[[3L]], name)
  }
  if (!is.null(target)) {
    if (is.name(frm[[2L]])) {
      frm[[2L]] = target
    } else {
      frm[[2L]][[2L]] = target
    }
  }

  if (length(qualifiers) > 0) {
    condition = list()
    for (l in 1:length(qualifiers)) {
      q = qualifiers[[l]]
      if (length(q) == 4) {
        condition[[length(condition) + 1]] = deparse1(.tablo_with_division(correctFormula(
          deparse1(q[[4]]), preserve_assignment = FALSE, mappings = s$mapping_dependencies
        )))
      }
    }

    for (l in 1:length(qualifiers)) {
      q = qualifiers[[l]]
      if (l == 1) {
        expr = sprintf(
          'for(%s in %s){%s}',
          deparse1(q[[2]]),
          deparse1(q[[3]]),
          ifelse(
            length(condition) == 0,
            deparse1(frm),
            sprintf(
              'if(%s){%s}',
              paste(condition, collapse = '&'),
              deparse1(frm)
            )
          )
        )
      } else {
        expr = sprintf(
          'for(%s in %s){%s}',
          deparse1(q[[2]]),
          deparse1(q[[3]]),
          expr
        )
      }
    }
  } else{
    expr = deparse1(frm)
  }
  return(deparse1(sumToMap(str2lang(expr))))
}
