.tablo_qualifiers = function(statement) {
  elements = unlist(statement$parsed$elements, use.names = FALSE)
  elements = elements[!grepl("^\\(\\s*all\\s*,", elements)]
  elements = gsub('"[^"]*"', '""', elements)
  trimws(unlist(strsplit(sub("\\)$", "", sub("^\\(", "", elements)),
                         ",", fixed = TRUE), use.names = FALSE))
}

.tablo_formula_is_initial = function(statement) {
  if (!is.null(statement$mapping)) return(TRUE)
  qualifiers = .tablo_qualifiers(statement)
  "initial" %in% qualifiers ||
    (!("always" %in% qualifiers) && isTRUE(statement$formula_initial_default))
}

.tablo_integer_formula = function(value, target) {
  if (!is.numeric(value) || is.complex(value) ||
      any(!is.finite(value) | value != trunc(value))) {
    stop(sprintf("TABLO FORMULA for INTEGER coefficient %s requires integer values",
                 target), call. = FALSE)
  }
  value
}

processFormulaStatement = function(s, previous_levels = NULL){
  frm = .tablo_statement_formula(s)
  frm[[3L]] = .tablo_with_division(frm[[3L]], s$division)
  if (!is.null(previous_levels)) {
    ref = sparse_parse_ref(frm[[2L]])
    previous = call("[[", previous_levels, ref$name)
    frm[[3L]] = if (length(ref$indices)) {
      as.call(c(list(as.name("["), previous), ref$indices))
    } else previous
  } else if (!is.null(s$mapping)) {
    frm[[3L]] = call(".tablo_mapping_values", frm[[3L]], as.name(s$mapping$to),
                     s$mapping)
  } else if (isTRUE(s$integer_coefficient)) {
    ref = sparse_parse_ref(frm[[2L]])
    frm[[3L]] = call(".tablo_integer_formula", frm[[3L]], ref$name)
  }
  #frm = correctFormula(gsub(":","%:%",gsub('>==','>=',gsub('<==','<=',gsub('=','=',s$parsed$equation)))))

  dimensions = s$parsed$elements[grep('\\(all,', s$parsed$elements)]
  qualifiers = lapply(dimensions, .tablo_parse_all)

  if (length(qualifiers) > 0) {
    condition = list()
    for (l in 1:length(qualifiers)) {
      q = qualifiers[[l]]
      if (length(q) == 4) {
        condition[[length(condition) + 1]] = deparse1(.tablo_with_division(correctFormula(
          deparse1(q[[4]]), preserve_assignment = FALSE, mappings = s$mapping_dependencies
        ), s$division))
      }
    }

    for (l in 1:length(qualifiers)) {
      q = qualifiers[[l]]
      if (l == 1) {
        expr = sprintf(
          'for(%s in %s){%s}',
          paste0(deparse1(q[[2]]),collapse=' '),
          paste0(deparse1(q[[3]]),collapse=' '),
          ifelse(
            length(condition) == 0,
            paste0(deparse1(frm),collapse=' '),
            sprintf(
              'if(%s){%s}',
              paste(condition, collapse = '&'),
              paste0(deparse1(frm), collapse=' ')
            )
          )
        )
      } else {
        expr = sprintf(
          'for(%s in %s){%s}',
          paste0(deparse1(q[[2]]),collapse=' '),
                 paste0(deparse1(q[[3]]),collapse=' '),
          expr
        )
      }
    }
  } else{
    expr = paste0(deparse1(frm),collapse=' ')
  }
  return(paste0(deparse1(sumToMap(str2lang(expr))),collapse=' '))
}
