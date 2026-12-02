.tablo_coefficient_bounds = function(qualifiers, name) {
  pattern = "^(ge\\b|gt\\b|le\\b|lt\\b|>=|<=|>|<)\\s*(.*)$"
  matches = regmatches(qualifiers, regexec(pattern, qualifiers, perl = TRUE))
  lapply(Filter(length, matches), function(match) {
    limit = suppressWarnings(as.numeric(match[[3L]]))
    if (!is.finite(limit)) {
      stop(sprintf("Invalid TABLO range qualifier for coefficient %s: %s",
                   name, match[[1L]]), call. = FALSE)
    }
    operator = switch(match[[2L]], ">=" = "ge", ">" = "gt", "<=" = "le",
                      "<" = "lt", match[[2L]])
    list(operator = operator, limit = limit)
  })
}

.tablo_check_coefficient_bounds = function(data, bounds, phase) {
  for (name in names(bounds)) {
    value = data[[name]]
    if (!is.numeric(value)) next
    for (bound in bounds[[name]]) {
      limit = bound$limit
      violations = switch(bound$operator, ge = value < limit, gt = value <= limit,
                          le = value > limit, lt = value >= limit)
      first = match(TRUE, violations, nomatch = 0L)
      if (first) {
        warning(sprintf(
          "TABLO coefficient %s is out of range after %s: value %s violates (%s %s)",
          name, phase, format(value[[first]]), toupper(bound$operator), format(limit)
        ), call. = FALSE)
      }
    }
  }
  invisible(NULL)
}

processCoefficientStatement = function(s) {
  dimensions = s$parsed$elements[grep('\\(all,', s$parsed$elements)]
  if (length(dimensions) == 0) {
    #toRet[[s$parsed$equation]] = NA
    return(sprintf('%s=NA', s$parsed$equation))
  } else {
    qualifiers = gsub('\\(all,', 'all(', dimensions)

    dn = list()
    for (q in qualifiers) {
      dn[[str2lang(q)[[2]]]] = str2lang(q)[[3]]
    }


    #      toRet[[str2lang(s$parsed$equation)[[1]]]] = array(NA, dim = unlist(Map(function(f)length(f), dn)), dimnames = dn)
    pe = str2lang(s$parsed$equation)
    return(
      sprintf(
        '%s = array(NA, dim = c(%s), dimnames = list(%s))',
        as.character(pe[[1]]),
        paste(
          'length(',
          Map(function(f)
            dn[[pe[[f]]]], 2:length(pe)),
          ')',
          sep = '',
          collapse = ','
        ),
        paste(
          Map(
            function(f)
              sprintf('%s=%s', as.character(dn[[pe[[f]]]]), as.character(dn[[pe[[f]]]])),
            2:length(pe)
          ),
          sep = '',
          collapse = ','
        )
      )
    )
  }
}

