generateEquationCoefficientMatrix = function(variableStatements, equationStatements) {
  toRet = list('equations=c()', 'variables=c()')
  for (s in equationStatements) {
    # Get the formula for each variable

    dimensions = s$parsed$elements[grep('\\(all,', s$parsed$elements)]
    qualifiers = gsub('<>', '!=', gsub(':', ",", gsub(
      '=', '==', gsub('\\(all,', 'all(', dimensions)
    )))


    equationName = s$parsed$equationName
    equationIndices = Map(function(f)
      str2lang(f)[[2]], qualifiers)


    if (length(equationIndices) > 0) {
      expr = sprintf(
        "sprintf('%s[%s]',%s)",
        equationName,
        paste(rep('\"%s\"', length(
          equationIndices
        )), collapse = ','),
        paste(unlist(equationIndices), collapse = ',')
      )

    } else {
      expr = sprintf("'%s[%s]'", equationName,
                     paste(rep('\"%s\"', length(
                       equationIndices
                     )), collapse = ','))
    }



    for (qualifier in c(qualifiers)) {
      q = str2lang(qualifier)
      expr = sprintf(#'for(%s in %s){%s}',
        'Map(function(%s)%s,%s)',
        deparse1(q[[2]]),
        expr,
        deparse1(q[[3]]))
    }
    if (length(qualifiers) == 0) {
      toRet[[length(toRet) + 1]] = sprintf('equations = c(equations,%s)' , expr)

    } else{
      toRet[[length(toRet) + 1]] = sprintf('equations = c(equations,unlist(%s))' , expr)

    }
  }


  for (s in variableStatements) {
    ref = sparse_parse_ref(correctFormula(s$parsed$equation))
    dimensions = s$parsed$elements[grepl("^\\s*\\(all,", s$parsed$elements)]
    domains = sparse_order_domains(lapply(dimensions, sparse_parse_qualifier),
                                   ref$indices)
    variableName = ref$name
    variableIndices = vapply(domains, function(domain) {
      deparse1(as.name(domain$index))
    }, "")


    if (length(variableIndices) > 0) {
      expr = sprintf(
        "sprintf('%s[%s]',%s)",
        variableName,
        paste(rep('\"%s\"', length(
          variableIndices
        )), collapse = ','),
        paste(variableIndices, collapse = ',')
      )
    } else {
      expr = sprintf("'%s[%s]'",
                     variableName,
                     paste(rep('\"%s\"', length(
                       variableIndices
                     )), collapse = ','))
    }

    for (domain in domains) {
      expr = sprintf(
        'Map(function(%s)%s,%s)',
        deparse1(as.name(domain$index)), expr, deparse1(as.name(domain$set))
      )
    }
    #    toRet[[length(toRet) + 1]] = expr
    if (length(domains) == 0) {
      toRet[[length(toRet) + 1]] = sprintf('variables = c(variables,%s)' , expr)

    } else{
      toRet[[length(toRet) + 1]] = sprintf('variables = c(variables,unlist(%s))' , expr)

    }
  }

  toRet[[length(toRet) + 1]] = 'equations = unname(equations)'
  toRet[[length(toRet) + 1]] = 'variables = unname(variables)'

  toRet[[length(toRet) + 1]] = 'equationNumbers = 1:length(equations)'
  toRet[[length(toRet) + 1]] = 'names(equationNumbers)=equations'

  toRet[[length(toRet) + 1]] = 'variableNumbers = 1:length(variables)'
  toRet[[length(toRet) + 1]] = 'names(variableNumbers)=variables'


  f = str2lang('function(data)return(data)')
  w = str2lang('within(data,{})')

  for (tr in toRet) {
    w[[3]][[length(w[[3]]) + 1]] = str2lang(tr)
  }

  f[[3]][[2]] = w

  return(eval(f))


}
