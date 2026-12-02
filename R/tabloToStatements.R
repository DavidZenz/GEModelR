
removeComments <- function(linn) {
  # Remove line comments

  #linn = linn[substr(linn, 1, 1) != "!"]
  linn = linn[nchar(linn) > 0]

  # Remove block comments

  inComment = F
  include = c()
  for (i in 1:length(linn)) {
    if (substr(linn[i], 1, 2) == "/*" & inComment == F) {
      inComment = T
    } else if (substr(linn[i], 1, 2) == "*/" & inComment == T) {
      inComment = F
    } else if (!inComment) {
      include = c(include, i)
    }
  }

  linn = linn[include]
  return(linn)
}


breakLine <- function(line, definitions) {
  return(Map(function(d)
    trimws(substr(
      line,
      ifelse(is.null(d$from), 1, d$from),
      ifelse(is.null(d$to), nchar(line), d$to)
    )), definitions))

}
readFirstWord = function(statement){

  statement = trimws(statement)

  if(grepl("^equation",statement, ignore.case = TRUE)){
    firstWord = "equation"
  } else if(grepl("^variable",statement, ignore.case = TRUE)){
    firstWord = "variable"
  } else if(grepl("^read",statement, ignore.case = TRUE)){
    firstWord = "read"
  } else if(grepl("^write",statement, ignore.case = TRUE)){
    firstWord = "write"
  } else if(grepl("^file",statement, ignore.case = TRUE)){
    firstWord = "file"
  } else if(grepl("^assertion",statement, ignore.case = TRUE)){
    firstWord = "assertion"
  } else if(grepl("^set",statement, ignore.case = TRUE)){
    firstWord = "set"
  } else if(grepl("^subset",statement, ignore.case = TRUE)){
    firstWord = "subset"
  } else if(grepl("^mapping\\b", statement, ignore.case = TRUE)){
    firstWord = "mapping"
  } else if(grepl("^coefficient",statement, ignore.case = TRUE)){
    firstWord = "coefficient"
  } else if(grepl("^update",statement, ignore.case = TRUE)){
    firstWord = "update"
  } else if(grepl("^formula",statement, ignore.case = TRUE)){
    firstWord = "formula"
  } else if(grepl("^postsim\\b", statement, ignore.case = TRUE)){
    firstWord = "postsim"
  } else if(grepl("^zerodivide",statement, ignore.case = TRUE)){
    firstWord = "zerodivide"
  } else {
    firstWord = ""
  }

  return(list(firstWord = firstWord, rest = trimws(substr(statement,nchar(firstWord)+1,nchar(statement)))))
}

readEquationName = function(statement){

  statement = trimws(statement)

  findName = gregexpr('^[a-z]{1,}[a-z0-9_]{1,}', statement, ignore.case = TRUE)[[1]]

  firstWord = substr(statement, findName, attributes(findName)$match.length)

  return(list(firstWord = firstWord, rest = trimws(substr(statement,attributes(findName)$match.length+1,nchar(statement)))))
}
fileToStatements = function(fileName) {
  source = tolower(readChar(fileName, file.info(fileName)$size))
  source = chartr("\r\n\t", "   ", source)
  marks = gregexpr("!\\[\\[!|!\\]\\]!|[!#;'\"\\\\]", source, perl = TRUE)[[1L]]
  ends = marks + attr(marks, "match.length") - 1L
  tokens = substring(source, marks, ends)

  statements = list()
  parts = labels = character()
  start = 1L
  quoted = ""
  escaped_position = 0L
  in_label = in_comment = FALSE
  strong_depth = 0L

  append_part = function(end) {
    part = substr(source, start, end)
    if (in_label) labels <<- c(labels, part) else parts <<- c(parts, part)
  }
  finish_statement = function() {
    statement = trimws(.tablo_transform_unquoted(
      paste0(parts, collapse = ""), function(text) {
        text = gsub(" +", " ", text)
        gsub("\\bif\\b", "IF", chartr("[]{}", "()()", text))
      }
    ))
    if (nzchar(statement)) {
      statements[[length(statements) + 1L]] <<- list(
        statement = statement, comment = trimws(paste0(labels, collapse = ""))
      )
    }
    parts <<- character()
    labels <<- character()
  }

  for (i in seq_along(tokens)) {
    token = tokens[[i]]
    position = marks[[i]]
    if (nzchar(quoted)) {
      if (position == escaped_position) next
      if (token == "\\") escaped_position = position + 1L
      if (token == quoted) quoted = ""
      next
    }
    if (token == "![[!") {
      if (!in_comment && strong_depth == 0L) append_part(position - 1L)
      strong_depth = strong_depth + 1L
      next
    }
    if (strong_depth > 0L) {
      if (token == "!]]!") {
        strong_depth = strong_depth - 1L
        if (!in_comment && strong_depth == 0L) start = ends[[i]] + 1L
      }
      next
    }
    if (token == "!") {
      if (!in_comment) append_part(position - 1L)
      in_comment = !in_comment
      start = position + 1L
      next
    }
    if (in_comment) next
    if (token == "!]]!") stop("Unexpected TABLO strong comment end", call. = FALSE)
    if (token == "#") {
      append_part(position - 1L)
      in_label = !in_label
      start = position + 1L
      next
    }
    if (in_label) next
    if (token %in% c('"', "'")) quoted = token
    if (token == ";") {
      append_part(position - 1L)
      finish_statement()
      start = position + 1L
    }
  }
  if (nzchar(quoted) || in_label || in_comment || strong_depth > 0L) {
    stop("Unterminated TABLO literal, label or comment", call. = FALSE)
  }
  append_part(nchar(source))
  finish_statement()
  statements
}

generateParsedInput = function(statement){
  # Pattern ()()expression

  inParenthesis=0
  element = ''
  elements=list()
  unquoted = .tablo_mask_literals(statement)
  i = 1L

  for(i in seq_len(nchar(statement))){
    token = substr(unquoted, i, i)
    if(token=='(' & inParenthesis==0){
      element = paste(element,substr(statement,i,i),sep='')
      inParenthesis = inParenthesis+1
    }
    else if(inParenthesis==0 & ! substr(statement,i,i) %in% c(' ')){
      break
    } else if (inParenthesis>0 & token==')'){
      element = paste(element,substr(statement,i,i),sep='')
      if(inParenthesis==1){
        elements[[length(elements)+1]]=element
        element=''
      }
      inParenthesis=inParenthesis-1
    }
    else{
      element = paste(element,substr(statement,i,i),sep='')
      if(token=='('){
        inParenthesis = inParenthesis+1
      }
    }
  }

  equation = substr(statement, i,nchar(statement))

  return(list(elements=elements, equation = equation))
}

generateParsedInputEquation = function(statement) {
  #statement = "(all,i,IND)(all,o,OCC)x1lab[i,o] = x1lab_o[i] - SIGMA1LAB[i]*(p1lab[i,o] - p1lab_o[i])"
  #statement="Equation E_SalesDecompA(all,c,COM)(all,d,DEST) INITSALES(c)*SalesDecomp(c,d) = 100*delSale(c,\"dom\",d)"

  # Find all valid elements
  # In equation, you can only specify (all,X,Y)
  foundElements = gregexpr(
    "\\(\\s*all\\s*,\\s*[a-z]{1,}[a-z0-9_]{0,}\\s*,\\s*[a-z]{1,}[a-z0-9_]{0,}\\s*\\)",
    .tablo_mask_literals(statement),
    ignore.case = TRUE
  )


  elements = Map(function(f) {
    substr(
      statement,
      foundElements[[1]][f],
      foundElements[[1]][f] + attributes(foundElements[[1]])$match.length[f] - 1
    )
  }, 1:length(foundElements[[1]]))

  equation = substr(
    statement,
    foundElements[[1]][length(foundElements[[1]])] + attributes(foundElements[[1]])$match.length[length(foundElements[[1]])],
    nchar(statement)
  )

  return(list(elements = elements, equation = equation))
}


# This takes as input a filename for a tablo file and returns a list of statements
tabloToStatements = function(tablo){

  cleanLines = fileToStatements(tablo)

  cleanLines = Map(function(f){
    temp = readFirstWord(f$statement)
    f$class = tolower(temp$firstWord)
    f$command = temp$rest
    #class(f$command)=f$class
    return(f)
  }
  , cleanLines)


  # If there is no statement, then use the statment before
  for(n in seq_along(cleanLines)[-1L]){
    if(cleanLines[[n]]$class==""){
      cleanLines[[n]]$class = cleanLines[[n-1]]$class
    }
  }

  cleanLinesParsed = Map(function(f){
    if(f$class=='equation'){
      # Equations are recorded very differently from the rest of the objects in TABLO
      getEquationName=readEquationName(f$command)
      temp =generateParsedInputEquation(getEquationName$rest)
      temp$equationName=getEquationName$firstWord
    }else {
      temp = generateParsedInput(f$command)
    }
    f$parsed = temp
    return(f)
  },cleanLines)

  .tablo_mark_step_reloads(
    .mark_optional_read_defaults(.tablo_mark_mappings(.tablo_mark_division(cleanLinesParsed)))
  )

}
