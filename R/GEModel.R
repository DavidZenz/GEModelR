# properties:
#   TABLO as a recipe
#   data files as data
#   exogenous variables as a definition
# methods:
#   solve the model (for the given coefficients)
#   update data (execute all updates/formulas always)

.legacy_check_solution = function(A, solution, rhs) {
  # Check the residual relative to the actual right-hand side, including
  # tiny shocks. A unit absolute floor can hide an incompatible target.
  lhs = as.numeric(A %*% as.numeric(solution))
  rhs = as.numeric(rhs)
  if (length(lhs) != length(rhs) || any(!is.finite(solution))) {
    stop("Invalid legacy candidate solution", call. = FALSE)
  }
  residual = sparse_relative_l2(lhs - rhs, rhs, absolute_floor = 0)
  if (!is.finite(residual) || residual > 2e-7) {
    stop(sprintf(
      "Legacy candidate relative residual %.3e exceeds tolerance %.3e",
      residual, 2e-7
    ), call. = FALSE)
  }
  invisible(NULL)
}

.gemodelr_condition = function(primary_class, message, fields = list()) {
  if (!is.character(primary_class) || length(primary_class) != 1L ||
      is.na(primary_class) || !grepl("^GEModelR_", primary_class)) {
    stop("primary_class must be one GEModelR condition class", call. = FALSE)
  }
  if (!is.character(message) || length(message) != 1L || is.na(message)) {
    stop("message must be one non-missing character value", call. = FALSE)
  }
  if (!is.list(fields) || is.object(fields) ||
      (length(fields) && (is.null(names(fields)) ||
                          anyNA(names(fields)) ||
                          any(!nzchar(names(fields))) ||
                          anyDuplicated(names(fields))))) {
    stop("fields must be a uniquely named list", call. = FALSE)
  }
  fields = fields[setdiff(names(fields), c("message", "call"))]
  structure(
    c(list(message = message, call = NULL), fields),
    class = c(primary_class, "error", "condition")
  )
}

.gemodelr_abort_validation = function(
    message, operation, next_method, action, fields = list()) {
  condition_fields = list(
    operation = operation,
    failure_phase = "validation",
    accepted_numerical_state = FALSE,
    retryable_postsim = FALSE,
    remediation = list(next_method = next_method, action = action)
  )
  condition_fields[names(fields)] = NULL
  condition_fields = c(condition_fields, fields)
  stop(.gemodelr_condition(
    "GEModelR_validation_error", message, condition_fields
  ))
}

.gemodelr_match_arg = function(value, choices, operation, argument, action) {
  tryCatch(
    match.arg(value, choices),
    error = function(error) {
      .gemodelr_abort_validation(
        conditionMessage(error), operation, operation, action,
        fields = list(
          argument = argument,
          requested_value = value,
          allowed_values = choices,
          cause = conditionMessage(error)
        )
      )
    }
  )
}

.gemodelr_validate_solve_counts = function(iter, steps) {
  maximum = .Machine$integer.max
  valid_iter = is.numeric(iter) && length(iter) == 1L &&
    !is.na(iter) && is.finite(iter) && iter >= 1 && iter <= maximum &&
    iter == floor(iter)
  if (!valid_iter) {
    .gemodelr_abort_validation(
      sprintf("iter must be one positive integer no greater than %s", maximum),
      "solveModel", "solveModel",
      "Pass iter as one finite positive integer",
      fields = list(argument = "iter", requested_value = iter)
    )
  }
  valid_steps = is.numeric(steps) && length(steps) >= 1L &&
    length(steps) <= 3L && all(!is.na(steps)) && all(is.finite(steps)) &&
    all(steps >= 1) && all(steps <= maximum) &&
    all(steps == floor(steps)) && !anyDuplicated(steps)
  if (!valid_steps) {
    .gemodelr_abort_validation(
      paste(
        "steps must contain one to three distinct positive integers",
        sprintf("no greater than %s", maximum)
      ),
      "solveModel", "solveModel",
      "Pass one, two, or three distinct finite positive integer step counts",
      fields = list(argument = "steps", requested_value = steps)
    )
  }
  invisible(NULL)
}

.gemodelr_validate_solve_flags = function(postsim, diagnostics) {
  flags = list(postsim = postsim, diagnostics = diagnostics)
  for (argument in names(flags)) {
    value = flags[[argument]]
    valid = is.logical(value) && length(value) == 1L && !is.na(value)
    if (!valid) {
      .gemodelr_abort_validation(
        sprintf("%s must be one non-missing logical value", argument),
        "solveModel", "solveModel",
        sprintf("Pass %s = TRUE or %s = FALSE", argument, argument),
        fields = list(
          argument = argument,
          requested_value = value,
          allowed_values = c(TRUE, FALSE)
        )
      )
    }
  }
  invisible(NULL)
}

.gemodelr_require_tablo = function(model, operation) {
  if (is.function(model$skeletonGenerator) &&
      is.function(model$generateVariables) &&
      length(model$tabloStatements) && length(model$sparseSpec)) {
    return(invisible(NULL))
  }
  .gemodelr_abort_validation(
    sprintf("%s requires a successfully loaded TABLO model", operation),
    operation, "loadTablo",
    sprintf("Call loadTablo() with a valid TABLO file before %s", operation),
    fields = list(required_method = "loadTablo")
  )
}

.gemodelr_require_runtime = function(model, operation,
                                    requested_engine = NULL) {
  .gemodelr_require_tablo(model, operation)
  loaded_engine = model$loadedEngine
  if (length(loaded_engine) != 1L || is.na(loaded_engine) ||
      !loaded_engine %in% c("legacy", "sparse")) {
    .gemodelr_abort_validation(
      sprintf("%s requires model data to be loaded", operation),
      operation, "loadData",
      sprintf("Call loadData(engine = \"legacy\" or \"sparse\") before %s",
              operation),
      fields = list(required_method = "loadData")
    )
  }
  if (!is.null(requested_engine) &&
      !identical(requested_engine, loaded_engine)) {
    .gemodelr_abort_validation(
      sprintf(
        "%s requested engine '%s', but loadData() initialized '%s'",
        operation, requested_engine, loaded_engine
      ),
      operation, "loadData",
      sprintf("Call loadData(engine = \"%s\") before %s",
              requested_engine, operation),
      fields = list(
        requested_engine = requested_engine,
        loaded_engine = loaded_engine,
        required_method = "loadData"
      )
    )
  }
  invisible(NULL)
}

#' GEModel reference-class facade
#'
#' Create a GEModel reference-class generator. Instances provide the supported
#' interface for loading a TABLO model and its data, configuring closure and
#' shocks, solving with the legacy or sparse engine, and inspecting the
#' resulting model state and solve diagnostics. Use the model methods for
#' supported state changes rather than modifying compiler, index, or cache
#' fields directly. New data loads use sparse execution by default.
#' Choose legacy explicitly when loading data for older workflows.
#' Solves and memory estimates use the loaded engine. See the
#' package help. SuiteSparse is recognized but unavailable in supported builds.
#'
#' @name GEModel
#' @aliases GEModel-class
#' @docType class
#' @export GEModel
#' @seealso \code{\link{GEModelR-package}}
GEModel = setRefClass(
  "GEModel",
  fields = list(
    shocks = "numeric",
    skeletonGenerator = 'function',
    sparseSkeletonGenerator = 'function',
    equationCoefficientMatrixGenerator = 'function',
    equationCoefficientGenerator = 'function',
    generateVariables = 'function',
    generateUpdates = 'function',
    data = 'list',
    solution = 'numeric',
    changeVariables = 'character',
    variables = 'character',
    basicChangeVariables = 'character',
    variableValues = 'list',
    tabloStatements = 'list',
    sparseSpec = 'list',
    sparseIndex = 'list',
    sparseState = 'environment',
    loadedEngine = 'character',
    closure = 'character',
    explicitShocks = 'list',
    sourceData = 'list',
    memoryBudget = 'numeric',
    lastDiagnostics = 'list',
    compactOutput = 'list',
    .closureSwaps = 'list',
    .postsimRecord = 'list'
  ),
  methods = list(
    # Loads a tablo without any data (only produces generic functions to genrate coefficients/equation coefficients etc.)
    loadTablo = function(tabloPath) {
      if (!is.character(tabloPath) || length(tabloPath) != 1L ||
          is.na(tabloPath) || !nzchar(tabloPath) ||
          !file.exists(tabloPath) || dir.exists(tabloPath)) {
        .gemodelr_abort_validation(
          "tabloPath must identify one existing TABLO file",
          "loadTablo", "loadTablo",
          "Call loadTablo() with a readable, valid TABLO file",
          fields = list(argument = "tabloPath", requested_path = tabloPath)
        )
      }
      prepared = tryCatch({
        legacy_results = tryCatch(processTablo(tabloPath),
                                  error = function(error) NULL)
        sparse_results = tryCatch(
          sparse_process_tablo(tabloPath, legacy_results$statements),
          error = function(error) NULL
        )
        results = if (!is.null(legacy_results)) {
          legacy_results
        } else {
          sparse_results
        }
        if (is.null(results)) {
          stop("TABLO parsing did not produce a usable model", call. = FALSE)
        }
        sparse_generator = if (!is.null(sparse_results)) {
          sparse_results$skeletonGenerator
        } else {
          results$skeletonGenerator
        }
        sparse_spec = if (!is.null(sparse_results) &&
                          !is.null(sparse_results$sparseSpec)) {
          sparse_results$sparseSpec
        } else if (!is.null(results$sparseSpec)) {
          results$sparseSpec
        } else {
          sparse_compile_spec(results$statements)
        }
        basic_change_variables = if (is.null(results$changeVariables)) {
          character()
        } else {
          as.character(results$changeVariables)
        }
        source_record = .serialization_capture_tablo(tabloPath)
        required_functions = c(
          "skeletonGenerator", "equationCoefficientMatrixGenerator",
          "equationCoefficientGenerator", "generateVariables",
          "generateUpdates"
        )
        functions = list(
          skeletonGenerator = results$skeletonGenerator,
          equationCoefficientMatrixGenerator =
            results$equationCoefficientMatrixGenerator,
          equationCoefficientGenerator =
            results$equationCoefficientGenerator,
          generateVariables = results$generateVariables,
          generateUpdates = results$generateUpdates,
          sparseSkeletonGenerator = sparse_generator
        )
        if (!all(vapply(functions[required_functions], is.function,
                        logical(1))) ||
            !is.function(functions$sparseSkeletonGenerator) ||
            !is.character(results$variables) ||
            !is.list(results$statements) || !is.list(sparse_spec) ||
            !is.list(source_record)) {
          stop("TABLO setup produced an invalid model structure",
               call. = FALSE)
        }
        list(
          functions = functions,
          basic_change_variables = basic_change_variables,
          variables = results$variables,
          statements = results$statements,
          sparse_spec = sparse_spec,
          source_data = source_record
        )
      }, error = function(error) {
        if (inherits(error, "GEModelR_validation_error")) stop(error)
        .gemodelr_abort_validation(
          sprintf("Unable to process TABLO file: %s", conditionMessage(error)),
          "loadTablo", "loadTablo",
          "Retry loadTablo() with a readable, valid TABLO file",
          fields = list(
            argument = "tabloPath",
            requested_path = tabloPath,
            cause = conditionMessage(error),
            failure_phase = "loadTablo"
          )
        )
      })

      skeletonGenerator <<- prepared$functions$skeletonGenerator
      sparseSkeletonGenerator <<- prepared$functions$sparseSkeletonGenerator
      equationCoefficientMatrixGenerator <<-
        prepared$functions$equationCoefficientMatrixGenerator
      equationCoefficientGenerator <<-
        prepared$functions$equationCoefficientGenerator
      generateVariables <<- prepared$functions$generateVariables
      generateUpdates <<- prepared$functions$generateUpdates
      basicChangeVariables <<- prepared$basic_change_variables
      variables <<- prepared$variables
      tabloStatements <<- prepared$statements
      if (length(.closureSwaps)) .closure_retire_shocks(.self, closure)
      .closureSwaps <<- list()
      sparseSpec <<- prepared$sparse_spec
      sourceData <<- prepared$source_data
      data <<- list()
      solution <<- numeric()
      changeVariables <<- character()
      variableValues <<- list()
      sparseIndex <<- list()
      sparseState <<- sparse_make_state(list())
      loadedEngine <<- character()
      lastDiagnostics <<- list()
      compactOutput <<- list()
      .postsimRecord <<- list()
      invisible(.self)
    },
    loadData = function(inputData, engine = c("sparse", "legacy")) {
      engine = .gemodelr_match_arg(
        engine, c("sparse", "legacy"), "loadData", "engine",
        "Call loadData() with engine = 'legacy' or engine = 'sparse'"
      )
      .gemodelr_require_tablo(.self, "loadData")
      prepared = tryCatch({
        source_record = sourceData
        source_record$loaded_data = inputData
        source_record$data_fingerprint =
          .serialization_object_fingerprint(inputData)
        if (length(sparseSpec$compile_errors)) {
          errors = unique(as.character(sparseSpec$compile_errors))
          stop(sprintf(
            "TABLO compilation failed for %s equation(s): %s",
            length(errors), paste(errors, collapse = "; ")
          ), call. = FALSE)
        }
        generator = if (engine == "sparse" &&
                        is.function(sparseSkeletonGenerator)) {
          sparseSkeletonGenerator
        } else {
          skeletonGenerator
        }
        if (!is.function(generator) || !is.function(generateVariables)) {
          stop("TABLO generators are unavailable", call. = FALSE)
        }
        generated_data = generator(inputData)
        .tablo_check_coefficient_bounds(generated_data, sparseSpec$coefficient_bounds,
                                        "initialization")
        if (engine == "sparse") {
          generated_data = generateVariables(generated_data)
          sparse_state = sparse_make_state(generated_data)
          sparse_index = sparse_build_index(sparseSpec, generated_data)
          sparse_index = sparse_rebuild_columns(sparse_index, closure)
          sparse_initialize_update_targets(
            sparse_state, sparse_index, sparseSpec,
            updates = sparseSpec$simulation_updates
          )
          sparse_index = sparse_build_row_layout(
            sparseSpec, sparse_index, sparse_state
          )
          list(
            data = sparse_state_data(sparse_state),
            variable_values = list(),
            change_variables = basicChangeVariables,
            sparse_state = sparse_state,
            sparse_index = sparse_index,
            source_data = source_record,
            loaded_engine = "sparse"
          )
        } else {
          generated_data = equationCoefficientMatrixGenerator(generated_data)
          generated_data = generateVariables(generated_data)
          variable_values = generated_data[variables]
          change_variables = generated_data$variables[
            substr(
              generated_data$variables, 1,
              regexpr("\\[", generated_data$variables) - 1
            ) %in% basicChangeVariables
          ]
          list(
            data = generated_data,
            variable_values = variable_values,
            change_variables = change_variables,
            sparse_state = sparse_make_state(list()),
            sparse_index = list(),
            source_data = source_record,
            loaded_engine = "legacy"
          )
        }
      }, error = function(error) {
        if (inherits(error, "GEModelR_validation_error")) stop(error)
        remediation = if (grepl("TABLO compilation failed",
                                conditionMessage(error), fixed = TRUE)) {
          list(
            next_method = "loadTablo",
            action = "Correct the TABLO compilation issue and reload it with loadTablo()"
          )
        } else {
          list(
            next_method = "loadData",
            action = "Retry loadData() with valid model data for the selected engine"
          )
        }
        .gemodelr_abort_validation(
          sprintf("Unable to initialize the %s runtime: %s", engine,
                  conditionMessage(error)),
          "loadData", remediation$next_method, remediation$action,
          fields = list(
            argument = "inputData",
            requested_engine = engine,
            cause = conditionMessage(error),
            failure_phase = "loadData"
          )
        )
      })

      if (length(.closureSwaps)) .closure_retire_shocks(.self, closure)
      .closureSwaps <<- list()
      data <<- prepared$data
      variableValues <<- prepared$variable_values
      changeVariables <<- prepared$change_variables
      sparseState <<- prepared$sparse_state
      sparseIndex <<- prepared$sparse_index
      sourceData <<- prepared$source_data
      loadedEngine <<- prepared$loaded_engine
      solution <<- numeric()
      lastDiagnostics <<- list()
      compactOutput <<- list()
      .postsimRecord <<- list()
      invisible(.self)
    },
    setShocks = function(shocks) {
      normalized = sparse_normalize_shocks(shocks)
      if (isTRUE(loadedEngine %in% c("legacy", "sparse")) &&
          length(normalized$labels)) {
        tryCatch(
          .closure_coordinates(normalized$labels, .closure_index(.self)),
          error = function(error) {
            .gemodelr_abort_validation(
              sprintf("Invalid shock label: %s", conditionMessage(error)),
              "setShocks", "setShocks",
              "Use labels for declared TABLO variables and indices",
              fields = list(
                argument = "shocks",
                cause = conditionMessage(error)
              )
            )
          }
        )
      }
      shocks <<- if (is.null(shocks)) numeric() else shocks
      explicitShocks <<- if (is.null(shocks)) list() else normalized
      .postsimRecord <<- list()
      lastDiagnostics <<- list()
    },
    gtap = function() .gtap_helpers(.self),
    swapClosure = function(makeEndogenous, makeExogenous) {
      .closure_swap(.self, makeEndogenous, makeExogenous)
    },
    setClosure = function(exogenous_variables) {
      sparse_set_closure_state(.self, exogenous_variables)
      solution <<- numeric()
      compactOutput <<- list()
      .postsimRecord <<- list()
      lastDiagnostics <<- list()
      invisible(.self)
    },
    setMemoryBudget = function(bytes) {
      sparse_set_memory_budget_state(.self, bytes)
    },
    estimateMemory = function(engine = NULL,
                              postsim = TRUE, backend = "Matrix") {
      if (!is.null(engine)) {
        engine = .gemodelr_match_arg(
          engine, c("legacy", "sparse"), "estimateMemory", "engine",
          "Call estimateMemory() with engine = 'legacy' or engine = 'sparse'"
        )
      }
      .gemodelr_require_runtime(.self, "estimateMemory", engine)
      engine = loadedEngine
      backend = .gemodelr_match_arg(
        backend, if (engine == "sparse") .sparse_backend_ids else "Matrix",
        "estimateMemory", "backend", "Use a sparse backend ID with engine = 'sparse'"
      )
      if (!is.logical(postsim) || length(postsim) != 1L || is.na(postsim)) {
        .gemodelr_abort_validation(
          "postsim must be one non-missing logical value",
          "estimateMemory", "estimateMemory",
          "Call estimateMemory() with postsim = TRUE or postsim = FALSE",
          fields = list(argument = "postsim", requested_value = postsim)
        )
      }
      if (engine == "sparse") {
        if (!length(sparseIndex)) {
          .gemodelr_abort_validation(
            "Sparse runtime structures are unavailable",
            "estimateMemory", "loadData",
            "Call loadData(engine = 'sparse') before estimateMemory()",
            fields = list(requested_engine = engine,
                          loaded_engine = loadedEngine)
          )
        }
        state = sparse_make_state(sparse_state_data(sparseState))
        state$data[intersect(names(state$data), sparseSpec$post_fields)] = NULL
        idx = sparse_rebuild_columns(sparseIndex, closure, .closureSwaps)
        idx = sparse_select_simulation_index(idx, sparseSpec, state, postsim)
        return(.sparse_memory_preflight(
          .self, idx, state, memoryBudget, postsim, backend
        )$estimate)
      }
      list(
        engine = "legacy",
        har_input_bytes = as.numeric(object.size(data)),
        dense_fallback = TRUE,
        post_simulation_retained = isTRUE(postsim)
      )
    },
    retryPostsim = function(diagnostics = FALSE) {
      if (!is.logical(diagnostics) || length(diagnostics) != 1L ||
          is.na(diagnostics)) {
        .gemodelr_abort_validation(
          "diagnostics must be one non-missing logical value",
          "retryPostsim", "retryPostsim",
          "Call retryPostsim() with diagnostics = TRUE or FALSE",
          fields = list(argument = "diagnostics",
                        requested_value = diagnostics)
        )
      }
      .gemodelr_require_runtime(.self, "retryPostsim")
      if (!length(.postsimRecord)) {
        next_method = if (identical(loadedEngine, "sparse")) {
          "solveModel"
        } else {
          "loadData"
        }
        action = if (identical(loadedEngine, "sparse")) {
          "Run a sparse solve with postsim = TRUE; retry after a retryable postsimulation failure"
        } else {
          "Call loadData(engine = 'sparse') before requesting a retryable postsimulation solve"
        }
        .gemodelr_abort_validation(
          "No retryable post-simulation record is available",
          "retryPostsim", next_method, action,
          fields = list(required_method = next_method,
                        loaded_engine = loadedEngine)
        )
      }
      .retry_postsim_from_record(.self, diagnostics = diagnostics)
    },
    saveState = function(file) {
      if ({ .serialization_guard_old_options(); !is.character(file) } ||
          length(file) != 1L || is.na(file) || !nzchar(file)) {
        stop("file must be one non-empty path", call. = FALSE)
      }
      payload = .build_logical_state_payload(.self)
      .serialization_atomic_save_rds(payload, file)
      invisible(.self)
    },
    loadState = function(file) {
      if ({ .serialization_guard_old_options(); !is.character(file) } ||
          length(file) != 1L || is.na(file) || !nzchar(file) ||
          !file.exists(file) || !file_test("-f", file)) {
        stop("file must identify one existing logical-state payload",
             call. = FALSE)
      }
      size = file.info(file)$size
      if (is.na(size) || size < 1 ||
          size > .serialization_max_bytes()) {
        stop("Logical-state file is empty or exceeds the configured size limit",
             call. = FALSE)
      }
      saved = tryCatch(
        list(payload = readRDS(file), writer = infoRDS(file)),
        error = function(error) {
          .serialization_stop(sprintf(
            "RDS decoding failed: %s", conditionMessage(error)
          ))
        }
      )
      restored = .restore_logical_state_payload(saved$payload, saved$writer)
      .install_restored_logical_state(.self, restored)
    },
    generateSolution = function(subShocks){
      #browser()
      iNames = unlist(Map(function(i)
        i$equation, data$equationMatrixList))
      iNumbers = data$equationNumbers[iNames]
      jNames = unlist(Map(function(i)
        i$variable, data$equationMatrixList))
      jNumbers = data$variableNumbers[jNames]

      invisible(NULL)
      xValues = unlist(Map(
        function(i)
          i$expression,
        data$equationMatrixList
      ))

      names(xValues) = unlist(Map(
        function(i)
          i$variable,
        data$equationMatrixList
      ))

      #pctChanges = setdiff(names(xValues),changeVariables)
      #toChange = which(names(xValues) %in% relChangeVariables)

      #browser()

      #xValues[pctChanges] = xValues[pctChanges] * 0.01
      #xValues2[relChangeVariables] = xValues2[relChangeVariables] * 0.01

      invisible(NULL)

      #browser()

      coefficients = Matrix::sparseMatrix(
        i = iNumbers,
        j = jNumbers,
        x = xValues,
        dims = c(length(data$equations), length(data$variables)),
        dimnames = list(
          equations = data$equations,
          variables = data$variables
        )
      )


      bigMatrix = coefficients[, setdiff(colnames(coefficients), names(shocks)), drop = FALSE]
      smallMatrix = coefficients[, names(shocks), drop = FALSE]

      # ### Do backsolving first
      # bigMatrix2 = as(bigMatrix, 'TsparseMatrix')
      # tt=table(bigMatrix2@j)
      # removeJ=bigMatrix2@j[which(bigMatrix2@j %in% as.numeric(names(tt)[tt==1]))]
      # removeI=bigMatrix2@i[which(bigMatrix2@j %in% as.numeric(names(tt)[tt==1]))]
      #
      # keepI=setdiff(1:dim(bigMatrix)[1] ,removeI+1)
      # keepJ=setdiff(1:dim(bigMatrix)[1] ,removeJ+1)
      #
      # backSolveMatrixLeft = bigMatrix[removeI+1,keepJ, drop = FALSE]
      # backSolveMatrixRight = bigMatrix[removeI+1,removeJ+1, drop = FALSE]
      # bigMatrixReduced=bigMatrix[keepI,keepJ, drop = FALSE]

      exoVector=-smallMatrix %*% subShocks

      # exoVectorReduced = exoVector[keepI,,drop=FALSE]
      #
      # tictoc::tic()
      # solutionReduced = SparseM::solve(bigMatrixReduced,exoVectorReduced,sparse=T,tol=1e-40)
      # tictoc::toc()
      #
      # #browser()
      #
      # solutionExtra = SparseM::solve(backSolveMatrixRight,-backSolveMatrixLeft%*%solutionReduced,sparse=T,tol=1e-40)
      #
      # iterationSolution =c(solutionExtra,solutionReduced) [colnames(bigMatrix)]

      # Check the LU factorization even for a consistent or zero
      # right-hand side. Then check the residual in the original units.
      phase = "factorization"
      balancing = .balancing_record()
      iterationSolution = tryCatch({
        factor = Matrix::lu(bigMatrix)
        candidate = .pivot_checked_solution(bigMatrix, exoVector, factor,
                                            evidence = balancing)
        names(candidate) = colnames(bigMatrix)
        phase = "candidate-acceptance"
        .legacy_check_solution(bigMatrix, candidate, exoVector)
        lastDiagnostics$balancing <<- .balancing_result(balancing, TRUE)
        candidate
      }, error = function(error) {
        failure = .gemodelr_solve_condition(
          error, "legacy", lastDiagnostics$requested_backend,
          primary_class = "GEModelR_numerical_error",
          failure_phase = phase,
          accepted_numerical_state = FALSE,
          retryable_postsim = FALSE,
          remediation = list(
            action = "Check the closure for dependent constraints and review equation scaling"
          )
        )
        failure$diagnostic_evidence$balancing = .balancing_result(balancing, FALSE)
        stop(failure)
      })
      return(iterationSolution)
    },
    solveModel = function(iter = 3, steps = c(1,3),
                          engine = NULL,
                          postsim = TRUE, diagnostics = FALSE,
                          output = c("full", "compact"),
                          variables = NULL, dimensions = NULL,
                          backend = "Matrix",
                          reduction = c("auto", "off", "on"),
                          memory_budget = NULL) {
      requested_engine = if (is.null(engine)) loadedEngine else engine
      requested_backend = backend
      diagnostics_requested = isTRUE(diagnostics)
      solve_started = proc.time()[[3L]]
      lastDiagnostics <<- .gemodelr_diagnostics_envelope(
        engine = requested_engine,
        requested_backend = requested_backend
      )
      tryCatch({
      if (!is.null(engine)) {
        engine = .gemodelr_match_arg(
          engine, c("legacy", "sparse"), "solveModel", "engine",
          "Call solveModel() with engine = 'legacy' or engine = 'sparse'"
        )
      }
      .gemodelr_validate_solve_counts(iter, steps)
      .gemodelr_validate_solve_flags(postsim, diagnostics)
      .gemodelr_require_runtime(.self, "solveModel", engine)
      engine = loadedEngine
      if (engine == "legacy") {
        legacy_output = if (identical(output, c("full", "compact"))) {
          "full"
        } else {
          .gemodelr_match_arg(
            output, c("full", "compact"), "solveModel", "output",
            "Use output = 'full' or the sparse engine's compact output mode"
          )
        }
        if (!identical(legacy_output, "full") ||
            !is.null(variables) || !is.null(dimensions)) {
          argument = if (!identical(legacy_output, "full")) {
            "output"
          } else if (!is.null(variables)) {
            "variables"
          } else {
            "dimensions"
          }
          .gemodelr_abort_validation(
            paste(
              "The legacy engine supports only output = 'full' and",
              "does not support variable or dimension selectors"
            ),
            "solveModel", "solveModel",
            "Use engine = 'sparse' for compact output or selectors",
            fields = list(
              argument = argument,
              requested_output = legacy_output,
              variables = variables,
              dimensions = dimensions
            )
          )
        }
      }
      if (engine == "sparse") {
        return(sparse_solve_model(
          .self, iter = iter, steps = steps, postsim = postsim,
          diagnostics = diagnostics, output = output,
          variables = variables, dimensions = dimensions,
          backend = backend, reduction = reduction,
          memory_budget = memory_budget
        ))
      }
      lastDiagnostics <<- .gemodelr_diagnostics_envelope(
        engine = engine, requested_backend = requested_backend,
        implementation = "r"
      )

      if (!isTRUE(getOption("GEModelR.legacy.transaction.working"))) {
        old_transaction_option = getOption(
          "GEModelR.legacy.transaction.working"
        )
        options(GEModelR.legacy.transaction.working = TRUE)
        on.exit(options(
          GEModelR.legacy.transaction.working = old_transaction_option
        ), add = TRUE)
        tryCatch({
          working = .self$copy(shallow = FALSE)
          working$solveModel(
            iter = iter,
            steps = steps,
            engine = "legacy",
            postsim = postsim,
            diagnostics = diagnostics,
            output = output,
            variables = variables,
            dimensions = dimensions,
            backend = backend,
            reduction = reduction,
            memory_budget = memory_budget
          )
          .commit_legacy_state(
            .self, working, diagnostics = diagnostics
          )
        }, error = function(error) {
          prior = lastDiagnostics
          failure = .transaction_failure_diagnostics(
            "legacy", error
          )
          cleanup = prior$cleanup_status
          if (is.null(cleanup)) cleanup = failure$cleanup_status
          details = if (diagnostics_requested) {
            .gemodelr_diagnostics_details(prior)
          } else list()
          if (diagnostics_requested && is.list(error$diagnostic_evidence)) {
            details[names(error$diagnostic_evidence)] =
              error$diagnostic_evidence
          }
          lastDiagnostics <<- .gemodelr_diagnostics_envelope(
            engine = failure$engine,
            requested_backend = failure$requested_backend,
            implementation = prior$implementation,
            status = failure$status,
            condition_class = failure$condition_class,
            accepted_numerical_state = failure$accepted_numerical_state,
            retryable_postsim = failure$retryable_postsim,
            failure_phase = failure$failure_phase,
            failure_reason = failure$failure_reason,
            cleanup_status = cleanup,
            details = details
          )
          stop(error)
        })
        return(invisible(NULL))
      }

      .transaction_fault("compilation")
      data <<- data[setdiff(names(data), sparseSpec$post_fields)]

      shocks <<- legacy_resolve_shocks(.self)

      #browser()

      # shocks for change variables are not compounded
      #subShocks = shocks/iter

      # # list of relevant change variables in shocks
      # pctChangeShocks = setdiff(names(subShocks), changeVariables)
      #
      # # shocks need to be split for each subinterval
      # subShocks[pctChangeShocks] = (exp(log(1+shocks[pctChangeShocks]/100)/iter)-1)*100


      #names(subShocks)=names(shocks)

      accepted_simulation = isTRUE(sparseState$.accepted_simulation)
      if (accepted_simulation) {
        .check_tablo_assertions(sparseSpec$assertions, data, phase = "initial")
      }
      solution <<- as.numeric(c())

      iterationSolution = list()

      appliedShocks = shocks
      appliedShocks[] = 0
      ordinaryShocks = names(shocks) %in% changeVariables

      extrapolate = length(steps) > 1L
      weights = .tablo_euler_weights(steps)
      coefficient_names = .tablo_updated_coefficients(sparseSpec)
      extrapolate_coefficients = extrapolate && length(coefficient_names) > 0L

      # Go through each iteration (subinterval)
      for (it in 1:iter) {
        message(sprintf('Iteration %s/%s', it, iter))

        remainingShocks = .remaining_shock_changes(
          shocks, appliedShocks, ordinaryShocks
        )
        subShocks = remainingShocks/(iter-it+1)

        appliedShocks = .accumulate_shock_changes(
          appliedShocks, subShocks, ordinaryShocks
        )

        # Within each iteration (subinterval) do steps

        # Save the state of the model
        originalData = data

        stepSolution = list()
        coefficient_result = NULL

        for(step in 1:length(steps)){

          message(sprintf('Step set %s/%s', step,length(steps)))

          # In each step set start from the original state of data
          data <<- originalData

          # Except for change variables...
          # stepShocks = subShocks/steps[step]

          # .... step shocks are compunded
          #stepShocks[pctChangeShocks] =  (exp(log(1+subShocks[pctChangeShocks]/100)/steps[step])-1)*100

          subStepSolution=list()

          appliedSubShocks = subShocks
          appliedSubShocks[] = 0


          for(currentStep in 1:steps[step]){

            remainingSubShocks = .remaining_shock_changes(
              subShocks, appliedSubShocks, ordinaryShocks
            )

            stepShocks = remainingSubShocks/(steps[step]-currentStep+1)

            appliedSubShocks = .accumulate_shock_changes(
              appliedSubShocks, stepShocks, ordinaryShocks
            )


            if (accepted_simulation || it != 1L || currentStep != 1L) {
              data <<- generateUpdates(data, phase = "formula")
            }
            data <<- equationCoefficientGenerator(data)
            message(sprintf('Step %s/%s', currentStep,steps[step]))
            #browser()
            # Solve the model for this shock
            .transaction_fault("factorization")
            subStepSolution[[currentStep]] = generateSolution(stepShocks)
            data$equationMatrixList <<- NULL
            .transaction_fault("convergence")
            .transaction_fault("finiteness")
            if (any(!is.finite(subStepSolution[[currentStep]]))) {
              stop(
                "Legacy solve produced a non-finite candidate solution",
                call. = FALSE
              )
            }
            .transaction_fault("residual")

            # Update the variables
            data <<- legacy_apply_labeled_values(
              data, subStepSolution[[currentStep]]
            )

            # Update the shocked variables
            data <<- legacy_apply_labeled_values(data, stepShocks)

            # Update the data
            .transaction_fault("simulation-update")
            data <<- generateUpdates(data, phase = "update")
            .tablo_check_coefficient_bounds(data, sparseSpec$updated_coefficient_bounds,
                                            "UPDATE")

          }
          #browser()


          subStepMatrix = do.call(cbind, lapply(
            subStepSolution, as.numeric
          ))
          row_names = rownames(subStepSolution[[1]])
          if (is.null(row_names)) row_names = names(subStepSolution[[1]])
          if (!is.null(row_names)) rownames(subStepMatrix) = row_names
          stepSolution[[step]] = rowSums(subStepMatrix)

          solutionPctChangeVariables = setdiff(names(stepSolution[[step]]), changeVariables)

          stepSolution[[step]][solutionPctChangeVariables] =
            sparse_compound_rows(subStepMatrix)[solutionPctChangeVariables]
          if (any(!is.finite(stepSolution[[step]]))) {
            stop(
              "Legacy solver produced a non-finite accumulated step solution",
              call. = FALSE
            )
          }
          if (extrapolate_coefficients) {
            coefficient_result = .tablo_add_euler_coefficients(
              coefficient_result, data[coefficient_names], weights[[step]]
            )
          }
        }

        iterationSolution[[it]] = sparse_extrapolate_steps(stepSolution, steps)
        if (extrapolate) {
          data <<- legacy_apply_labeled_values(originalData, iterationSolution[[it]])
          data <<- legacy_apply_labeled_values(
            data, setNames(subShocks[names(shocks)], names(shocks))
          )
          .transaction_fault("simulation-update")
          if (extrapolate_coefficients) {
            data[coefficient_names] <<- .tablo_finish_euler_coefficients(
              coefficient_result, originalData[coefficient_names]
            )
            .tablo_check_coefficient_bounds(data, sparseSpec$updated_coefficient_bounds,
                                            "extrapolation")
          }
        }
      }

      #browser()

      if(length(iterationSolution)==1){
        solution <<- iterationSolution[[1]]
      } else {
        iterationMatrix = do.call(cbind, lapply(
          iterationSolution, as.numeric
        ))
        row_names = rownames(iterationSolution[[1]])
        if (is.null(row_names)) row_names = names(iterationSolution[[1]])
        if (!is.null(row_names)) rownames(iterationMatrix) = row_names
        solution <<- rowSums(iterationMatrix)
        solutionPctChangeVariables = setdiff(names(solution), changeVariables)
        solution[solutionPctChangeVariables] <<-
          sparse_compound_rows(iterationMatrix)[solutionPctChangeVariables]
      }

      if (any(!is.finite(solution))) {
        stop(
          "Legacy accumulated solution is non-finite; model state was not committed",
          call. = FALSE
        )
      }

      #solution[solutionPctChangeVariables]<<- (exp(rowSums(log(1+do.call(cbind,iterationSolution)[solutionPctChangeVariables,, drop = FALSE]/100)))-1)*100

      invisible(NULL)
      data <<- legacy_apply_labeled_values(data, solution)
      invisible(NULL)

      invisible(NULL)
      data <<- legacy_apply_labeled_values(data, shocks)
      data <<- generateUpdates(data, phase = "formula")
      if (postsim) data <<- generateUpdates(data, phase = "postsim")

      legacy_details = if (diagnostics_requested) {
        elapsed = proc.time()[[3L]] - solve_started
        peak = sparse_gc_bytes()
        list(
          balancing = lastDiagnostics$balancing,
          true_residual_history = list(),
          residual_evidence = list(
            available = FALSE,
            reason = "The legacy engine does not record true residuals"
          ),
          elapsed_seconds = elapsed,
          phase_allocations = list(legacy_peak_gc_bytes = peak),
          capability_evidence = list(
            requested_backend = requested_backend,
            implementation = "r",
            available = TRUE,
            capability = "legacy R solver"
          ),
          estimated_memory = list(
            available = FALSE,
            reason = "The legacy engine has no sparse memory preflight"
          ),
          peak_gc_bytes = peak
        )
      } else list()
      lastDiagnostics <<- .gemodelr_diagnostics_envelope(
        engine = "legacy", requested_backend = requested_backend,
        implementation = "r", status = "succeeded",
        accepted_numerical_state = TRUE,
        retryable_postsim = FALSE,
        cleanup_status = list(
          status = "complete", scope = "solve",
          resources = "legacy working model"
        ),
        details = legacy_details
      )
      invisible(NULL)
      }, error = function(error) {
        error = .gemodelr_solve_condition(
          error, requested_engine, requested_backend
        )
        prior = lastDiagnostics
        status = .gemodelr_diagnostics_status(class(error)[[1L]])
        failure_engine = prior$engine
        if (is.null(failure_engine)) failure_engine = requested_engine
        failure_backend = error$requested_backend
        if (is.null(failure_backend)) failure_backend = prior$requested_backend
        if (is.null(failure_backend)) failure_backend = requested_backend
        accepted = isTRUE(error$accepted_numerical_state)
        retryable = isTRUE(error$retryable_postsim)
        cleanup = prior$cleanup_status
        if (is.null(cleanup)) cleanup = list(status = "not-run")
        details = if (diagnostics_requested) {
          .gemodelr_diagnostics_details(prior)
        } else list()
        if (diagnostics_requested) {
          if (is.list(error$diagnostic_evidence)) {
            details[names(error$diagnostic_evidence)] =
              error$diagnostic_evidence
          }
          if (is.null(details$true_residual_history)) {
            details$true_residual_history = list()
          }
          if (is.null(details$elapsed_seconds)) {
            details$elapsed_seconds = proc.time()[[3L]] - solve_started
          }
          if (is.null(details$phase_allocations)) {
            details$phase_allocations = list()
          }
          if (is.null(details$phase_seconds)) {
            details$phase_seconds = list()
          }
          if (is.null(details$capability_evidence)) {
            details$capability_evidence = list(
              requested_backend = failure_backend,
              available = !identical(status, "capability_failed"),
              phase = if (identical(status, "capability_failed")) {
                "preflight"
              } else "not-dispatched"
            )
          }
          if (is.null(details$estimated_memory)) {
            details$estimated_memory = list(
              available = FALSE,
              reason = "Memory preflight did not produce an estimate"
            )
          }
          if (is.null(details$peak_gc_bytes)) {
            details$peak_gc_bytes = sparse_gc_bytes()
          }
        }
        lastDiagnostics <<- .gemodelr_diagnostics_envelope(
          engine = failure_engine,
          requested_backend = failure_backend,
          implementation = prior$implementation,
          status = status,
          condition_class = class(error)[[1L]],
          accepted_numerical_state = accepted,
          retryable_postsim = retryable,
          failure_phase = error$failure_phase,
          failure_reason = conditionMessage(error),
          cleanup_status = cleanup,
          details = details
        )
        stop(error)
      })
    }
  )
)
