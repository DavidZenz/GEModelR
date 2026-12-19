#!/usr/bin/env Rscript
# The v1 migration digest is frozen. This independent inventory covers the
# current implementation, including the serializer and installed native code.
sourceReviewTool = function(root, name) {
  path = file.path(root, name)
  if (!file.exists(path) || nzchar(Sys.readlink(path)) ||
      !identical(normalizePath(path, winslash = "/", mustWork = TRUE),
                 file.path(normalizePath(root, winslash = "/", mustWork = TRUE), name))) {
    stop("Missing review tool")
  }
  tool = new.env(parent = globalenv())
  sys.source(path, envir = tool)
  tool
}

sourceReviewFiles = function(root) {
  # Do not follow links while walking a source tree.
  walk = function(dir) {
    path = file.path(root, dir)
    if (!dir.exists(path) || nzchar(Sys.readlink(path))) stop("Invalid directory ", dir)
    files = list.files(path, all.files = TRUE, no.. = TRUE)
    rel = file.path(dir, files)
    full = file.path(root, rel)
    if (any(nzchar(Sys.readlink(full)))) stop("Linked source under ", dir)
    nested = dir.exists(full)
    c(rel[!nested], unlist(lapply(rel[nested], walk), use.names = FALSE))
  }
  native = function(dir) {
    paths = walk(dir)
    paths[!grepl("[.](o|so|dll|dylib|a)$|/symbols[.]rds$", paths)]
  }
  files = c("DESCRIPTION", "NAMESPACE", walk("R"), native("src"),
            native("inst/cpp"), walk("inst/compatibility"), "inst/examples/three-region.R",
            walk("tests/testthat/fixtures"), walk("inst/migration"),
            "inst/tools/refresh_phase02_baselines.R", "tools/source_review.R",
            "tools/check_serialization_bugfix.R", "tools/check_identity_migration.R",
            "tools/check_workflow_identity_policy.R",
            "tools/check_release_gates.R", "tools/provenance_inventory.R",
            "docs/release/public-source.json", "docs/release/IDENTITY-CHANGES.csv",
            "tools/release/propose-provenance.R",
            "docs/provenance/EXPECTED-KEYS.csv", "docs/provenance/PROVENANCE.csv",
            "docs/provenance/INVENTORY-REVIEW.csv", "docs/provenance/ATTRIBUTION.md",
            "docs/provenance/RECONCILIATION.md", "docs/provenance/RIGHTS.md",
            "docs/provenance/REVIEW-BASE.dcf", "docs/provenance/ADDITION-REVIEW.csv",
            "vignettes/gtap-quota.Rmd", "vignettes/gtap-scenarios.Rmd",
            "tests/testthat/test-provenance-inventory.R", "tests/testthat/test-release-gates.R",
            file.path("tests/testthat", c("helper-compatibility.R",
              "helper-three-region.R", "helper-numerical-baseline.R",
              "helper-transactional-state.R", "helper-serialization.R")))
  required = c("R/GEModel.R", "R/sparseSolver.R", "R/modelSerialization.R",
                "R/sparseNumerics.R", "src/sparse-lu.cpp")
  if (!all(required %in% files) || anyDuplicated(files)) stop("Incomplete source scope")
  sort(files, method = "radix")
}

sourceReviewManifest = function(root) {
  root = normalizePath(root, winslash = "/", mustWork = TRUE)
  tool = sourceReviewTool(root, "inst/tools/refresh_phase02_baselines.R")
  files = sourceReviewFiles(root)
  paths = file.path(root, files)
  if (any(nzchar(Sys.readlink(paths))) ||
      !identical(normalizePath(paths, winslash = "/", mustWork = TRUE), paths) ||
      any(!utils::file_test("-f", paths))) stop("Invalid manifest path")
  data.frame(schema = "gemodelr-source-v2", path = files,
             sha256 = vapply(paths, tool$phase02_original_sha256_file, "", USE.NAMES = FALSE),
             stringsAsFactors = FALSE)
}

sourceReviewCompare = function(root, expected) {
  actual = sourceReviewManifest(root)
  if (!identical(actual, expected)) stop("SOURCE_MANIFEST_MISMATCH", call. = FALSE)
  invisible(TRUE)
}

sourceReviewStatus = function(root) {
  # The packet generator never writes approvals. Each record must be
  # independently reviewed and committed alongside the approved inventory.
  paths = file.path(root, "docs/release", c("SOURCE-MANIFEST.csv",
    "SOURCE-REVIEW.dcf", "SERIALIZATION-REVIEW.dcf"))
  if (!any(file.exists(paths))) return("SOURCE_REVIEW_PENDING")
  if (any(!file.exists(paths)) || any(nzchar(Sys.readlink(paths))) ||
      any(dir.exists(paths))) return("SOURCE_REVIEW_INVALID")
  baseline = sourceReviewTool(root, "inst/tools/refresh_phase02_baselines.R")
  hash = baseline$phase02_original_sha256_file
  manifest = utils::read.csv(paths[1], colClasses = "character", stringsAsFactors = FALSE,
                      check.names = FALSE, na.strings = character())
  sourceReviewCompare(root, manifest)
  expected = c(hash(paths[1]), hash(file.path(root, "R/modelSerialization.R")))
  provenance = sourceReviewTool(root, "tools/provenance_inventory.R")
  schemas = c("gemodelr-source-review-v2", "gemodelr-serialization-review-v2")
  for (i in seq_along(expected)) {
    record = read.dcf(paths[i + 1L], all = TRUE)
    if (nrow(record) != 1L || !identical(names(record),
        c("Schema", "SHA256", "Reviewer", "Date", "State")) ||
        any(lengths(record) != 1L) || anyNA(record) ||
        !all(vapply(record, is.character, logical(1))) ||
        record$Schema != schemas[i] || record$SHA256 != expected[i] ||
        !nzchar(trimws(record$Reviewer)) ||
        !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", record$Date) ||
        is.na(as.Date(record$Date, "%Y-%m-%d")) ||
        as.Date(record$Date) > Sys.Date()) return("SOURCE_REVIEW_INVALID")
    if (record$State == "pending") return("SOURCE_REVIEW_PENDING")
    if (record$State != "approved" || provenance$provenance_missing(record$Reviewer)) {
      return("SOURCE_REVIEW_INVALID")
    }
  }
  "reviewed"
}

sourceReviewVerify = function(root) {
  status = sourceReviewStatus(root)
  if (status != "reviewed") return(status)
  identity = sourceReviewTool(root, "tools/check_identity_migration.R")
  identity$identity_check_occurrences(root = root)
  serializer = sourceReviewTool(root, "tools/check_serialization_bugfix.R")
  current = serializer$serialization_bugfix_read_raw(
    file.path(root, "R/modelSerialization.R"), "current serializer")
  predecessor = file.path(root, "tests/testthat/fixtures/serialization",
                          paste0("tablo", "ToR-schema1-lineage.rds"))
  check = serializer$serialization_bugfix_run_candidate(root, current, predecessor)
  if (!isTRUE(check$rejected) || !isTRUE(check$unchanged) ||
      !isTRUE(check$predecessor_loaded)) stop("CURRENT_SERIALIZER_FAILED")
  baseline = sourceReviewTool(root, "inst/tools/refresh_phase02_baselines.R")
  baseline$phase02_check_original_artifacts(root = root)
  "reviewed"
}

if (sys.nframe() == 0L) {
  args = commandArgs(TRUE)
  if (identical(args, "--verify")) {
    status = sourceReviewVerify(getwd())
    cat(status, "\n")
    quit(status = as.integer(status != "reviewed"))
  }
  if (length(args) != 2L || args[1] != "--propose") {
    stop("Use --verify or --propose NEW_PRIVATE_CSV")
  }
  destination = file.path(normalizePath(dirname(args[2]), mustWork = TRUE),
                          basename(args[2]))
  if (startsWith(destination, paste0(normalizePath(getwd()), "/")) ||
      file.exists(destination) || !is.na(Sys.readlink(destination)) &&
      nzchar(Sys.readlink(destination))) stop("Use a new private destination outside the source")
  write.csv(sourceReviewManifest(getwd()), destination, row.names = FALSE)
}
