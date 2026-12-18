provenance_script_path <- function() {
  candidates <- c(
    file.path("tools", "provenance_inventory.R"),
    file.path("..", "..", "tools", "provenance_inventory.R"),
    file.path("..", "..", "..", "tools", "provenance_inventory.R")
  )
  hit <- candidates[file.exists(candidates)]
  if (!length(hit)) stop("Could not locate tools/provenance_inventory.R")
  normalizePath(hit[[1L]], mustWork = TRUE)
}

provenanceToolAvailable = any(file.exists(c(
  file.path("tools", "provenance_inventory.R"),
  file.path("..", "..", "tools", "provenance_inventory.R"),
  file.path("..", "..", "..", "tools", "provenance_inventory.R")
)))
if (!provenanceToolAvailable) {
  test_that = function(desc, code) {
    testthat::test_that(desc, testthat::skip(
      "provenance tooling is excluded from the built package"
    ))
  }
}

provenance_load_tool <- function() {
  environment <- new.env(parent = baseenv())
  sys.source(provenance_script_path(), envir = environment)
  environment
}

provenance_fixture <- function() {
  root <- tempfile("GEModelR-provenance-")
  dir.create(file.path(root, "R"), recursive = TRUE)
  dir.create(file.path(root, "src"), recursive = TRUE)
  dir.create(file.path(root, "tests", "hidden"), recursive = TRUE)
  writeLines(c(
    "alpha <- function(x) {",
    "  nested <- function(y) y + 1",
    "  nested(x)",
    "}",
    "beta = function(value = \"{not code}\") value",
    "GEModel <- methods::setRefClass(",
    "  \"GEModel\",",
    "  methods = list(",
    "    loadTablo = function(path) path,",
    "    solveModel = function() { TRUE }",
    "  )",
    ")"
  ), file.path(root, "R", "model.R"))
  writeLines("ignored <- function() FALSE",
             file.path(root, "tests", "hidden", "ignored.R"))
  writeLines(c(
    "// [[Rcpp::export]]",
    "int add_one(int value) { return value + 1; }",
    "int declaration_only(int value);",
    "static inline int helper(const int value) { return value; }",
    "template <typename T>",
    "T scale_value(T value) {",
    "  return value * 2;",
    "}",
    "#define GENERATED_MACRO(value) ((value) + 1)",
    "void controls(bool ready) {",
    "  if (ready) { return; }",
    "  auto lambda = [](int x) { return x; };",
    "}"
  ), file.path(root, "src", "kernel.cpp"))
  writeLines(c("#pragma once", "int header_declaration(int value);"),
             file.path(root, "src", "empty.hpp"))
  writeLines("# generated fixture", file.path(root, "R", "RcppExports.R"))
  writeLines("// generated fixture", file.path(root, "src", "RcppExports.cpp"))
  root
}

provenance_keys <- function(frame) paste(frame$path, frame$symbol, sep = "::")

provenance_native_fixture_rows <- function(tool, lines, line_ending = "\n") {
  path <- tempfile(fileext = ".cpp")
  on.exit(unlink(path), add = TRUE)
  text <- paste(lines, collapse = line_ending)
  connection <- file(path, open = "wb")
  writeBin(charToRaw(enc2utf8(text)), connection)
  close(connection)
  tool$provenance_native_rows(path, "src/fixture.cpp")
}

provenance_reviewed_ledger <- function(tool, inventory) {
  ledger <- tool$provenance_build_ledger(inventory)
  ledger$classification <- "new-independent"
  ledger$contributors = "Fixture Author"
  ledger$copyright_holder <- "Fixture Author"
  ledger$license_basis <- "fixture-license"
  ledger$evidence <- "fixture review"
  ledger$reviewer <- "Fixture Reviewer"
  ledger$review_date <- "2026-08-25"
  ledger$status <- "reviewed-provisional"
  ledger$classification[ledger$symbol == "@generated"] = "generated"
  ledger$status[ledger$symbol == "@generated"] = "reviewed-generated"
  ledger
}
provenance_repository_path <- function(...) {
  file.path(dirname(dirname(provenance_script_path())), ...)
}

provenance_parse_hash_review <- function(path) {
  if (!file.exists(path)) stop("HASH_REVIEW_MISSING", call. = FALSE)
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  header <- function(name) {
    prefix <- paste0(name, ": ")
    hit <- lines[startsWith(lines, prefix)]
    if (length(hit) != 1L) stop("HASH_REVIEW_HEADER_INVALID", call. = FALSE)
    sub(prefix, "", hit[[1L]], fixed = TRUE)
  }
  record_lines <- lines[startsWith(lines, "- key=")]
  expected_fields <- c(
    "key", "old_hash", "proposed_hash", "current_source_identity",
    "current_source_lines", "current_first_local_commit",
    "proposed_classification", "proposed_contributors",
    "proposed_copyright_holder", "proposed_license_basis",
    "proposed_evidence", "proposed_status", "disposition"
  )
  records <- lapply(record_lines, function(line) {
    pieces <- strsplit(sub("^- ", "", line), " | ", fixed = TRUE)[[1L]]
    fields <- sub("=.*$", "", pieces)
    if (!identical(fields, expected_fields)) {
      stop("HASH_REVIEW_RECORD_SCHEMA_INVALID", call. = FALSE)
    }
    values <- sub("^[^=]*=", "", pieces)
    stats::setNames(values, fields)
  })
  rows <- if (length(records)) {
    as.data.frame(do.call(rbind, records), stringsAsFactors = FALSE)
  } else {
    as.data.frame(stats::setNames(
      rep(list(character()), length(expected_fields)), expected_fields
    ), stringsAsFactors = FALSE)
  }
  names <- c(
    "Native-Hash-Schema-Version", "Previous-Schema", "Changed-Row-Count",
    "Stable-Key-Count", "Native-Row-Count", "Canonical-Provenance-MD5",
    "Canonical-Attribution-MD5", "Reviewer", "Review-Date-UTC", "Status"
  )
  list(
    headers = stats::setNames(vapply(names, header, character(1)), c(
      "schema", "previous_schema", "changed_rows", "stable_keys",
      "native_rows", "provenance_md5", "attribution_md5", "reviewer",
      "review_date", "status"
    )),
    rows = rows
  )
}


test_that("empty source roots fail closed with an exact reason", {
  tool <- provenance_load_tool()
  root <- tempfile("GEModelR-empty-provenance-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  expect_error(
    tool$provenance_collect_sources(root, include_git = FALSE),
    "PROVENANCE_SOURCE_EMPTY",
    fixed = TRUE
  )
})

test_that("R, reference-class, and native definitions have stable keys", {
  tool <- provenance_load_tool()
  root <- provenance_fixture()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  inventory <- tool$provenance_collect_sources(root, include_git = FALSE)
  expect_identical(provenance_keys(inventory), sort(provenance_keys(inventory)))
  expect_setequal(provenance_keys(inventory), c(
    "R/model.R::alpha",
    "R/model.R::beta",
    "R/model.R::GEModel$loadTablo",
    "R/model.R::GEModel$solveModel",
    "R/RcppExports.R::@generated",
    "src/empty.hpp::@file",
    "src/kernel.cpp::add_one",
    "src/kernel.cpp::controls",
    "src/kernel.cpp::helper",
    "src/kernel.cpp::scale_value",
    "src/RcppExports.cpp::@generated"
  ))
  expect_false(any(grepl("nested|declaration_only|lambda|GENERATED_MACRO",
                         provenance_keys(inventory))))
  alpha_range <- inventory[inventory[["symbol"]] == "alpha",
                           c("line_start", "line_end"), drop = FALSE]
  beta_range <- inventory[inventory[["symbol"]] == "beta",
                          c("line_start", "line_end"), drop = FALSE]
  method_range <- inventory[inventory[["symbol"]] ==
                            paste0("GEModel", intToUtf8(36L), "loadTablo"),
                            c("line_start", "line_end"), drop = FALSE]
  expect_identical(as.integer(alpha_range[1L, ]), c(1L, 4L))
  expect_identical(as.integer(beta_range[1L, ]), c(5L, 5L))
  expect_identical(as.integer(method_range[1L, ]), c(9L, 9L))
  expect_true(all(inventory$line_start >= 1L))
  expect_true(all(inventory$line_end >= inventory$line_start))
  expect_true(all(nzchar(inventory$expression_hash)))

  generated <- inventory[inventory$symbol == "@generated", , drop = FALSE]
  expect_equal(nrow(generated), 2L)
  expect_identical(generated$generated_from,
                   rep("src/kernel.cpp::add_one", 2L))
})

test_that("normalized expression hashes ignore comments and layout", {
  tool <- provenance_load_tool()
  first <- provenance_fixture()
  second <- provenance_fixture()
  on.exit(unlink(c(first, second), recursive = TRUE), add = TRUE)

  writeLines(c(
    "alpha = function ( x ) { # layout-only change",
    "nested = function ( y ) y + 1",
    "nested( x )",
    "}",
    "beta <- function(value = \"{not code}\") value",
    "GEModel <- methods::setRefClass(\"GEModel\", methods=list(",
    "loadTablo=function(path) path, solveModel=function(){TRUE}))"
  ), file.path(second, "R", "model.R"))
  writeLines(c(
    "// [[Rcpp::export]]",
    "int add_one ( int value ) { /* same expression */ return value + 1; }",
    "int declaration_only(int value);",
    "static inline int helper(const int value){return value;}",
    "template<typename T> T scale_value(T value){return value*2;}",
    "#define GENERATED_MACRO(value) ((value) + 1)",
    "void controls(bool ready){if(ready){return;} auto lambda=[](int x){return x;};}"
  ), file.path(second, "src", "kernel.cpp"))

  one <- tool$provenance_collect_sources(first, include_git = FALSE)
  two <- tool$provenance_collect_sources(second, include_git = FALSE)
  matched <- merge(one, two, by = c("path", "symbol"), suffixes = c(".one", ".two"))
  expect_identical(matched$expression_hash.one, matched$expression_hash.two)
})

test_that("native hashes preserve behavior-relevant tokens", {
  tool <- provenance_load_tool()
  hash <- function(lines) {
    rows <- provenance_native_fixture_rows(tool, lines)
    expect_equal(nrow(rows), 1L)
    rows$expression_hash[[1L]]
  }
  base <- c(
    "const char *policy(int value) {",
    "#define MODE 1",
    "#if MODE == 1",
    "  const char marker = 'a';",
    "  return value == 1 ? \"allow\" : \"deny\";",
    "#endif",
    "}"
  )
  variants <- list(
    string_literal = sub("allow", "permit", base, fixed = TRUE),
    character_literal = sub("'a'", "'b'", base, fixed = TRUE),
    numeric_token = sub("value == 1", "value == 2", base, fixed = TRUE),
    define_value = sub("#define MODE 1", "#define MODE 2", base, fixed = TRUE),
    if_condition = sub("#if MODE == 1", "#if MODE == 2", base, fixed = TRUE)
  )
  base_hash <- hash(base)
  variant_hashes <- vapply(variants, hash, character(1))
  expect_true(all(variant_hashes != base_hash))
  expect_equal(length(unique(variant_hashes)), length(variant_hashes))
})

test_that("native normalization ignores comments line endings and safe layout", {
  tool <- provenance_load_tool()
  slash <- intToUtf8(92L)
  quote <- intToUtf8(34L)
  literal <- paste0(
    quote, "allow", slash, quote, "quoted", slash, slash,
    "path//literal", quote
  )
  compact <- c(
    "const char *policy(int value){",
    paste0("return value==1?", literal, ":\"deny/*literal*/\";"),
    "}"
  )
  formatted <- c(
    "const char * policy ( int value ) { // layout only",
    paste0("  return value == 1 ? ", literal, " :"),
    "    \"deny/*literal*/\"; /* trailing comment */",
    "}"
  )
  compact_hash <- provenance_native_fixture_rows(tool, compact)$expression_hash
  formatted_hash <- provenance_native_fixture_rows(tool, formatted)$expression_hash
  crlf_hash <- provenance_native_fixture_rows(
    tool, formatted, line_ending = "\r\n"
  )$expression_hash

  expect_identical(formatted_hash, compact_hash)
  expect_identical(crlf_hash, formatted_hash)
  normalized <- tool$provenance_normalize_native(paste(formatted, collapse = "\n"))
  expect_match(normalized, literal, fixed = TRUE)
  expect_match(normalized, "deny/*literal*/", fixed = TRUE)
  expect_match(normalized, "return value", fixed = TRUE)
  separated <- tool$provenance_normalize_native(
    "const char *value = L \"wide\";"
  )
  expect_match(separated, "L \"wide\"", fixed = TRUE)
})

test_that("structural discovery stays independent from native hash semantics", {
  tool <- provenance_load_tool()
  first <- c(
    "const char *policy() { return \"allow\"; }",
    "int amount() { return 1; }"
  )
  second <- c(
    "const char *policy() { return \"deny!\"; }",
    "int amount() { return 2; }"
  )
  one <- provenance_native_fixture_rows(tool, first)
  two <- provenance_native_fixture_rows(tool, second)

  expect_identical(one[c("path", "symbol", "line_start", "line_end")],
                   two[c("path", "symbol", "line_start", "line_end")])
  expect_false(identical(one$expression_hash, two$expression_hash))
})

test_that("the independent expected-key oracle catches drift in both directions", {
  tool <- provenance_load_tool()
  root <- provenance_fixture()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  inventory <- tool$provenance_collect_sources(root, include_git = FALSE)
  expected <- inventory[c("path", "symbol")]

  expect_true(tool$provenance_validate_keys(inventory, expected))
  expect_error(
    tool$provenance_validate_keys(inventory[-1L, ], expected),
    "PROVENANCE_KEY_MISMATCH.*missing=1"
  )
  expect_error(
    tool$provenance_validate_keys(inventory, expected[-1L, ]),
    "PROVENANCE_KEY_MISMATCH.*extra=1"
  )
  rekeyed <- expected
  rekeyed$symbol[[1L]] <- paste0(rekeyed$symbol[[1L]], "_renamed")
  expect_error(
    tool$provenance_validate_keys(inventory, rekeyed),
    "PROVENANCE_KEY_MISMATCH.*rekeyed=TRUE"
  )
  duplicated <- rbind(expected, expected[1L, , drop = FALSE])
  expect_error(
    tool$provenance_validate_keys(inventory, duplicated),
    "PROVENANCE_DUPLICATE_KEY"
  )
})

test_that("regeneration preserves review evidence and flags changed hashes", {
  tool <- provenance_load_tool()
  root <- provenance_fixture()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  inventory <- tool$provenance_collect_sources(root, include_git = FALSE)
  inventory = inventory[order(inventory$symbol != "alpha"), ]
  existing <- tool$provenance_build_ledger(inventory)
  existing$classification <- "new-independent"
  existing$copyright_holder <- "Fixture Author"
  existing$license_basis <- "fixture-license"
  existing$evidence <- "reviewed fixture evidence"
  existing$reviewer <- "Fixture Reviewer"
  existing$review_date <- "2026-08-25"
  existing$status <- "reviewed-provisional"
  existing$notes[existing$symbol != "@generated"] <- "review-owned note"

  changed <- inventory
  changed$expression_hash[[1L]] <- paste0("changed-", changed$expression_hash[[1L]])
  regenerated <- tool$provenance_build_ledger(changed, existing)
  expect_identical(regenerated[-1L, ], existing[-1L, ])
  expect_identical(regenerated$reviewer[[1L]], "")
  expect_identical(regenerated$review_date[[1L]], "")
  expect_identical(regenerated$classification, existing$classification)
  expect_match(regenerated$evidence[[1L]], existing$expression_hash[[1L]], fixed = TRUE)
  expect_false(identical(regenerated$notes[[1L]], existing$notes[[1L]]))
  expect_identical(regenerated$status[[1L]], "hash-changed-review-required")
  expect_true(all(regenerated$status[-1L] == "reviewed-provisional"))

  existing$classification[1] = "inherited-identical"
  existing$upstream_commit[1] = "earlier"
  existing$first_local_commit[1] = "reviewed-trace"
  migrated = tool$provenance_build_ledger(changed, existing)
  expect_identical(migrated$classification[1], "inherited-modified")
  expect_identical(migrated$upstream_commit[1], "earlier")
  expect_identical(migrated$first_local_commit[1], "reviewed-trace")
  expect_identical(migrated$license_basis[1], "")
  expect_identical(migrated$copyright_holder[1], "")
  expect_error(tool$provenance_validate_review_fields(migrated), "PROVENANCE_ROW_BLOCKING")
  expect_error(tool$provenance_build_ledger(changed, rbind(existing, existing[1, ])),
               "PROVENANCE_DUPLICATE_KEY")
})


test_that("check mode validates without rewriting the independent oracle", {
  tool <- provenance_load_tool()
  root <- provenance_fixture()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  # Use the real raw-file checker on an isolated source fixture.
  for (dir in c("inst/cpp", "inst/compatibility", "inst/migration", "inst/tools",
                "tests/testthat/fixtures", "tools", "docs/release")) {
    dir.create(file.path(root, dir), recursive = TRUE)
  }
  for (name in c("tools/source_review.R", "tools/provenance_inventory.R",
                 "inst/tools/refresh_phase02_baselines.R")) {
    expect_true(file.copy(provenance_repository_path(name), file.path(root, name)))
  }
  sourceTool = new.env(parent = baseenv())
  sys.source(file.path(root, "tools/source_review.R"), envir = sourceTool)
  for (name in c("R/GEModel.R", "R/sparseSolver.R", "R/modelSerialization.R",
                 "R/sparseNumerics.R", "src/sparse-lu.cpp")) {
    writeLines("# fixture", file.path(root, name))
  }
  for (file in file.path(root, sourceTool$sourceReviewFiles(root))) {
    if (file.exists(file)) next
    dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
    writeLines("# fixture", file)
  }
  run_git <- function(arguments) {
    suppressWarnings(system2(
      "/usr/bin/git", c("-C", shQuote(root), arguments),
      stdout = FALSE, stderr = FALSE
    ))
  }
  expect_identical(as.integer(run_git(c("init", "-q"))), 0L)
  expect_identical(as.integer(run_git(
    c("config", "user.name", "Fixture Reviewer")
  )), 0L)
  expect_identical(as.integer(run_git(
    c("config", "user.email", "fixture.invalid")
  )), 0L)
  expect_identical(as.integer(run_git(c("add", "R", "src"))), 0L)
  expect_identical(as.integer(run_git(
    c("commit", "-q", "-m", "fixture")
  )), 0L)

  collector <- get("provenance_collect_sources", envir = tool)
  build_ledger <- get("provenance_build_ledger", envir = tool)
  inventory <- collector(root, include_git = TRUE)
  expected <- inventory[c("path", "symbol")]
  ledger <- build_ledger(inventory)
  generated_symbol <- paste0(intToUtf8(64L), "generated")
  ledger[["classification"]] <- ifelse(
    ledger[["symbol"]] == generated_symbol, "generated", "new-independent"
  )
  ledger[["copyright_holder"]] <- "Fixture Author"
  ledger[["license_basis"]] <- "fixture-license"
  ledger[["evidence"]] <- "fixture review"
  ledger[["reviewer"]] <- "Fixture Reviewer"
  ledger[["review_date"]] <- "2026-08-25"
  ledger[["status"]] <- ifelse(
    ledger[["classification"]] == "generated",
    "reviewed-generated", "reviewed-provisional"
  )
  directory <- file.path(root, "docs", "provenance")
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  expected_path <- file.path(directory, "EXPECTED-KEYS.csv")
  ledger_path <- file.path(directory, "PROVENANCE.csv")
  write.csv(expected, expected_path, row.names = FALSE)
  write.csv(ledger, ledger_path, row.names = FALSE)
  before <- unname(tools::md5sum(expected_path)[[1L]])

  main <- get("provenance_main", envir = tool)
  args = c("--check", paste0("--root=", root))
  manifest = file.path(root, "docs/release/SOURCE-MANIFEST.csv")
  history = tool$provenance_history_rows(ledger[FALSE, ], ledger, inventory)
  history$disposition = "accepted"
  write.csv(history, file.path(directory, "INVENTORY-REVIEW.csv"), row.names = FALSE)
  run_git(c("add", "docs/provenance"))
  run_git(c("commit", "-q", "-m", "review"))
  writeLines(paste("Revision:", tool$provenance_git_lines(root, c("rev-parse", "HEAD"))),
             file.path(directory, "REVIEW-BASE.dcf"))
  expect_error(main(args), "PROVENANCE_MANIFEST_MISSING")
  write.csv(sourceTool$sourceReviewManifest(root), manifest, row.names = FALSE)
  expect_error(suppressMessages(main(args)), "SOURCE_REVIEW_INVALID")
  hash = sourceTool$sourceReviewTool(root, "inst/tools/refresh_phase02_baselines.R")$phase02_original_sha256_file
  for (i in 1:2) {
    write.dcf(data.frame(
      Schema = c("gemodelr-source-review-v2", "gemodelr-serialization-review-v2")[i],
      SHA256 = hash(c(manifest, file.path(root, "R/modelSerialization.R"))[i]),
      Reviewer = "Synthetic fixture", Date = "2026-01-01", State = "approved"
    ), file.path(root, "docs/release", c("SOURCE-REVIEW.dcf", "SERIALIZATION-REVIEW.dcf")[i]))
  }
  expect_message(main(args), "source_approval=reviewed")
  # A constant outside the native functions leaves all symbol hashes intact.
  cat("\nconst int tile = 16;\n", file = file.path(root, "src/kernel.cpp"), append = TRUE)
  expect_identical(collector(root, include_git = FALSE)$expression_hash,
                   inventory$expression_hash)
  expect_error(suppressMessages(main(args)), "SOURCE_MANIFEST_MISMATCH")
  after <- unname(tools::md5sum(expected_path)[[1L]])
  expect_identical(after, before)
})

test_that("private proposals preserve predecessors and separate Git traces from decisions", {
  script = provenance_repository_path("tools/release/propose-provenance.R")
  testthat::skip_if_not(file.exists(script), "Private development workflow")
  tool = new.env(parent = globalenv())
  sys.source(provenance_script_path(), envir = tool)
  sys.source(script, envir = tool)
  sys.source(provenance_repository_path("inst/tools/refresh_phase02_baselines.R"), envir = tool)
  root = provenance_fixture()
  out = tempfile("provenance-proposal-")
  on.exit(unlink(c(root, out), recursive = TRUE), add = TRUE)
  inventory = tool$provenance_collect_sources(root, include_git = FALSE)
  old = inventory[which(inventory$path == "R/model.R")[1:3], ]
  old$path = "R/tabloToStatements.R"
  old$symbol = c("cleanLine", "fileToLines", "retained")
  prior = provenance_reviewed_ledger(tool, old)
  prior$classification = "inherited-identical"
  prior$upstream_repository = "upstream"
  prior$upstream_path = old$path
  prior$upstream_commit = "baseline"
  prior$status = "reviewed-cleared"
  current = old[c(1, 3), ]
  current$symbol[1] = "fileToStatements"
  current$first_local_commit[1] = "older-line-trace"
  candidate = tool$proposalLedger(current, prior, "introduction")
  changes = tool$proposalChanges(prior, candidate, current)
  expect_equal(sum(changes$change == "removed"), 2)
  expect_identical(candidate$classification[1], "inherited-modified")
  expect_identical(candidate$upstream_commit[1], "baseline")
  expect_identical(candidate$first_local_commit[1], "introduction")
  expect_identical(changes$git_line_trace[changes$change == "added"], "older-line-trace")
  expect_identical(candidate$contributors[1], "")
  corrected = tool$proposalCorrectTraces(candidate, prior, current,
                                         c("introduction", "first-key"))
  expect_identical(corrected$status[2], "metadata-review-required")
  expect_identical(corrected$reviewer[2], "")
  expect_identical(corrected$review_date[2], "")
  expect_identical(corrected$expression_hash, candidate$expression_hash)
  expect_match(corrected$evidence[2], "prior-trace:.*first-key:first-key")
  expect_identical(corrected$first_local_commit, c("introduction", "first-key"))
  local = current
  local$symbol[1] = "localAddition"
  reviewed = data.frame(key = tool$provenance_key_frame(local)[1],
    expression_hash = local$expression_hash[1], introduction = "introduction",
    proposal = "new-independent", scope = "local", basis = "Reviewed source")
  propose = function() tool$proposalLedger(local, prior, "introduction", reviewed)
  expect_identical(propose()$classification[1], "new-independent")
  expect_identical(propose()$status[1], "unreviewed")
  expect_identical(propose()$reviewer[1], "")
  reviewed$introduction = "different"
  expect_identical(propose()$classification[1], "unknown")
  reviewed$introduction = "introduction"
  reviewed$expression_hash = "different"
  expect_identical(propose()$classification[1], "unknown")
  expect_true(all(changes$decision == "pending"))
  expect_true(all(changes$reviewer == ""))
  tables = list(PROVENANCE.csv = candidate, TRANSITION.csv = changes)
  tool$proposalTables = function() tables
  expect_output(tool$proposalPacket("--propose", out), "No approvals")
  expect_error(tool$proposalPacket("--propose", out), "new directory")
  expect_output(tool$proposalPacket("--verify", out), "Verified")
  cat("modified", file = file.path(out, "TRANSITION.csv"), append = TRUE)
  expect_error(tool$proposalPacket("--verify", out), "Proposal mismatch")
})

test_that("repository extraction records stable Git evidence", {
  tool <- provenance_load_tool()
  root <- dirname(dirname(provenance_script_path()))
  collector <- get("provenance_collect_sources", envir = tool)
  inventory <- collector(root, include_git = TRUE)

  expect_true(all(nchar(inventory[["first_local_commit"]]) == 40L &
                  grepl("^[0-9a-f]+", inventory[["first_local_commit"]])))
  expect_true(all(nzchar(inventory[["contributors"]])))
  expect_false(any(inventory[["contributors"]] %in%
                   c("not-evaluated", "uncommitted")))
})

test_that("ledger validation is fixed-schema, exact-key, and fail-closed", {
  tool <- provenance_load_tool()
  root <- provenance_fixture()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  inventory <- tool$provenance_collect_sources(root, include_git = FALSE)
  expected <- inventory[c("path", "symbol")]
  ledger = provenance_reviewed_ledger(tool, inventory)
  for (args in list(c("init", "-q"), c("add", "R", "src"),
                    c("-c", "user.name=Fixture", "-c", "user.email=fixture@example.invalid",
                      "commit", "-qm", "snapshot"))) {
    expect_equal(system2(tool$provenance_git_executable(), shQuote(c("-C", root, args))), 0L)
  }
  ledger$first_local_commit = tool$provenance_git_lines(root, c("rev-parse", "HEAD"))
  expect_true(tool$provenance_validate_inventory(ledger, expected, inventory, root))
  other = inventory
  generated = other$symbol == "@generated"
  other$generated_from[generated] = "src/kernel.cpp::helper"
  expect_error(tool$provenance_validate_ledger(ledger, expected, other),
               "PROVENANCE_ROW_BLOCKING")
  revised = tool$provenance_build_ledger(other, ledger)
  expect_true(all(revised$status[generated] == "metadata-review-required"))
  expect_true(all(revised$reviewer[generated] == ""))
  expect_identical(revised[!generated, ], ledger[!generated, ])
  expect_error(
    tool$provenance_validate_ledger(ledger[, -1L], expected, inventory),
    "PROVENANCE_COLUMNS_MISSING"
  )
  expect_error(
    tool$provenance_validate_ledger(rbind(ledger, ledger[1L, ]), expected, inventory),
    "PROVENANCE_DUPLICATE_KEY"
  )
  row = which(ledger$symbol == "alpha")
  third_party <- ledger
  third_party[["classification"]][[row]] <- "third-party"
  third_party[["upstream_repository"]][[row]] <- "https://example.invalid/vendor"
  third_party[["upstream_commit"]][[row]] <- "vendor-1"
  third_party[["upstream_path"]][[row]] <- third_party[["path"]][[row]]
  third_party[["copyright_holder"]][[row]] <- "Fixture Vendor"
  third_party[["license_basis"]][[row]] <- "fixture-vendor-license"
  third_party[["status"]][[row]] <- "reviewed-third-party"
  validator <- get("provenance_validate_inventory", envir = tool)
  expect_true(validator(third_party, expected, inventory, root))
  uncovered <- third_party
  uncovered[["license_basis"]][[row]] <- ""
  expect_error(
    validator(uncovered, expected, inventory),
    "PROVENANCE_ROW_BLOCKING"
  )

  blocking <- ledger
  blocking$classification[[1L]] <- "unknown"
  expect_error(
    tool$provenance_validate_ledger(blocking, expected, inventory),
    "PROVENANCE_ROW_BLOCKING"
  )
})


test_that("review fields reject arbitrary states impossible dates and mismatches", {
  tool <- provenance_load_tool()
  root <- provenance_fixture()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  inventory <- tool$provenance_collect_sources(root, include_git = FALSE)
  expected <- inventory[c("path", "symbol")]
  ledger <- provenance_reviewed_ledger(tool, inventory)

  expect_true(tool$provenance_validate_review_fields(ledger))
  invalid_status <- ledger
  invalid_status$status[[1L]] <- "approved-by-unknown-process"
  expect_error(
    tool$provenance_validate_ledger(invalid_status, expected, inventory),
    "PROVENANCE_ROW_BLOCKING"
  )
  invalid_date <- ledger
  invalid_date$review_date[[1L]] <- "2026-02-30"
  expect_error(
    tool$provenance_validate_ledger(invalid_date, expected, inventory),
    "PROVENANCE_ROW_BLOCKING"
  )
  loose_date <- ledger
  loose_date$review_date[[1L]] <- "2026-8-5"
  expect_error(
    tool$provenance_validate_ledger(loose_date, expected, inventory),
    "PROVENANCE_ROW_BLOCKING"
  )
  for (name in c("   ", "Pending", "TBD", "na", " NA ", "<NA>", "n/a")) {
    placeholder = ledger
    placeholder$reviewer[1] = name
    expect_error(tool$provenance_validate_review_fields(placeholder), "PROVENANCE_ROW_BLOCKING")
  }
  csv = tempfile(fileext = ".csv")
  on.exit(unlink(csv), add = TRUE)
  for (field in c("contributors", "license_basis", "copyright_holder", "evidence", "reviewer")) {
    placeholder = ledger
    placeholder[[field]][1] = NA_character_
    write.csv(placeholder, csv, row.names = FALSE)
    placeholder = tool$provenance_read_csv(csv)
    expect_identical(placeholder[[field]][1], "NA")
    expect_error(tool$provenance_validate_review_fields(placeholder), "PROVENANCE_ROW_BLOCKING")
  }
  future = ledger
  future$review_date[1] = as.character(Sys.Date() + 1)
  expect_error(tool$provenance_validate_review_fields(future), "PROVENANCE_ROW_BLOCKING")
  mismatched <- ledger
  mismatched$status[[1L]] <- "reviewed-cleared"
  expect_error(
    tool$provenance_validate_ledger(mismatched, expected, inventory),
    "PROVENANCE_ROW_BLOCKING"
  )
})


test_that("generated wrapper evidence excludes installed mirror annotations", {
  root = provenance_fixture()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  tool = provenance_load_tool()
  inventory = tool$provenance_collect_sources(root, include_git = FALSE)
  dir.create(file.path(root, "inst/cpp"), recursive = TRUE)
  expect_true(file.copy(file.path(root, "src/kernel.cpp"), file.path(root, "inst/cpp")))
  mirror = tool$provenance_collect_sources(root, include_git = FALSE)
  expect_true(any(mirror$path == "inst/cpp/kernel.cpp"))
  expect_identical(mirror$generated_from[mirror$symbol == "@generated"],
                   inventory$generated_from[inventory$symbol == "@generated"])
  src = file.path(root, "src/kernel.cpp")
  writeLines(readLines(src)[-1], src)
  reindexed = tool$provenance_collect_sources(root, include_git = FALSE)
  expect_true(all(reindexed$generated_from[reindexed$symbol == "@generated"] == ""))
})

test_that("a field-only edit gets an independent file decision", {
  script = provenance_repository_path("tools/release/propose-provenance.R")
  testthat::skip_if_not(file.exists(script), "Private development workflow")
  tool = new.env(parent = globalenv())
  sys.source(provenance_script_path(), envir = tool)
  sys.source(script, envir = tool)
  sys.source(provenance_repository_path("inst/tools/refresh_phase02_baselines.R"), envir = tool)
  root = tempfile("raw-file-delta-")
  dir.create(file.path(root, "R"), recursive = TRUE)
  original = setwd(root)
  on.exit({setwd(original); unlink(root, recursive = TRUE)}, add = TRUE)
  path = "R/example.R"
  writeLines(c("model = setRefClass('model',", "  fields = list(closure = 'character'),",
               "  methods = list(value = function() TRUE))"), path)
  tool$proposalGit("init", "--quiet")
  tool$proposalGit("add", "R")
  tool$proposalGit("-c", "user.name=Fixture", "-c", "user.email=fixture@example.invalid",
                   "commit", "-qm", "base")
  base = tool$proposalGit("rev-parse", "HEAD")
  before = tool$provenance_collect_sources(".", include_git = FALSE)
  writeLines(sub("character", "ANY", readLines(path)), path)
  tool$proposalGit("add", "R")
  after = tool$provenance_collect_sources(".", include_git = FALSE)
  expect_identical(before$expression_hash, after$expression_hash)
  manifest = data.frame(path = path, sha256 = tool$phase02_original_sha256_file(path))
  delta = tool$proposalFileChanges(base, manifest, after)
  expect_identical(delta$files$change, "changed")
  expect_identical(delta$files$decision, "pending")
  expect_identical(delta$outside$line, c(2L, 2L))
  expect_identical(delta$outside$side, c("prior", "current"))

  # Both fields and comments must stay visible with nondefault Git settings.
  writeLines(c("# header", readLines(path), "# footer"), path)
  git = tool$proposalGit
  git("add", "R")
  after = tool$provenance_collect_sources(".", include_git = FALSE)
  manifest$sha256 = tool$phase02_original_sha256_file(path)
  expected = tool$proposalFileChanges(base, manifest, after)
  expect_identical(expected$outside$line, c(2L, 1L, 3L, 5L))
  expect_identical(expected$files$outside_lines, 4L)
  for (setting in c("core.bigFileThreshold=1", "diff.interHunkContext=10",
                    "diff.algorithm=histogram", "diff.algorithm=patience",
                    "diff.indentHeuristic=false")) {
    tool$proposalGit = function(...) git("-c", setting, ...)
    expect_identical(tool$proposalFileChanges(base, manifest, after), expected,
                     info = setting)
  }
  tool$proposalGit = git
  writeBin(as.raw(c(65L, 0L, 66L)), path)
  manifest$sha256 = tool$phase02_original_sha256_file(path)
  expect_error(tool$proposalFileChanges(base, manifest, after), "Binary source")
})

test_that("file review rejects missing, malformed and contextual diff hunks", {
  script = provenance_repository_path("tools/release/propose-provenance.R")
  testthat::skip_if_not(file.exists(script), "Private development workflow")
  tool = new.env(parent = globalenv())
  sys.source(script, envir = tool)
  parse = function(patch, ...) tool$proposalDiffLines(patch, "R/example.R", ...)
  for (bad in list(character(), "Binary files differ", "@@ broken",
                   c("@@ -1 +1 @@", "-old"),
                   c("@@ -1,2 +1,2 @@", "-old", "+new", " context"))) {
    expect_error(parse(bad), "zero-context text diff for R/example.R")
  }
  expect_identical(parse(character(), emptyFile = TRUE),
                   list(prior = integer(), current = integer()))
  expect_identical(parse(c("@@ -0,0 +1 @@", "+new", "\\ No newline at end of file")),
                   list(prior = integer(), current = 1L))
  expect_identical(parse(c("@@ -1,2 +0,0 @@", "-one", "-two")),
                   list(prior = 1:2, current = integer()))
})

test_that("current identity comparisons preserve the exact historical evidence", {
  root = dirname(dirname(provenance_script_path()))
  tool = new.env(parent = globalenv())
  sys.source(file.path(root, "tools/check_identity_migration.R"), envir = tool)
  path = tool$identity_historical_allowlist_path(root)
  prior = tool$identity_read_historical_allowlist(path)
  changes = read.csv(file.path(root, "docs/release/IDENTITY-CHANGES.csv"),
                     colClasses = "character", stringsAsFactors = FALSE)
  expected = tool$identity_apply_current_changes(prior, changes)
  expect_identical(tool$identity_current_allowlist(root, prior), expected)
  expect_identical(prior, tool$identity_read_historical_allowlist(path))
  expect_identical(prior$file_digest, expected$file_digest)
  reductions = as.integer(prior$expected_count) - as.integer(expected$expected_count)
  expect_identical(prior$path[reductions != 0L],
                   c("R/modelSerialization.R", "docs/provenance/PROVENANCE.csv"))
  expect_identical(reductions[reductions != 0L], c(1L, 1L))
  expect_identical(expected$expected_count[reductions != 0L], c("4", "39"))
  expect_error(tool$identity_apply_current_changes(prior, rbind(changes, changes[1L, ])),
               "IDENTITY_CHANGES_INVALID")
  for (field in c("path", "category", "prior_count", "prior_digest", "current_digest")) {
    bad = changes
    bad[[field]][1L] = "unexpected"
    expect_error(tool$identity_apply_current_changes(prior, bad), "IDENTITY_CHANGES_MISMATCH")
  }
  bad = changes
  bad$current_count[1L] = "999"
  expect_error(tool$identity_apply_current_changes(prior, bad), "IDENTITY_CHANGES_MISMATCH")
  immutable = which(prior$category == "immutable-historical-evidence")[1L]
  bad = changes[1L, ]
  bad[1L, 1:4] = prior[immutable, c("path", "category", "expected_count", "literal_or_line_digest")]
  expect_error(tool$identity_apply_current_changes(prior, bad), "IDENTITY_CHANGES_MISMATCH")
  fixture = tempfile("identity-comparison-")
  on.exit(unlink(fixture, recursive = TRUE), add = TRUE)
  dir.create(file.path(fixture, "docs/release"), recursive = TRUE)
  dir.create(file.path(fixture, "inst/migration"), recursive = TRUE)
  expect_true(file.copy(path, tool$identity_historical_allowlist_path(fixture)))
  changes$current_digest[1L] = strrep("0", 64L)
  write.csv(changes, file.path(fixture, "docs/release/IDENTITY-CHANGES.csv"),
            row.names = FALSE)
  expect_error(tool$identity_current_allowlist(fixture, prior), "IDENTITY_CHANGES_DIGEST")
  # Explicit historical comparisons must still fail on different source bytes.
  has_manifest = "docs/release/SOURCE-MANIFEST.csv" %in% tool$identity_git_tracked_paths(root)
  expect_error(tool$identity_check_occurrences(root = root, allowlist_path = path),
               if (has_manifest) "UNEXPECTED_OLD_IDENTITY_MISSING" else "UNEXPECTED_OLD_IDENTITY_DRIFT")
  # Exercise the scanner including active-owner detection on the development tree.
  expect_true(tool$identity_check_occurrences(root = root)$clean)
})

test_that("the private inventory can repeat only the exact predecessor fixture row", {
  root = dirname(dirname(provenance_script_path()))
  tool = new.env(parent = globalenv())
  sys.source(file.path(root, "tools/check_identity_migration.R"), envir = tool)
  seal = read.dcf(file.path(root, "inst/migration/predecessor-fingerprints.dcf"))
  row = sprintf('"gemodelr-source-v2","%s","%s"', seal[1L, "Fixture-Path"],
                seal[1L, "Fixture-Digest"])
  ref = tool$identity_manifest_reference(c("header", row))
  expect_identical(ref$expected_count, "1")
  expect_identical(ref$literal_or_line_digest,
                   tool$identity_hash_raw(charToRaw(paste0("content:2:1:", row, "\n"))))
  for (bad in list("header", c(row, row), c(row, tool$identity_old_token()),
                   sub("schema1", "schema2", row), sub("v2", "v1", row),
                   sub(seal[1L, "Fixture-Digest"], strrep("0", 64L), row),
                   paste0(row, ",extra"))) {
    expect_error(tool$identity_manifest_reference(bad), "IDENTITY_MANIFEST_REFERENCE")
  }
})

test_that("installed native mirror keys use the current package identity", {
  tool <- provenance_load_tool()
  predecessor <- paste0("tablo", "ToR_")
  lines <- sprintf("int %smirror(int value) { return value; }", predecessor)
  path <- tempfile(fileext = ".cpp")
  on.exit(unlink(path), add = TRUE)
  writeLines(lines, path)

  installed <- tool$provenance_native_rows(path, "inst/cpp/mirror.cpp")
  source <- tool$provenance_native_rows(path, "src/mirror.cpp")
  expect_identical(installed$symbol, "GEModelR_mirror")
  expect_identical(source$symbol, paste0(predecessor, "mirror"))
})

test_that("accepted native hash review remains historical evidence", {
  tool <- provenance_load_tool()
  root <- reviewedSource("native")
  expected <- tool$provenance_read_csv(
    file.path(root, "docs", "provenance", "EXPECTED-KEYS.csv"),
    c("path", "symbol")
  )
  ledger <- tool$provenance_read_csv(
    file.path(root, "docs", "provenance", "PROVENANCE.csv"),
    tool$provenance_columns
  )
  fresh <- tool$provenance_collect_sources(root, include_git = FALSE)
  expect_identical(ledger$expression_hash, fresh$expression_hash)
  proposal <- provenance_parse_hash_review(file.path(
    root, "docs", "provenance", "HASH-REVIEW.md"
  ))

  expect_identical(nrow(expected), 291L)
  expect_identical(nrow(ledger), 291L)
  expect_identical(nrow(fresh), 291L)
  expect_identical(sum(ledger$language == "C/C++"), 55L)
  expect_identical(nrow(proposal$rows), 54L)
  expect_identical(proposal$rows$key, sort(proposal$rows$key))
  expect_false(anyDuplicated(proposal$rows$key) > 0L)

  predecessor <- paste0("tablo", "ToR_")
  currentKeys <- sub(predecessor, "GEModelR_", proposal$rows$key, fixed = TRUE)
  ledgerId <- match(currentKeys, provenance_keys(ledger))
  freshId <- match(currentKeys, provenance_keys(fresh))
  expect_false(anyNA(ledgerId))
  expect_false(anyNA(freshId))
  expect_identical(provenance_keys(ledger)[ledgerId], currentKeys)
  expect_identical(provenance_keys(fresh)[freshId], currentKeys)
  expect_true(all(nzchar(proposal$rows$old_hash)))
  expect_true(all(nzchar(proposal$rows$proposed_hash)))
  expect_true(all(proposal$rows$disposition == "accepted"))

  expect_identical(proposal$headers[["schema"]], "2")
  expect_identical(proposal$headers[["previous_schema"]],
                   "native-structural-mask-v1")
  expect_identical(proposal$headers[["changed_rows"]], "54")
  expect_identical(proposal$headers[["stable_keys"]], "250")
  expect_identical(proposal$headers[["native_rows"]], "55")
  expect_identical(proposal$headers[["reviewer"]], "David Zenz")
  expect_identical(proposal$headers[["review_date"]], "2026-08-27")
  expect_identical(proposal$headers[["status"]], "accepted")
  expect_identical(proposal$headers[["provenance_md5"]],
                   "90940fa1b5bdc223b6829255f5e87e71")
  expect_identical(proposal$headers[["attribution_md5"]],
                   "b0812a83fc6022ab54972c65392df309")
})

test_that("accepted Phase 02 inventory review remains historical evidence", {
  tool <- provenance_load_tool()
  root <- reviewedSource("native")
  ledger <- tool$provenance_read_csv(
    file.path(root, "docs", "provenance", "PROVENANCE.csv"),
    tool$provenance_columns
  )
  fresh <- tool$provenance_collect_sources(root, include_git = FALSE)
  expect_identical(ledger$expression_hash, fresh$expression_hash)
  columns <- c(
    "previous_key_count", "current_key_count", "key", "change",
    "old_hash", "accepted_hash", "source_lines", "first_local_commit",
    "classification", "contributors", "copyright_holder", "license_basis",
    "evidence", "status", "reviewer", "review_date", "disposition"
  )
  review <- tool$provenance_read_csv(
    file.path(root, "docs", "provenance", "INVENTORY-REVIEW.csv"), columns
  )

  expect_identical(nrow(ledger), 291L)
  expect_identical(nrow(fresh), 291L)
  expect_identical(nrow(review), 39L)
  expect_identical(sum(review$change == "added"), 30L)
  expect_identical(sum(review$change == "expression-hash-changed"), 9L)
  expect_identical(review$key, sort(review$key, method = "radix"))
  expect_false(anyDuplicated(review$key) > 0L)
  expect_true(all(review$previous_key_count == "250"))
  expect_true(all(review$current_key_count == "280"))

  predecessor <- paste0("tablo", "ToR_")
  currentKeys <- sub(predecessor, "GEModelR_", review$key, fixed = TRUE)
  ledgerId <- match(currentKeys, provenance_keys(ledger))
  freshId <- match(currentKeys, provenance_keys(fresh))
  expect_false(anyNA(ledgerId))
  expect_false(anyNA(freshId))
  expect_true(all(review$old_hash[review$change == "added"] == ""))
  expect_true(all(review$old_hash[review$change != "added"] != ""))
  expect_true(all(review$old_hash != review$accepted_hash))
  expect_true(all(nzchar(review$accepted_hash)))
  expect_identical(provenance_keys(ledger)[ledgerId], currentKeys)
  expect_identical(provenance_keys(fresh)[freshId], currentKeys)
  expect_true(all(review$reviewer == "David Zenz"))
  expect_true(all(review$review_date == "2026-09-09"))
  expect_true(all(review$disposition == "accepted"))
})

test_that("checked-in provenance keys use the current GEModelR identity", {
  tool <- provenance_load_tool()
  root <- reviewedSource("ledger")
  expected <- tool$provenance_read_csv(
    file.path(root, "docs", "provenance", "EXPECTED-KEYS.csv"),
    c("path", "symbol")
  )
  ledger <- tool$provenance_read_csv(
    file.path(root, "docs", "provenance", "PROVENANCE.csv"),
    tool$provenance_columns
  )
  fresh <- tool$provenance_collect_sources(root, include_git = FALSE)
  expect_identical(ledger$expression_hash, fresh$expression_hash)

  expect_identical(provenance_keys(expected), provenance_keys(fresh))
  expect_identical(provenance_keys(ledger), provenance_keys(fresh))
  predecessor <- paste0("tablo", "ToR")
  expect_false(any(grepl(predecessor, provenance_keys(expected), fixed = TRUE)))
  expect_true(any(grepl(
    paste0("github.com/mivanic/", predecessor), ledger$upstream_repository,
    fixed = TRUE
  )))
})
