#!/usr/bin/env Rscript
# GEModelR_RELEASE_URL_CHECK: separate evidence; a clean R check is not a URL pass.
check = function() {
  controls = tolower(Sys.getenv(c("_R_CHECK_CRAN_INCOMING_", "_R_CHECK_CRAN_INCOMING_REMOTE_"), unset = ""))
  skip = tolower(Sys.getenv("_R_CHECK_CRAN_INCOMING_SKIP_URL_CHECKS_IF_REMOTE_", unset = ""))
  if (any(controls %in% c("false", "f", "0", "no")) || skip %in% c("true", "t", "1", "yes"))
    return(list(status = "unavailable", reason = "URL_CHECK_DISABLED"))
  if (!capabilities("libcurl")) return(list(status = "unavailable", reason = "URL_CHECK_NO_LIBCURL"))
  root = commandArgs(TRUE)[[1L]]
  # R tools can silently omit all Markdown URLs without these dependencies.
  if (any(file.exists(file.path(root, c("README.md", "NEWS.md")))) &&
      (!nzchar(Sys.which("pandoc")) || !requireNamespace("xml2", quietly = TRUE))) {
    return(list(status = "unavailable", reason = "URL_CHECK_MARKDOWN_UNAVAILABLE"))
  }
  collect = getFromNamespace("url_db_from_package_sources", "tools")
  validate = getFromNamespace("check_url_db", "tools")
  urls = withCallingHandlers(collect(root), warning = function(w) stop("URL_CHECK_WARNING"))
  if (file.exists(file.path(root, "README.md")) &&
      any(grepl("https?://", readLines(file.path(root, "README.md"), warn = FALSE))) &&
      !any(basename(urls$Parent) == "README.md" & grepl("^https?://", urls$URL))) {
    return(list(status = "unavailable", reason = "URL_CHECK_README_MISSING"))
  }
  if (!NROW(urls)) return(list(status = "not_applicable", reason = "NO_URLS"))
  bad = withCallingHandlers(validate(urls, remote = TRUE), warning = function(w) stop("URL_CHECK_WARNING"))
  if (NROW(bad)) {
    # Identify the offending records without exposing URLs or query strings.
    for (i in seq_len(NROW(bad))) {
      rows = which(urls$URL == bad$URL[i])
      status = as.character(bad$Status[i])
      if (length(status) != 1L || !grepl("^[0-9]{3}$", status)) status = "unknown"
      message("URL_CHECK_FAILED rows=", paste(rows, collapse = ","), " status=", status)
    }
    list(status = "failed", reason = "URLS_INVALID")
  } else list(status = "passed", reason = "URLS_VALIDATED")
}
result = tryCatch(check(), error = function(e) list(status = "unavailable", reason = "URL_CHECK_UNAVAILABLE"))
cat(sprintf('{"status":"%s","reason":"%s"}', result$status, result$reason))

if (!result$status %in% c("passed", "not_applicable")) quit(status = 1L)
