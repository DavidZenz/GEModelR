nativeOpenmpExpectation = function(
    expectation = Sys.getenv("GEModelR_EXPECT_OPENMP", unset = ""),
    # Package-controlled native jobs require an explicit profile. Third-party
    # builders can set generic CI flags without selecting our native job mode.
    ci = nzchar(Sys.getenv("GEModelR_TEST_LIBRARY", unset = "")) ||
      nzchar(Sys.getenv("GEModelR_CI_LIBRARY", unset = ""))) {
  if (identical(expectation, "") && !ci) return(NULL)
  if (!expectation %in% c("required", "forbidden")) {
    stop(
      "GEModelR_EXPECT_OPENMP must be explicitly set to required or forbidden",
      call. = FALSE
    )
  }
  expectation
}

nativeOpenmpCapabilities = function(
    capabilities = .GEModelR_schur_cpp_capabilities(),
    expectation = nativeOpenmpExpectation()) {
  if (is.null(expectation)) return(capabilities)
  if (identical(expectation, "forbidden")) {
    expect_identical(capabilities$openmp, FALSE)
    expect_identical(capabilities$max_threads, 1L)
  } else {
    expect_identical(capabilities$openmp, TRUE)
    expect_gte(capabilities$max_threads, 2L)
  }
  capabilities
}

expectOpenmpBatchThreads = function(actual, capabilities) {
  limit = min(2L, capabilities$max_threads)
  # A local OpenMP runtime may reduce its team below the requested size.
  # The controlled two-worker CI job must still exercise both workers.
  if (isTRUE(capabilities$dynamic_threads) && is.null(nativeOpenmpExpectation())) {
    expect_type(actual, "integer")
    expect_true(actual %in% seq_len(limit))
  } else {
    expect_identical(actual, limit)
  }
}
