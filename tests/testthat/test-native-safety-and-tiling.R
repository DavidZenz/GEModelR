test_that("tiled sparse solves preserve permutations and RHS boundaries", {
  withr::local_seed(1710)
  n = 41L
  A = Matrix::rsparsematrix(n, n, 0.15) + Matrix::Diagonal(n, 20)
  A = A[sample.int(n), sample.int(n)]
  for (ordering in 0:3) {
    factor = Matrix::lu(A, order = ordering)
    for (width in c(0L, 1L, 2L, 31L, 32L, 33L, 63L, 64L, 65L, 129L)) {
      rhs = matrix(rnorm(n * width), n, width)
      before = rhs
      actual = .GEModelR_sparse_lu_solve(factor, rhs)
      expect_identical(rhs, before)
      expect_identical(dim(actual), dim(rhs))
      if (width) {
        # A is well conditioned; use the existing native contract's 1e-10
        # oracle tolerance and independently check the normalized residual.
        reference = as.matrix(Matrix::solve(factor, rhs))
        expect_equal(actual, reference, tolerance = 1e-10)
        expect_lt(max(abs(A %*% actual - rhs)) / max(1, max(abs(rhs))), 1e-12)
      }
    }
  }
})

test_that("native RHS conversion preserves attributes without mutating inputs", {
  A = as(Matrix::Diagonal(3L, 2), "generalMatrix")
  sparse = Matrix::lu(A)
  dense = .GEModelR_dense_lu_factor(as.matrix(A))
  on.exit(.GEModelR_dense_lu_release(dense), add = TRUE)
  inputs = list(
    setNames(c(1, 2, 3), letters[1:3]),
    matrix(1:12, 3L, dimnames = list(letters[1:3], LETTERS[1:4])),
    matrix(numeric(), 3L, 0L)
  )
  for (rhs in inputs) {
    attr(rhs, "note") = "retained RHS metadata"
    before = rhs
    for (answer in list(.GEModelR_sparse_lu_solve(sparse, rhs),
                        .GEModelR_dense_lu_solve(dense, rhs))) {
      expect_identical(rhs, before)
      expect_type(answer, "double")
      expect_identical(attributes(answer), attributes(rhs))
      expect_equal(as.numeric(answer), as.numeric(rhs) / 2, tolerance = 1e-12)
    }
  }
  rhs = matrix(0, 3L, 65L)
  rhs[1L, 65L] = NA_real_
  expect_error(.GEModelR_sparse_lu_solve(sparse, rhs), "non-finite")
  overflow = Matrix::lu(as(Matrix::Diagonal(3L, 0.5), "generalMatrix"))
  expect_error(.GEModelR_sparse_lu_solve(overflow, rep(.Machine$double.xmax, 3)),
               "produced non-finite")
})

test_that("CSC storage is validated before native indexing", {
  A = as(Matrix::Diagonal(3L, 2), "generalMatrix")
  group = c(0L, -1L, -1L)
  malformed = list()
  for (pointer in list(c(0L, .Machine$integer.max, 2L, 3L),
                       c(0L, NA_integer_, 2L, 3L), c(0L, 1L, -1L, 3L))) {
    bad = A
    bad@p = pointer
    malformed[[length(malformed) + 1L]] = bad
  }
  bad = A
  bad@Dim[2L] = .Machine$integer.max
  malformed[[length(malformed) + 1L]] = bad
  bad = A
  bad@i[1L] = 3L
  malformed[[length(malformed) + 1L]] = bad
  bad = A
  bad@x[1L] = Inf
  malformed[[length(malformed) + 1L]] = bad
  for (bad in malformed) {
    expect_error(.GEModelR_sparse_pattern_hash(bad), "CSC")
    expect_error(GEModelR_eliminate_blocks(bad, 1:3, group, group, 1L, 1e-12),
                 "CSC")
    expect_error(GEModelR_reconstruct_blocks(bad, 1:3, c(1, 1.5),
                                            group, group, 1L, 1e-12), "CSC")
  }
  factor = Matrix::lu(A)
  factor@U@p[2L] = .Machine$integer.max
  expect_error(.GEModelR_sparse_lu_solve(factor, 1:3), "CSC pointers")
  expect_error(GEModelR_eliminate_blocks(A, c(1, NA, 3), group, group, 1L, 1e-12),
               "non-finite")
  expect_error(GEModelR_reconstruct_blocks(A, 1:3, c(Inf, 1),
                                          group, group, 1L, 1e-12), "non-finite")
  expect_error(GEModelR_eliminate_blocks(A, 1:3, group, group,
                                        .Machine$integer.max, 1e-12), "controls")
  eliminated = GEModelR_eliminate_blocks(A, 1:3, group, group, 1L, 1e-12)
  reconstructed = GEModelR_reconstruct_blocks(
    A, 1:3, as.numeric(Matrix::solve(eliminated$A, eliminated$rhs)),
    group, group, 1L, 1e-12
  )
  expect_equal(reconstructed, (1:3) / 2, tolerance = 1e-12)
})

native_tiled_schur_inputs = function() {
  withr::local_seed(1711)
  B = Matrix::rsparsematrix(17L, 17L, 0.3) + Matrix::Diagonal(17L, 20)
  list(
    factors = list(Matrix::lu(B, order = 3L)),
    left_blocks = list(Matrix::rsparsematrix(101L, 17L, 0.3)),
    right_blocks = list(Matrix::rsparsematrix(17L, 101L, 0.3)),
    direct_external_sexp = as(Matrix::Diagonal(101L, 4), "generalMatrix"),
    regional_positions_sexp = list(1:33, 34:98),
    global_positions_sexp = 99:101
  )
}

test_that("serial and parallel Schur tiles match the independent operator", {
  args = native_tiled_schur_inputs()
  oracle = as.matrix(args$direct_external_sexp) -
    as.matrix(args$left_blocks[[1L]] %*%
                Matrix::solve(args$factors[[1L]], args$right_blocks[[1L]]))
  for (panel in c(16L, 32L, 64L, 128L)) {
    serial = do.call(.GEModelR_schur_accumulate_batch_serial,
                      c(args, list(batch_regions_sexp = 1:2,
                                   panel_size = panel, threads = 1L)))
    for (id in 1:2) {
      positions = args$regional_positions_sexp[[id]]
      expect_equal(serial$regional[[id]], oracle[positions, positions],
                   tolerance = 1e-10)
      expect_equal(serial$global_region[[id]], oracle[99:101, positions],
                   tolerance = 1e-10)
    }
    if (isTRUE(.GEModelR_schur_cpp_capabilities()$openmp)) {
      parallel = do.call(.GEModelR_schur_accumulate_batch_parallel,
                          c(args, list(batch_regions_sexp = 1:2,
                                       panel_size = panel, threads = 2L)))
      expect_equal(parallel$regional, serial$regional, tolerance = 1e-10)
      expect_equal(parallel$global_region, serial$global_region, tolerance = 1e-10)
      expect_equal(parallel$diagnostics$peak_panel_buffer_bytes,
                   min(2L, .GEModelR_schur_cpp_capabilities()$max_threads) *
                     serial$diagnostics$peak_panel_buffer_bytes)
    }
  }
})

test_that("Schur indices are checked before conversion to zero-based positions", {
  for (fun in list(.GEModelR_schur_accumulate_batch_serial,
                   if (isTRUE(.GEModelR_schur_cpp_capabilities()$openmp)) {
                     .GEModelR_schur_accumulate_batch_parallel
                   } else .GEModelR_schur_accumulate_batch_serial)) {
    args = c(native_tiled_schur_inputs(),
             list(batch_regions_sexp = 1:2, panel_size = 64L, threads = 2L))
    bad = args
    bad$regional_positions_sexp[[1L]][1L] = NA_integer_
    expect_error(do.call(fun, bad), "regional positions")
    bad = args
    bad$global_positions_sexp[1L] = NA_integer_
    expect_error(do.call(fun, bad), "global positions")
    bad = args
    bad$batch_regions_sexp[1L] = NA_integer_
    expect_error(do.call(fun, bad), "batch_regions")
    args$factors[[1L]] = Matrix::lu(as(Matrix::Diagonal(17L, 0.5), "generalMatrix"))
    args$right_blocks[[1L]]@x[] = .Machine$double.xmax
    expect_error(do.call(fun, args), "non-finite")
  }
})

test_that("dense handles reject foreign pointers and release idempotently", {
  foreign = getDLLRegisteredRoutines(getLoadedDLLs()[["GEModelR"]])$.Call[[
    "_GEModelR_GEModelR_schur_cpp_capabilities"
  ]]$address
  before = capture.output(print(foreign))
  expect_error(.GEModelR_dense_lu_solve(foreign, 1), "not a GEModelR factor")
  expect_silent(.GEModelR_dense_lu_release(foreign))
  expect_identical(capture.output(print(foreign)), before)
  handle = .GEModelR_dense_lu_factor(diag(2))
  expect_s3_class(handle, "GEModelR_dense_lu")
  expect_silent(.GEModelR_dense_lu_release(handle))
  expect_silent(.GEModelR_dense_lu_release(handle))
  expect_error(.GEModelR_dense_lu_solve(handle, 1:2), "released")
  expect_error(.GEModelR_dense_lu_factor(matrix(0, 2L, 2L)), "singular")
})
