test_that("native elimination roots its matrix while allocating the result", {
  A = as(Matrix::Diagonal(3L, 2), "generalMatrix")
  group = c(0L, -1L, -1L)
  gctorture(TRUE)
  result = tryCatch(
    GEModelR_eliminate_blocks(A, c(1, 2, 3), group, group, 1L, 1e-12),
    finally = gctorture(FALSE)
  )
  expect_s4_class(result$A, "dgCMatrix")
  expect_equal(as.matrix(result$A), diag(2, 2L), tolerance = 1e-12)
  expect_identical(result$rhs, c(2, 3))
})
