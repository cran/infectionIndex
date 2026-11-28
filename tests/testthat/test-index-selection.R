test_that("compute_DI_group uses Czermainski by default", {
  df <- data.frame(
    class_num = 0:5,
    freq = c(19, 9, 4, 5, 6, 7)
  )

  got <- compute_DI_group(df, K = 5)
  expected <- amaral_czermainski_I(c(19, 9, 4, 5, 6, 7))

  expect_equal(got, expected, tolerance = 1e-14)
})

test_that("compute_DI_group selects McKinney", {
  df <- data.frame(
    class_num = 0:5,
    freq = c(19, 9, 4, 5, 6, 7)
  )

  got <- compute_DI_group(df, K = 5, index = "mckinney")
  expected <- mckinney_I(c(19, 9, 4, 5, 6, 7))

  expect_equal(got, expected, tolerance = 1e-14)
  expect_equal(got, 0.364, tolerance = 1e-14)
})

test_that("Czermainski and McKinney give distinct values", {
  df <- data.frame(
    class_num = 0:5,
    freq = c(19, 9, 4, 5, 6, 7)
  )

  cz <- compute_DI_group(df, K = 5, index = "czermainski")
  mk <- compute_DI_group(df, K = 5, index = "mckinney")

  expect_false(isTRUE(all.equal(cz, mk, tolerance = 1e-12)))
})

test_that("compute_DI_group rejects an unknown index", {
  df <- data.frame(
    class_num = 0:5,
    freq = c(19, 9, 4, 5, 6, 7)
  )

  expect_error(
    compute_DI_group(df, K = 5, index = "unknown"),
    "arg"
  )
})
