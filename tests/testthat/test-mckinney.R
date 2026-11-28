test_that("McKinney reproduces the weighted disease index", {
  F <- c(19, 9, 4, 5, 6, 7)

  got <- mckinney_I(F)
  expected <- 91 / 250

  expect_equal(got, expected, tolerance = 1e-14)
})

test_that("McKinney accepts non-equidistant disease scores", {
  F <- c(10, 5, 3, 2, 1)
  scores <- c(0, 0.75, 1, 2, 3)

  got <- mckinney_I(F, scores = scores)
  expected <- 13.75 / 63

  expect_equal(got, expected, tolerance = 1e-14)
})

test_that("McKinney has the expected boundary values", {
  expect_equal(mckinney_I(c(50, 0, 0, 0, 0, 0)), 0)
  expect_equal(mckinney_I(c(0, 0, 0, 0, 0, 50)), 1)
})

test_that("McKinney is invariant to a common frequency multiplier", {
  F <- c(19, 9, 4, 5, 6, 7)

  expect_equal(
    mckinney_I(F),
    mckinney_I(10 * F),
    tolerance = 1e-14
  )
})

test_that("McKinney uses 0:J scores by default", {
  F <- c(8, 12, 6, 4)

  automatic <- mckinney_I(F)
  explicit <- mckinney_I(F, scores = 0:3)

  expect_equal(automatic, explicit, tolerance = 1e-14)
})

test_that("McKinney result remains within the 0-1 interval", {
  F <- c(4, 7, 12, 9, 3)

  got <- mckinney_I(F)

  expect_gte(got, 0)
  expect_lte(got, 1)
})

test_that("McKinney rejects invalid frequencies", {
  expect_error(mckinney_I(c(0)), "at least two")
  expect_error(mckinney_I(c(0, 0)), "greater than zero")
  expect_error(mckinney_I(c(1, -1)), "non-negative")
  expect_error(mckinney_I(c(1, NA)), "NA")
  expect_error(mckinney_I(c(1, Inf)), "finite")
})

test_that("McKinney rejects invalid scores", {
  F <- c(10, 5, 2)

  expect_error(
    mckinney_I(F, scores = c(0, 1)),
    "same length"
  )

  expect_error(
    mckinney_I(F, scores = c(0, NA, 2)),
    "finite non-missing"
  )

  expect_error(
    mckinney_I(F, scores = c(0, -1, 2)),
    "non-negative"
  )

  expect_error(
    mckinney_I(F, scores = c(0, 2, 1)),
    "ordered"
  )

  expect_error(
    mckinney_I(F, scores = c(0, 0, 0)),
    "maximum score"
  )
})
