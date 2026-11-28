test_that("Czermainski reproduces published T1 examples", {
  published <- list(
    c(F = c(19, 9, 4, 5, 6, 7), omega_deg = 39.2180),
    c(F = c(41, 4, 3, 1, 0, 1), omega_deg = 16.9012),
    c(F = c(40, 6, 0, 0, 2, 2), omega_deg = 20.9130)
  )

  for (case in published) {
    F <- unname(case[1:6])
    expected_deg <- unname(case["omega_deg"])

    got <- amaral_czermainski_I(F, return_omega = TRUE)
    got_deg <- unname(got["omega"]) * 180 / pi

    expect_equal(got_deg, expected_deg, tolerance = 5e-5)
    expect_equal(
      unname(got["I"]),
      sin(unname(got["omega"]))^2,
      tolerance = 1e-14
    )
  }
})

test_that("Czermainski has the expected boundary values", {
  expect_equal(amaral_czermainski_I(c(50, 0, 0, 0, 0, 0)), 0)
  expect_equal(amaral_czermainski_I(c(0, 0, 0, 0, 0, 50)), 1)
})

test_that("Czermainski is invariant to a common frequency multiplier", {
  F <- c(19, 9, 4, 5, 6, 7)

  expect_equal(
    amaral_czermainski_I(F),
    amaral_czermainski_I(10 * F),
    tolerance = 1e-14
  )
})

test_that("Czermainski is not the normalized weighted-class mean", {
  F <- c(19, 9, 4, 5, 6, 7)
  cz <- amaral_czermainski_I(F)
  J <- length(F) - 1L
  weighted <- sum(0:J * F) / (J * sum(F))

  expect_false(
    isTRUE(all.equal(cz, weighted, tolerance = 1e-12))
  )
})

test_that("Czermainski rejects invalid frequencies", {
  expect_error(amaral_czermainski_I(c(0)), "at least two")
  expect_error(amaral_czermainski_I(c(0, 0)), "greater than zero")
  expect_error(amaral_czermainski_I(c(1, -1)), "non-negative")
  expect_error(amaral_czermainski_I(c(1, NA)), "NA")
  expect_error(amaral_czermainski_I(c(1, Inf)), "finite")
})
