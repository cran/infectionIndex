test_that("normalize_factors supports the legacy single-factor design", {
  d <- data.frame(
    trat = c("A", "A", "B", "B"),
    time = c(1, 2, 1, 2)
  )

  z <- normalize_factors(d)

  expect_true(is.factor(z$trat))
  expect_equal(levels(z$trat), c("A", "B"))
  expect_equal(attr(z, "treatment_factors"), "trat")
})

test_that("normalize_factors supports multiple treatment factors", {
  d <- data.frame(
    cultivar = rep(c("C1", "C2"), each = 2),
    produto = rep(c("P1", "P2"), times = 2)
  )

  z <- normalize_factors(
    d,
    factors = c("cultivar", "produto")
  )

  expect_true(is.factor(z$cultivar))
  expect_true(is.factor(z$produto))
  expect_equal(
    attr(z, "treatment_factors"),
    c("cultivar", "produto")
  )
})

test_that("normalize_factors rejects invalid factor specifications", {
  d <- data.frame(
    cultivar = c("C1", "C1", "C2", "C2"),
    produto = c("P1", "P2", "P1", "P2")
  )

  expect_error(
    normalize_factors(d, c("cultivar", "dose")),
    "not found: dose"
  )

  expect_error(
    normalize_factors(d, character(0)),
    "At least one treatment factor"
  )
})

test_that("build_factorial_formula preserves legacy formulas", {
  f_add <- build_factorial_formula(
    "trat",
    include_factorial_time = FALSE
  )

  f_full <- build_factorial_formula(
    "trat",
    include_factorial_time = TRUE
  )

  expect_equal(
    attr(terms(f_add), "term.labels"),
    c("trat", "time")
  )

  expect_equal(
    attr(terms(f_full), "term.labels"),
    c("trat", "time", "trat:time")
  )
})

test_that("build_factorial_formula generates factorial-time structure", {
  f <- build_factorial_formula(
    c("cultivar", "produto"),
    include_factorial_time = TRUE
  )

  expect_equal(
    attr(terms(f), "term.labels"),
    c(
      "cultivar",
      "produto",
      "time",
      "cultivar:produto",
      "cultivar:time",
      "produto:time",
      "cultivar:produto:time"
    )
  )
})


test_that("normalize_factors allows a single observed factor level", {
  d <- data.frame(
    unit = c("U1", "U1"),
    trat = c("A", "A"),
    time = c(1, 2)
  )

  z <- normalize_factors(d)

  expect_true(is.factor(z$trat))
  expect_equal(nlevels(z$trat), 1L)
  expect_equal(levels(z$trat), "A")
  expect_equal(attr(z, "treatment_factors"), "trat")

  z_unit <- add_parcela_id(d)
  expect_equal(length(unique(z_unit$.unit_id)), 1L)
}) 
