test_that("make_pred_grid cria todas as combinacoes tratamento x tempo", {

  set.seed(123)

  d <- expand.grid(
    block = factor(1:6),
    trat = factor(c("A", "B", "C")),
    time = 1:4
  )

  d$DI_ang <- 0.5 +
    0.05 * d$time +
    ifelse(d$trat == "B", 0.10, 0) +
    ifelse(d$trat == "C", -0.05, 0) +
    rnorm(nrow(d), 0, 0.03)

  gee_data <- infectionIndex:::prepare_gee_data(d)

  fit <- geepack::geeglm(
    DI_ang ~ trat * time,
    id = .parcela_id,
    data = gee_data,
    corstr = "independence",
    family = gaussian()
  )

  pred <- infectionIndex:::make_pred_grid(d, fit)

  expect_equal(nrow(pred), 12L)
  expect_equal(length(unique(pred$trat)), 3L)
  expect_equal(sort(unique(pred$time)), 1:4)

  expect_true(all(c(
    "trat", "time", "theta_hat",
    "DI_hat", "DI_lwr", "DI_upr"
  ) %in% names(pred)))
})


test_that("predicoes transformadas permanecem na escala 0 a 1", {

  set.seed(321)

  d <- expand.grid(
    block = factor(1:6),
    trat = factor(c("A", "B", "C")),
    time = 1:4
  )

  d$DI_ang <- 0.6 +
    0.04 * d$time +
    ifelse(d$trat == "B", 0.08, 0) +
    ifelse(d$trat == "C", -0.04, 0) +
    rnorm(nrow(d), 0, 0.03)

  gee_data <- infectionIndex:::prepare_gee_data(d)

  fit <- geepack::geeglm(
    DI_ang ~ trat * time,
    id = .parcela_id,
    data = gee_data,
    corstr = "independence",
    family = gaussian()
  )

  pred <- infectionIndex:::make_pred_grid(d, fit)

  expect_true(all(is.finite(pred$theta_hat)))
  expect_true(all(is.finite(pred$DI_hat)))
  expect_true(all(is.finite(pred$DI_lwr)))
  expect_true(all(is.finite(pred$DI_upr)))

  expect_true(all(pred$DI_hat >= 0 & pred$DI_hat <= 1))
  expect_true(all(pred$DI_lwr >= 0 & pred$DI_lwr <= 1))
  expect_true(all(pred$DI_upr >= 0 & pred$DI_upr <= 1))
})


test_that("backtransform de theta_hat corresponde a sin(theta)^2", {

  set.seed(456)

  d <- expand.grid(
    block = factor(1:6),
    trat = factor(c("A", "B")),
    time = 1:4
  )

  d$DI_ang <- 0.5 +
    0.05 * d$time +
    ifelse(d$trat == "B", 0.10, 0) +
    rnorm(nrow(d), 0, 0.02)

  gee_data <- infectionIndex:::prepare_gee_data(d)

  fit <- geepack::geeglm(
    DI_ang ~ trat * time,
    id = .parcela_id,
    data = gee_data,
    corstr = "independence",
    family = gaussian()
  )

  pred <- infectionIndex:::make_pred_grid(d, fit)

  theta_clip <- pmin(
    pmax(pred$theta_hat, 0),
    pi / 2
  )

  esperado <- sin(theta_clip)^2

  expect_equal(
    pred$DI_hat,
    esperado,
    tolerance = 1e-12
  )
})


test_that("intervalo de confianca contem a estimativa transformada", {

  set.seed(789)

  d <- expand.grid(
    block = factor(1:6),
    trat = factor(c("A", "B", "C")),
    time = 1:4
  )

  d$DI_ang <- 0.55 +
    0.04 * d$time +
    ifelse(d$trat == "B", 0.08, 0) +
    ifelse(d$trat == "C", -0.05, 0) +
    rnorm(nrow(d), 0, 0.03)

  gee_data <- infectionIndex:::prepare_gee_data(d)

  fit <- geepack::geeglm(
    DI_ang ~ trat * time,
    id = .parcela_id,
    data = gee_data,
    corstr = "independence",
    family = gaussian()
  )

  pred <- infectionIndex:::make_pred_grid(d, fit)

  expect_true(all(pred$DI_lwr <= pred$DI_hat))
  expect_true(all(pred$DI_hat <= pred$DI_upr))
})


test_that("nivel de confianca altera a largura do intervalo", {

  set.seed(987)

  d <- expand.grid(
    block = factor(1:6),
    trat = factor(c("A", "B")),
    time = 1:4
  )

  d$DI_ang <- 0.5 +
    0.05 * d$time +
    ifelse(d$trat == "B", 0.10, 0) +
    rnorm(nrow(d), 0, 0.03)

  gee_data <- infectionIndex:::prepare_gee_data(d)

  fit <- geepack::geeglm(
    DI_ang ~ trat * time,
    id = .parcela_id,
    data = gee_data,
    corstr = "independence",
    family = gaussian()
  )

  p90 <- infectionIndex:::make_pred_grid(d, fit, level = 0.90)
  p95 <- infectionIndex:::make_pred_grid(d, fit, level = 0.95)

  largura90 <- p90$DI_upr - p90$DI_lwr
  largura95 <- p95$DI_upr - p95$DI_lwr

  expect_equal(p90$DI_hat, p95$DI_hat, tolerance = 1e-12)
  expect_true(all(largura95 >= largura90))
})
