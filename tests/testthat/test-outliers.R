test_that("auc_find_outliers identifica outlier superior por tratamento", {

  a <- data.frame(
    block = factor(rep(1:6, 2)),
    trat = factor(rep(c("A", "B"), each = 6)),
    AUC = c(
      1.00, 1.05, 1.10, 1.15, 1.20, 3.00,
      2.00, 2.05, 2.10, 2.15, 2.20, 2.25
    )
  )

  o <- infectionIndex:::auc_find_outliers(
    a, side = "upper"
  )

  expect_equal(nrow(o), 1L)
  expect_equal(as.character(o$trat), "A")
  expect_equal(as.character(o$block), "6")
  expect_equal(o$AUC, 3.00)
})


test_that("auc_find_outliers respeita upper e lower", {

  a <- data.frame(
    block = factor(1:7),
    trat = factor(rep("A", 7)),
    AUC = c(0.10, 1.00, 1.05, 1.10, 1.15, 1.20, 3.00)
  )

  upper <- infectionIndex:::auc_find_outliers(
    a, side = "upper"
  )

  lower <- infectionIndex:::auc_find_outliers(
    a, side = "lower"
  )

  both <- infectionIndex:::auc_find_outliers(
    a, side = "both"
  )

  expect_true(all(upper$AUC > 1.20))
  expect_true(all(lower$AUC < 1.00))
  expect_setequal(both$AUC, c(0.10, 3.00))
})


test_that("IQR zero nao produz falso outlier", {

  a <- data.frame(
    block = factor(1:6),
    trat = factor(rep("A", 6)),
    AUC = rep(1, 6)
  )

  o <- infectionIndex:::auc_find_outliers(a)

  expect_equal(nrow(o), 0L)
})


test_that("mode all retorna todos os outliers detectados", {

  a <- data.frame(
    block = factor(1:8),
    trat = factor(rep("A", 8)),
    AUC = c(0.10, 1.00, 1.05, 1.10, 1.15, 1.20, 1.25, 3.00)
  )

  detectados <- infectionIndex:::auc_find_outliers(a)

  escolhidos <- infectionIndex:::auc_pick_outliers_to_drop(
    a, mode = "all"
  )

  expect_equal(
    escolhidos[order(escolhidos$AUC), ],
    detectados[order(detectados$AUC), ]
  )
})


test_that("one_per_trat seleciona no maximo um outlier por tratamento", {

  a <- data.frame(
    block = factor(rep(1:8, 2)),
    trat = factor(rep(c("A", "B"), each = 8)),
    AUC = c(
      0.10, 1.00, 1.05, 1.10, 1.15, 1.20, 1.25, 3.00,
      4.00, 5.00, 5.05, 5.10, 5.15, 5.20, 5.25, 8.00
    )
  )

  escolhidos <- infectionIndex:::auc_pick_outliers_to_drop(
    a,
    side = "both",
    mode = "one_per_trat"
  )

  expect_true(all(table(escolhidos$trat) <= 1L))
  expect_equal(nrow(escolhidos), 2L)
})


test_that("one_per_trat usa desvio em relacao a mediana do proprio tratamento", {

  a <- data.frame(
    block = factor(rep(1:8, 2)),
    trat = factor(rep(c("A", "B"), each = 8)),
    AUC = c(
      0.10, 1.00, 1.05, 1.10, 1.15, 1.20, 1.25, 3.00,
      100.0, 100.1, 100.2, 100.3, 100.4, 100.5, 100.6, 105.0
    )
  )

  res <- infectionIndex:::auc_pick_outliers_to_drop(
    a,
    side = "both",
    mode = "one_per_trat"
  )

  A <- res[as.character(res$trat) == "A", ]
  B <- res[as.character(res$trat) == "B", ]

  expect_equal(A$AUC, 3.00)
  expect_equal(B$AUC, 105.0)
})


test_that("refit remove a parcela longitudinal inteira", {

  set.seed(123)

  d <- expand.grid(
    block = factor(1:6),
    trat = factor(c("A", "B", "C")),
    time = 1:4
  )

  d$DI <- 0.30 +
    0.04 * d$time +
    ifelse(d$trat == "B", 0.08, 0) +
    ifelse(d$trat == "C", 0.15, 0) +
    rnorm(nrow(d), 0, 0.02)

  d$DI_clip <- pmin(pmax(d$DI, 1e-6), 1 - 1e-6)
  d$DI_ang <- asin(sqrt(d$DI_clip))

  out <- list(
    di_por_tempo = d,
    meta = list(filtered = FALSE)
  )

  drop <- data.frame(
    trat = factor("B", levels = levels(d$trat)),
    block = factor("3", levels = levels(d$block)),
    AUC = 999
  )

  res <- infectionIndex:::refit_without_outlier_parcels(
    out,
    drop,
    corstr = "independence",
    progress_metric = "audps"
  )

  clean <- res$di_por_tempo

  # 18 parcelas x 4 tempos = 72 observacoes.
  # Remover uma parcela deve retirar exatamente 4 observacoes.
  expect_equal(nrow(clean), 68L)

  removida <- clean[
    as.character(clean$trat) == "B" &
    as.character(clean$block) == "3",
  ]

  expect_equal(nrow(removida), 0L)

  # As demais parcelas continuam completas.
  preparado <- infectionIndex:::prepare_gee_data(clean)
  tamanhos <- table(preparado$.parcela_id)

  expect_equal(length(tamanhos), 17L)
  expect_true(all(tamanhos == 4L))

  # O GEE refitado deve usar as mesmas 17 parcelas.
  expect_equal(
    length(res$gee_fit_com_interacao$geese$clusz),
    17L
  )
  expect_true(all(
    res$gee_fit_com_interacao$geese$clusz == 4L
  ))

  # Metadados devem registrar a filtragem.
  expect_true(res$meta$filtered)
  expect_equal(nrow(res$meta$dropped_parcels), 1L)
  expect_equal(as.character(res$meta$dropped_parcels$trat), "B")
  expect_equal(as.character(res$meta$dropped_parcels$block), "3")

  # O refit deve preservar e usar explicitamente AUDPS.
  expect_equal(res$meta$progress_metric, "audps")

  expect_true(all(c("AUC", "AUDPC", "AUDPS") %in%
                  names(res$auc$by_parcela)))

  expect_equal(
    res$auc$by_parcela$AUC,
    res$auc$by_parcela$AUDPS,
    tolerance = 1e-14
  )

  # AUDPC continua armazenado separadamente.
  expect_false(isTRUE(all.equal(
    res$auc$by_parcela$AUDPC,
    res$auc$by_parcela$AUDPS,
    tolerance = 1e-12
  )))
})


test_that("outlier detection and selection support explicit experimental units", {

  a <- data.frame(
    unit = paste0(rep(c("A", "B"), each = 6), rep(1:6, 2)),
    trat = factor(rep(c("A", "B"), each = 6)),
    AUC = c(
      1.0, 1.1, 1.2, 1.3, 1.4, 10.0,
      2.0, 2.1, 2.2, 2.3, 2.4, 2.5
    )
  )

  detected <- infectionIndex:::auc_find_outliers(a)
  selected <- infectionIndex:::auc_pick_outliers_to_drop(
    a, mode = "all"
  )

  expect_equal(nrow(detected), 1L)
  expect_equal(detected$unit, "A6")
  expect_equal(as.character(detected$trat), "A")
  expect_equal(detected$AUC, 10)
  expect_false("block" %in% names(detected))

  expect_equal(nrow(selected), 1L)
  expect_equal(selected$unit, "A6")
  expect_equal(as.character(selected$trat), "A")
  expect_false("block" %in% names(selected))
})


test_that("refit supports explicit experimental units without block", {

  d <- data.frame(
    unit = rep(c(paste0("A", 1:6), paste0("B", 1:6)), each = 3),
    trat = factor(rep(rep(c("A", "B"), each = 6), each = 3)),
    time = rep(1:3, 12)
  )

  d$DI <- c(
    rep(c(0.10, 0.20, 0.30), 5),
    c(0.70, 0.80, 0.90),
    rep(c(0.20, 0.35, 0.50), 6)
  )

  d$DI_clip <- pmin(pmax(d$DI, 1e-6), 1 - 1e-6)
  d$DI_ang <- asin(sqrt(d$DI_clip))

  out <- list(
    di_por_tempo = d,
    meta = list(filtered = FALSE)
  )

  drop <- data.frame(
    unit = "A6",
    trat = factor("A", levels = levels(d$trat)),
    AUC = 999
  )

  res <- infectionIndex:::refit_without_outlier_parcels(
    out,
    drop,
    corstr = "independence",
    progress_metric = "audpc"
  )

  clean <- res$di_por_tempo

  expect_equal(nrow(clean), 33L)
  expect_false("A6" %in% clean$unit)
  expect_equal(length(unique(clean$unit)), 11L)

  expect_equal(nrow(res$auc$by_parcela), 11L)
  expect_true("unit" %in% names(res$auc$by_parcela))
  expect_false("block" %in% names(res$auc$by_parcela))

  expect_equal(
    length(res$gee_fit_com_interacao$geese$clusz),
    11L
  )
  expect_true(all(res$gee_fit_com_interacao$geese$clusz == 3L))

  expect_true(res$meta$filtered)
  expect_equal(nrow(res$meta$dropped_parcels), 1L)
  expect_equal(res$meta$dropped_parcels$unit, "A6")
  expect_equal(as.character(res$meta$dropped_parcels$trat), "A")
  expect_false("block" %in% names(res$meta$dropped_parcels))
  expect_equal(res$meta$progress_metric, "audpc")
})


test_that("outlier detection supports factorial treatment combinations", {
  d <- expand.grid(
    cultivar = c("C1", "C2"),
    produto = c("P1", "P2"),
    rep = 1:6,
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )

  d$unit <- interaction(
    d$cultivar, d$produto, d$rep,
    drop = TRUE
  )

  d$AUC <- with(
    d,
    1 +
      0.5 * (cultivar == "C2") +
      0.3 * (produto == "P2") +
      0.05 * rep
  )

  idx <- with(
    d,
    cultivar == "C1" & produto == "P1" & rep == 6
  )
  d$AUC[idx] <- 5

  detected <- infectionIndex:::auc_find_outliers(
    d,
    factors = c("cultivar", "produto"),
    side = "both"
  )

  expect_equal(nrow(detected), 1L)
  expect_equal(as.character(detected$unit), "C1.P1.6")
  expect_equal(as.character(detected$cultivar), "C1")
  expect_equal(as.character(detected$produto), "P1")
  expect_equal(detected$AUC, 5)
  expect_false("block" %in% names(detected))
})


test_that("one_per_trat selects at most one outlier per factorial combination", {
  d <- expand.grid(
    cultivar = c("C1", "C2"),
    produto = c("P1", "P2"),
    rep = 1:6,
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )

  d$unit <- interaction(
    d$cultivar, d$produto, d$rep,
    drop = TRUE
  )

  d$AUC <- with(
    d,
    1 +
      0.5 * (cultivar == "C2") +
      0.3 * (produto == "P2") +
      0.05 * rep
  )

  idx1 <- with(
    d,
    cultivar == "C1" & produto == "P1" & rep == 6
  )
  idx2 <- with(
    d,
    cultivar == "C2" & produto == "P2" & rep == 6
  )

  d$AUC[idx1] <- 5
  d$AUC[idx2] <- 8

  selected <- infectionIndex:::auc_pick_outliers_to_drop(
    d,
    factors = c("cultivar", "produto"),
    side = "both",
    mode = "one_per_trat"
  )

  expect_equal(nrow(selected), 2L)
  expect_setequal(
    as.character(selected$unit),
    c("C1.P1.6", "C2.P2.6")
  )
  expect_true(all(table(selected$cultivar, selected$produto) <= 1L))
  expect_setequal(as.character(selected$cultivar), c("C1", "C2"))
  expect_setequal(as.character(selected$produto), c("P1", "P2"))
}) 


test_that("factorial refit removes exactly one experimental unit", {
  set.seed(123)

  d <- expand.grid(
    block = factor(1:4),
    cultivar = factor(c("C1", "C2")),
    produto = factor(c("P1", "P2")),
    time = 1:4,
    KEEP.OUT.ATTRS = FALSE
  )

  d$DI <- with(
    d,
    0.15 +
      0.015 * as.numeric(block) +
      0.04 * (cultivar == "C2") +
      0.06 * (produto == "P2") +
      0.05 * time +
      rnorm(nrow(d), 0, 0.005)
  )

  d$DI_clip <- pmin(pmax(d$DI, 1e-6), 1 - 1e-6)
  d$DI_ang <- asin(sqrt(d$DI_clip))

  out <- list(
    di_por_tempo = d,
    meta = list(filtered = FALSE)
  )

  drop <- data.frame(
    block = factor("3", levels = levels(d$block)),
    cultivar = factor("C2", levels = levels(d$cultivar)),
    produto = factor("P1", levels = levels(d$produto)),
    AUC = 999
  )

  res <- refit_without_outlier_parcels(
    out,
    drop,
    corstr = "independence",
    progress_metric = "audps",
    factors = c("cultivar", "produto")
  )

  clean <- res$di_por_tempo

  expect_equal(nrow(clean), 60L)

  removed <- clean[
    as.character(clean$block) == "3" &
      as.character(clean$cultivar) == "C2" &
      as.character(clean$produto) == "P1",
  ]
  expect_equal(nrow(removed), 0L)

  block3 <- clean[as.character(clean$block) == "3", ]
  tab3 <- with(block3, table(cultivar, produto))
  expect_equal(unname(tab3["C1", "P1"]), 4L)
  expect_equal(unname(tab3["C1", "P2"]), 4L)
  expect_equal(unname(tab3["C2", "P1"]), 0L)
  expect_equal(unname(tab3["C2", "P2"]), 4L)

  progress <- disease_progress_by_parcela(
    clean,
    factors = c("cultivar", "produto")
  )
  expect_equal(nrow(progress), 15L)

  expect_equal(
    length(res$gee_fit_com_interacao$geese$clusz),
    15L
  )
  expect_true(all(res$gee_fit_com_interacao$geese$clusz == 4L))
  expect_equal(nrow(res$predictions), 16L)

  expect_true(res$meta$filtered)
  expect_equal(res$meta$factors, c("cultivar", "produto"))
  expect_equal(nrow(res$meta$dropped_parcels), 1L)
  expect_equal(as.character(res$meta$dropped_parcels$block), "3")
  expect_equal(as.character(res$meta$dropped_parcels$cultivar), "C2")
  expect_equal(as.character(res$meta$dropped_parcels$produto), "P1")

  expect_true(all(c("AUC", "AUDPC", "AUDPS") %in%
                  names(res$auc$by_parcela)))
  expect_equal(nrow(res$auc$by_parcela), 15L)

  expect_s3_class(res$plots$pred_gee, 'ggplot')
  expect_s3_class(res$plots$auc_violin, 'ggplot')
  expect_s3_class(res$plots$heatmap, 'ggplot')

  expect_s3_class(res$auc$summary, 'data.frame')
  expect_equal(nrow(res$auc$summary), 4L)
  expect_equal(sum(res$auc$summary$n), 15L)
  expect_true(all(c('cultivar', 'produto', 'n', 'mean', 'sd', 'se', 'lwr', 'upr') %in%
                  names(res$auc$summary)))

  expect_null(res$auc$tests)
}) 
