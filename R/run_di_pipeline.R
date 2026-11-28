#' Run disease intensity pipeline
#'
#' Analyzes disease intensity and progression from an XLSX workbook in long
#' or wide format. Computes the Czermainski or McKinney intensity index,
#' angular transformation, generalized estimating equation (GEE) models,
#' predictions, area under the disease progress curve (AUDPC) or area under
#' the disease progress stairs (AUDPS), outlier detection, and sensitivity
#' analysis with optional refitting.
#'
#' The design may contain one or several treatment factors. Experimental
#' units are identified by `unit`; when absent, this identifier is derived
#' from `block` and the combination of columns specified in `factors`.
#'
#' @param excel_file Path to the `.xlsx` workbook.
#' @param sheet_prefer Preferred worksheet name; automatically detected if `NULL`.
#' @param index Disease intensity index: `"czermainski"` (default) or
#'   `"mckinney"`.
#' @param corstr GEE working correlation structure: `"ar1"`,
#'   `"exchangeable"`, `"independence"`, or `"unstructured"`.
#' @param progress_metric Disease progression metric used for summaries,
#'   outlier detection, and subsequent analyses: `"audpc"` (default) or `"audps"`.
#' @param outdir Output directory for CSV, PNG, and RDS files. Must be
#'   explicitly provided when `save_outputs = TRUE`.
#' @param save_outputs Logical. If `TRUE`, writes analysis results to disk.
#'   Defaults to `FALSE`; no files are written by default.
#' @param outlier_action Action for detected outliers: `"flag"` (default)
#'   marks them, while `"remove_all"` performs a sensitivity analysis after
#'   their removal.
#' @param factors Character vector naming treatment-factor columns.
#'   The default `"trat"` preserves the single-factor interface.
#'   For factorial designs, for example, use `c("cultivar", "produto")`.
#'
#' @return A list with `out` (analysis of the complete data), `out_clean`
#'   (sensitivity-analysis refit when outliers are removed), and `outliers`
#'   (information on detected and optionally removed experimental units).
#'   For legacy single-factor designs, nonparametric tests associated with
#'   the progression metric are also provided. These tests are not
#'   automatically computed for multiple treatment factors.
#' @export
run_di_pipeline <- function(excel_file,
                            sheet_prefer = NULL,
                            index = c("czermainski","mckinney"),
                            corstr = c("ar1","exchangeable","independence","unstructured"),
                            progress_metric = c("audpc","audps"),
                            outdir = NULL,
                            save_outputs = FALSE,
                            outlier_action = c("flag","remove_all"),
                            factors = "trat") {
  corstr <- match.arg(corstr)
  index <- match.arg(index)
  progress_metric <- match.arg(progress_metric)
  outlier_action <- match.arg(outlier_action)

  if (isTRUE(save_outputs) &&
      (is.null(outdir) || !is.character(outdir) || length(outdir) != 1L ||
       is.na(outdir) || !nzchar(trimws(outdir)))) {
    stop("Provide a valid outdir when save_outputs = TRUE.", call. = FALSE)
  }

  df_long <- make_long_from_workbook(excel_file, sheet_prefer, factors = factors)

  # ==== DI + transformacao ====
  cls_num <- parse_num(df_long$class)
  if (all(is.na(cls_num))) {
    lv <- sort(unique(as.character(df_long$class)))
    stopifnot(length(lv) >= 2)
    map <- stats::setNames(seq_along(lv)-1, lv)
    cls_num <- unname(map[as.character(df_long$class)])
  }
  df_long$class_num <- as.numeric(cls_num)
  K <- max(df_long$class_num, na.rm = TRUE)
  if (!is.finite(K) || K < 1) stop(sprintf("Invalid K (%s). Check the classes in the worksheet.", K))

  df_long <- normalize_factors(df_long, factors = factors)

  if ("unit" %in% names(df_long)) {
    group_vars <- c(
      "unit",
      if ("block" %in% names(df_long)) "block",
      factors,
      "time"
    )
  } else if ("block" %in% names(df_long)) {
    group_vars <- c("block", factors, "time")
  } else {
    stop(
      paste0(
        "The experimental unit could not be identified. ",
        "Provide a 'unit' column, or provide 'block' so that ",
        "the unit can be derived from block x treatment-factor combination."
      ),
      call. = FALSE
    )
  }

  di_por_tempo <- df_long |>
    dplyr::group_by(
      dplyr::across(dplyr::all_of(group_vars))
    ) |>
    dplyr::summarize(
      DI = compute_DI_group(
        dplyr::pick(dplyr::everything()),
        K,
        index = index
      ),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      DI_clip = pmin(pmax(DI, 1e-6), 1 - 1e-6),
      DI_ang = asin(sqrt(DI_clip))
    )

  # ==== GEE + comparacao Wald ====
  corstr_val <- match.arg(
    tolower(corstr),
    c("ar1","exchangeable","independence","unstructured")
  )

  gee_res <- gee_di(
    di_por_tempo,
    corstr = corstr_val,
    do_anova = TRUE,
    factors = factors
  )

  gee0 <- gee_res$gee0
  gee1 <- gee_res$gee1
  comp_gee <- gee_res$comp
  pred_grid <- gee_res$predictions

  # Compara estruturas de correlacao mantendo
  # a mesma estrutura fatorial da media.
  qic_comparison <- compare_gee_corstr(
    di_por_tempo,
    criterion = "QIC",
    factors = factors
  )

  # ==== Predicoes + graficos ====
  p_pred <- plot_gee_predictions(
    pred_grid,
    factors = factors
  )

  # ==== AUDPC/AUDPS + testes + graficos ====
  auc_tbl <- disease_progress_by_parcela(
    di_por_tempo,
    factors = factors
  ) |>
    select_progress_metric(progress_metric)

  auc_sum <- summary_auc_by_trat(
    auc_tbl,
    factors = factors
  )

  # O teste robusto legado permanece restrito ao caso
  # unifatorial com o fator historicamente denominado trat.
  if (length(factors) == 1L && identical(factors, "trat")) {
    auc_tst <- test_auc_robust(auc_tbl)
  } else {
    auc_tst <- NULL
  }

  p_violin <- violin_auc(
    auc_tbl,
    auc_sum,
    progress_metric = progress_metric,
    factors = factors
  )

  p_heat <- heatmap_di(
    di_por_tempo,
    factors = factors
  )

  out <- list(
    di_por_tempo = di_por_tempo,
    gee_fit_sem_interacao = gee0,
    gee_fit_com_interacao = gee1,
    interaction_test = comp_gee,
    qic_comparison = qic_comparison$comparison,
    predictions = pred_grid,
    plots = list(pred_gee = p_pred, auc_violin = p_violin, heatmap = p_heat),
    auc = list(by_parcela = auc_tbl, summary = auc_sum, tests = auc_tst),
    meta = list(excel_file = excel_file, sheet_used = attr(df_long, "source_sheet"),
                format_used = attr(df_long, "format"), K = K,
                corstr = corstr_val, index = index,
                progress_metric = progress_metric, factors = factors)
  )

  # ==== Outliers da metrica de progresso + refit ====
  o_all <- auc_find_outliers(out$auc$by_parcela, factors = factors)

  if (outlier_action == "remove_all" && nrow(o_all) > 0L) {
    to_drop <- o_all
    out_clean <- refit_without_outlier_parcels(
      out,
      to_drop,
      corstr = corstr_val,
      factors = factors,
      progress_metric = progress_metric
    )
  } else {
    to_drop <- o_all[0, , drop = FALSE]
    out_clean <- out
  }

  out$meta$outlier_action <- outlier_action
  out$meta$n_outliers_flagged <- nrow(o_all)
  out$meta$n_outliers_removed <- 0L

  out_clean$meta$outlier_action <- outlier_action
  out_clean$meta$n_outliers_flagged <- nrow(o_all)
  out_clean$meta$n_outliers_removed <- nrow(to_drop)

  # ==== emmeans (contrastes e tendencias) ====
  V <- try(stats::vcov(out_clean$gee_fit_com_interacao), silent = TRUE)
  okV <- !inherits(V, "try-error") && is.matrix(V)

  factor_spec <- paste(factors, collapse = " * ")

  emm_formula <- stats::as.formula(
    paste("~", factor_spec, "| time")
  )

  trend_formula <- stats::as.formula(
    paste("~", factor_spec)
  )

  emm_time <- try(
    emmeans::emmeans(
      out_clean$gee_fit_com_interacao,
      emm_formula,
      vcov. = if (okV) V else NULL
    ),
    silent = TRUE
  )

  pairs_time <- if (!inherits(emm_time, "try-error")) {
    try(emmeans::contrast(
  emm_time,
  method = "pairwise",
  adjust = "tukey"
), silent = TRUE)
  } else {
    NULL
  }

  trends <- try(
    emmeans::emtrends(
      out_clean$gee_fit_com_interacao,
      trend_formula,
      var = "time",
      vcov. = if (okV) V else NULL
    ),
    silent = TRUE
  )

  pairs_trends <- if (!inherits(trends, "try-error")) {
    try(emmeans::contrast(
  trends,
  method = "pairwise",
  adjust = "tukey"
), silent = TRUE)
  } else {
    NULL
  }

  # Data.frames, quando disponiveis
  emm_time_df <- if (!inherits(emm_time, "try-error")) {
    as.data.frame(emm_time)
  } else {
    NULL
  }

  pairs_time_df <- if (!is.null(pairs_time) &&
                       !inherits(pairs_time, "try-error")) {
    as.data.frame(pairs_time)
  } else {
    NULL
  }

  trends_df <- if (!inherits(trends, "try-error")) {
    as.data.frame(trends)
  } else {
    NULL
  }

  pairs_trends_df <- if (!is.null(pairs_trends) &&
                         !inherits(pairs_trends, "try-error")) {
    as.data.frame(pairs_trends)
  } else {
    NULL
  }

  # Grafico das tendencias temporais
  p_trends <- NULL

  if (!is.null(trends_df) &&
      all(c(factors, "time.trend", "lower.CL", "upper.CL") %in%
          names(trends_df))) {

    trend_x <- factors[1L]

    p_trends <- ggplot2::ggplot(
      trends_df,
      ggplot2::aes(
        x = .data[[trend_x]],
        y = time.trend
      )
    ) +
      ggplot2::geom_point(size = 3) +
      ggplot2::geom_errorbar(
        ggplot2::aes(ymin = lower.CL, ymax = upper.CL),
        width = 0.15
      )

    if (length(factors) > 1L) {
      facet_formula <- stats::as.formula(
        paste("~", paste(factors[-1L], collapse = " + "))
      )

      p_trends <- p_trends +
        ggplot2::facet_wrap(facet_formula)
    }

    p_trends <- p_trends +
      ggplot2::theme_minimal() +
      ggplot2::labs(
        title = "Temporal trends (GEE + emmeans)",
        y = "Slope (angular scale)",
        x = factors[1L]
      )
  }

  # Anexar resultados ao objeto
  out_clean$emmeans <- list(
    emm_time = if (!inherits(emm_time, "try-error")) emm_time else NULL,
    pairs_time = if (!is.null(pairs_time) &&
                    !inherits(pairs_time, "try-error")) pairs_time else NULL,
    trends = if (!inherits(trends, "try-error")) trends else NULL,
    pairs_trends = if (!is.null(pairs_trends) &&
                      !inherits(pairs_trends, "try-error")) pairs_trends else NULL,
    emm_time_df = emm_time_df,
    pairs_time_df = pairs_time_df,
    trends_df = trends_df,
    pairs_trends_df = pairs_trends_df
  )

  out_clean$plots$trends <- p_trends

  out_clean$meta$emm_time_n <- if (!is.null(emm_time_df)) {
    nrow(emm_time_df)
  } else {
    NA_integer_
  }

  out_clean$meta$trends_n <- if (!is.null(trends_df)) {
    nrow(trends_df)
  } else {
    NA_integer_
  }

  # ==== Exportacoes ====
  if (isTRUE(save_outputs)) {
    if (!dir.exists(outdir)) dir.create(outdir, recursive = TRUE)
    readr::write_csv(out$auc$by_parcela, file.path(outdir, "auc_by_parcela.csv"))
    readr::write_csv(out$auc$summary,    file.path(outdir, "auc_summary.csv"))
      # Exportar emmeans/trends se existirem
  if (!is.null(emm_time_df))       readr::write_csv(emm_time_df,       file.path(outdir, "emm_time_angular.csv"))
  if (!is.null(pairs_time_df))     readr::write_csv(pairs_time_df,     file.path(outdir, "pairs_time_tukey_angular.csv"))
  if (!is.null(trends_df))         readr::write_csv(trends_df,         file.path(outdir, "trends_time_by_trat_angular.csv"))
  if (!is.null(pairs_trends_df))   readr::write_csv(pairs_trends_df,   file.path(outdir, "pairs_trends_tukey_angular.csv"))

  if (!is.null(out_clean$plots$trends)) {
    ggplot2::ggsave(filename = file.path(outdir, "trends.png"),
                    plot = out_clean$plots$trends, width = 7, height = 5, dpi = 300)
  }

    if (!is.null(out$auc$tests) && !is.null(out$auc$tests$pairs)) readr::write_csv(out$auc$tests$pairs, file.path(outdir, "auc_pairs_wilcoxon_holm.csv"))
    ggplot2::ggsave(filename = file.path(outdir, "gee_pred.png"),   plot = out$plots$pred_gee,   width = 8, height = 5, dpi = 300)
    ggplot2::ggsave(filename = file.path(outdir, "auc_violin.png"), plot = out$plots$auc_violin, width = 7, height = 5, dpi = 300)
    ggplot2::ggsave(filename = file.path(outdir, "heatmap_DI.png"), plot = out$plots$heatmap,    width = 7, height = 5, dpi = 300)
    saveRDS(out,       file.path(outdir, "analysis_object.rds"))
    saveRDS(out_clean, file.path(outdir, "analysis_object_clean.rds"))
  }

  invisible(list(out = out, out_clean = out_clean, outliers = list(detected = o_all, dropped = to_drop)))
}
