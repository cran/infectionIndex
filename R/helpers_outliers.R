#' @keywords internal
auc_find_outliers <- function(auc_tbl, k = 1.5,
                              side = c('both', 'upper', 'lower'),
                              factors = 'trat') {

  side <- match.arg(side)

  required <- c(factors, 'AUC')
  missing_cols <- setdiff(required, names(auc_tbl))

  if (length(missing_cols) > 0L) {
    stop(
      'Missing required column(s): ',
      paste(missing_cols, collapse = ', '),
      call. = FALSE
    )
  }

  df <- add_parcela_id(auc_tbl, factors = factors)

  id_cols <- unique(c(
    intersect(c('block', 'unit'), names(df)),
    factors
  ))

  df |>
    dplyr::group_by(dplyr::across(dplyr::all_of(factors))) |>
    dplyr::mutate(
      Q1 = stats::quantile(AUC, 0.25, na.rm = TRUE),
      Q3 = stats::quantile(AUC, 0.75, na.rm = TRUE),
      IQR = Q3 - Q1,
      low = Q1 - k * IQR,
      up = Q3 + k * IQR,
      is_o = dplyr::case_when(
        IQR == 0 ~ FALSE,
        side == 'both' ~ (AUC < low | AUC > up),
        side == 'upper' ~ (AUC > up),
        side == 'lower' ~ (AUC < low)
      )
    ) |>
    dplyr::filter(is_o) |>
    dplyr::select(
      tidyselect::all_of(id_cols),
      AUC
    ) |>
    dplyr::ungroup()
}

#' @keywords internal
auc_pick_outliers_to_drop <- function(
    auc_tbl,
    side = 'both',
    mode = c('one_per_trat', 'all'),
    factors = 'trat') {

  mode <- match.arg(mode)

  o <- auc_find_outliers(
    auc_tbl,
    side = side,
    factors = factors
  )

  if (nrow(o) == 0L) {
    return(o)
  }

  if (mode == 'all') {
    return(o)
  }

  df <- add_parcela_id(auc_tbl, factors = factors)

  id_cols <- unique(c(
    intersect(c('block', 'unit'), names(df)),
    factors
  ))

  df <- df |>
    dplyr::group_by(dplyr::across(dplyr::all_of(factors))) |>
    dplyr::mutate(
      med = stats::median(AUC, na.rm = TRUE),
      dev = abs(AUC - med)
    ) |>
    dplyr::ungroup()

  join_cols <- c(id_cols, 'AUC')

  df |>
    dplyr::semi_join(o, by = join_cols) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(factors))) |>
    dplyr::arrange(dplyr::desc(dev), .by_group = TRUE) |>
    dplyr::slice(1) |>
    dplyr::ungroup() |>
    dplyr::select(
      tidyselect::all_of(id_cols),
      AUC
    )
}

refit_without_outlier_parcels <- function(
    out,
    drop_tbl,
    corstr = 'ar1',
    progress_metric = c('audpc', 'audps'),
    factors = 'trat') {

  stopifnot(is.list(out), 'di_por_tempo' %in% names(out))
  progress_metric <- match.arg(progress_metric)
  di <- out$di_por_tempo

  required <- c(factors, 'time', 'DI', 'DI_clip', 'DI_ang')
  missing_cols <- setdiff(required, names(di))

  if (length(missing_cols) > 0L) {
    stop(
      'Missing required column(s): ',
      paste(missing_cols, collapse = ', '),
      call. = FALSE
    )
  }

  if (is.null(drop_tbl) || nrow(drop_tbl) == 0L) {
    warning("Empty drop_tbl: returning the original 'out' object.")
    return(out)
  }

  di_id <- add_parcela_id(di, factors = factors)
  drop_id <- add_parcela_id(drop_tbl, factors = factors)

  di_id <- dplyr::mutate(
    di_id,
    .unit_key = as.character(.unit_id)
  )

  drop_id <- dplyr::mutate(
    drop_id,
    .unit_key = as.character(.unit_id)
  )

  di_clean <- di_id |>
    dplyr::anti_join(
      dplyr::distinct(drop_id, .unit_key),
      by = '.unit_key'
    ) |>
    dplyr::select(-.unit_id, -.parcela_id, -.unit_key)

  if (length(unique(di_clean$time)) < 2L) {
    stop('Fewer than two time points remain after filtering.', call. = FALSE)
  }

  bad_factors <- factors[
    vapply(
      factors,
      function(nm) {
        nlevels(droplevels(factor(di_clean[[nm]]))) < 2L
      },
      logical(1)
    )
  ]

  if (length(bad_factors) > 0L) {
    stop(
      'Apos filtragem, o(s) fator(es) ',
      paste(bad_factors, collapse = ', '),
      ' possui(em) menos de dois niveis observados.',
      call. = FALSE
    )
  }

  corstr_val <- match.arg(
    tolower(corstr),
    c('ar1', 'exchangeable', 'independence', 'unstructured')
  )

  gee_res <- gee_di(
    di_clean,
    corstr = corstr_val,
    do_anova = FALSE,
    factors = factors
  )

  gee0 <- gee_res$gee0
  gee1 <- gee_res$gee1
  pred_grid <- gee_res$predictions

  progress_tbl <- disease_progress_by_parcela(
    di_clean,
    factors = factors
  )

  auc_tbl <- select_progress_metric(
    progress_tbl,
    progress_metric
  )

  legacy_trat <- identical(as.character(factors), 'trat')

  sum_tbl <- summary_auc_by_trat(
    auc_tbl,
    factors = factors
  )

  if (legacy_trat) {
    tst <- test_auc_robust(auc_tbl)
  } else {
    tst <- NULL
  }

  p_violin <- violin_auc(
    auc_tbl,
    summary_tbl = sum_tbl,
    progress_metric = progress_metric,
    factors = factors
  )

  p_heat <- heatmap_di(
    di_clean,
    factors = factors
  )

  p_pred <- plot_gee_predictions(
    pred_grid,
    factors = factors,
    title = 'GEE (angular transformation) - excluding outlier experimental units'
  )

  id_cols <- unique(c(
    intersect(c('block', 'unit'), names(drop_tbl)),
    factors
  ))

  dropped_tbl <- drop_tbl |>
    dplyr::distinct(
      dplyr::across(tidyselect::all_of(id_cols))
    )

  meta_prev <- if ('meta' %in% names(out)) {
    out$meta
  } else {
    list()
  }

  list(
    di_por_tempo = di_clean,
    gee_fit_sem_interacao = gee0,
    gee_fit_com_interacao = gee1,
    predictions = pred_grid,
    plots = list(
      pred_gee = p_pred,
      auc_violin = p_violin,
      heatmap = p_heat
    ),
    auc = list(
      by_parcela = auc_tbl,
      summary = sum_tbl,
      tests = tst
    ),
    meta = utils::modifyList(
      meta_prev,
      list(
        filtered = TRUE,
        dropped_parcels = dropped_tbl,
        corstr = corstr_val,
        progress_metric = progress_metric,
        factors = factors
      )
    )
  )
}
