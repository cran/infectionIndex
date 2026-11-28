## ----setup, message=FALSE, warning=FALSE--------------------------------------
library(infectionIndex)

example_file <- system.file(
  "extdata",
  "example_long_data.xlsx",
  package = "infectionIndex"
)

if (!nzchar(example_file)) {
  example_file <- file.path(
    "..",
    "inst",
    "extdata",
    "example_long_data.xlsx"
  )
}

example_file <- normalizePath(
  example_file,
  mustWork = TRUE
)

example_file

## ----pipeline_czermainski, message=TRUE, warning=FALSE------------------------
res_ex1 <- run_di_pipeline(
  excel_file = example_file,
  index = "czermainski",
  corstr = "ar1",
  progress_metric = "audpc",
  save_outputs = FALSE,
  outlier_action = "flag"
)

## ----results_czermainski, message=FALSE, warning=FALSE------------------------
nrow(res_ex1$out$auc$by_parcela)
nrow(res_ex1$out$auc$summary)
nrow(res_ex1$out$predictions)
nrow(res_ex1$outliers$detected)
res_ex1$out$interaction_test

## ----pipeline_mckinney, message=TRUE, warning=FALSE---------------------------
res_ex2 <- run_di_pipeline(
  excel_file = example_file,
  index = "mckinney",
  corstr = "independence",
  progress_metric = "audpc",
  save_outputs = FALSE,
  outlier_action = "flag"
)

## ----results_mckinney, message=FALSE, warning=FALSE---------------------------
nrow(res_ex2$out$auc$by_parcela)
nrow(res_ex2$out$auc$summary)
nrow(res_ex2$out$predictions)
nrow(res_ex2$outliers$detected)
res_ex2$out$interaction_test

