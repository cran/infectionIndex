normalize_factors <- function(data, factors = "trat") {
  if (!is.data.frame(data)) {
    stop("`data` must be a data frame.", call. = FALSE)
  }

  if (is.null(factors) || length(factors) < 1L) {
    stop("At least one treatment factor must be supplied.", call. = FALSE)
  }

  factors <- unique(as.character(factors))

  if (anyNA(factors) || any(!nzchar(trimws(factors)))) {
    stop("Factor names cannot be missing or empty.", call. = FALSE)
  }

  missing_factors <- setdiff(factors, names(data))

  if (length(missing_factors) > 0L) {
    stop(
      "Treatment factor column(s) not found: ",
      paste(missing_factors, collapse = ", "),
      ".",
      call. = FALSE
    )
  }

  for (nm in factors) {
    if (anyNA(data[[nm]])) {
      stop(
        "Treatment factor `", nm, "` contains missing values.",
        call. = FALSE
      )
    }

    data[[nm]] <- factor(data[[nm]])

  }

  attr(data, "treatment_factors") <- factors
  data
}


build_factorial_formula <- function(
  factors = "trat",
  response = "DI_ang",
  time = "time",
  include_factorial_time = TRUE
) {
  factors <- unique(as.character(factors))

  if (length(factors) < 1L ||
      anyNA(factors) ||
      any(!nzchar(trimws(factors)))) {
    stop("At least one valid treatment factor must be supplied.",
         call. = FALSE)
  }

  if (length(response) != 1L || is.na(response) || !nzchar(response)) {
    stop("`response` must be a single non-empty column name.",
         call. = FALSE)
  }

  if (length(time) != 1L || is.na(time) || !nzchar(time)) {
    stop("`time` must be a single non-empty column name.",
         call. = FALSE)
  }

  factor_term <- paste(factors, collapse = " * ")

  rhs <- if (isTRUE(include_factorial_time)) {
    paste(factor_term, "*", time)
  } else {
    paste(factor_term, "+", time)
  }

  stats::as.formula(
    paste(response, "~", rhs),
    env = parent.frame()
  )
} 
