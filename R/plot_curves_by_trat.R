#' Plot treatment-specific curves over time
#'
#' @param data Data frame containing the columns `trat`, `time`, and `y`.
#' @return A ggplot object.
#' @export
plot_curves_by_trat <- function(data) {
  stopifnot(all(c('trat','time','y') %in% names(data)))
  ggplot2::ggplot(data, ggplot2::aes(x = .data$time, y = .data$y, color = .data$trat, group = .data$trat)) +
    ggplot2::geom_line() +
    ggplot2::geom_point() +
    ggplot2::labs(x = 'Time', y = 'Index/Response', color = 'Treatment') +
    ggplot2::theme_minimal()
}
