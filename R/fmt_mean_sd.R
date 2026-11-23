#' Format a column as "mean ± sd"
#'
#' Summarises a numeric vector into one string, e.g. for
#' `dplyr::summarise(dplyr::across(dplyr::where(is.numeric), fmt_mean_sd))`.
#' Missing values are dropped first (like `na.rm = TRUE`). With no
#' non-missing value the result is `na`; with exactly one value only the
#' mean is returned (no sd).
#'
#' @param x Numeric vector.
#' @param digits,decimal.mark Passed to [fmt_num()].
#' @param sep Separator between mean and sd. Default `"\n± "`
#'   (line break, then "± ").
#' @param na String returned when `x` has no non-missing values.
#'   Default `"–"` (en dash); use `""` for an empty cell.
#' @return Character scalar.
#' @examples
#' fmt_mean_sd(c(1.2, 1.4, NA))
#' fmt_mean_sd(5)
#' fmt_mean_sd(NA_real_)
#' fmt_mean_sd(c(55.12, 54.8), digits = 1, sep = " ± ")
#' @export
fmt_mean_sd <- function(x, digits = 2, decimal.mark = ",",
                        sep = "\n± ", na = "–") {
  x <- x[!is.na(x)]
  if (length(x) == 0L) return(na)
  m <- fmt_num(mean(x), digits, decimal.mark)
  if (length(x) < 2L) return(m)
  paste0(m, sep, fmt_num(stats::sd(x), digits, decimal.mark))
}
