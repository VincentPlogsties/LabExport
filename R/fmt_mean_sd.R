#' Summarise a column as "mean ± sd" or "mean (min-max)"
#'
#' Turn a numeric vector into one formatted string, e.g. for
#' `dplyr::summarise(dplyr::across(dplyr::where(is.numeric), fmt_mean_sd))`.
#' Missing values are dropped first (like `na.rm = TRUE`). With no
#' non-missing value the result is `na`; with exactly one value only the
#' mean is returned.
#'
#' * `fmt_mean_sd()`:   `"55,10\n± 0,80"`
#' * `fmt_mean_span()`: `"55,10\n(54,30-55,90)"`
#'
#' @param x Numeric vector.
#' @param digits,decimal.mark Passed to [fmt_num()].
#' @param sep Separator between the mean and the spread. Default
#'   `"\n± "` for `fmt_mean_sd()` and `"\n"` for `fmt_mean_span()`.
#' @param na String returned when `x` has no non-missing values.
#'   Default `"–"` (en dash); use `""` for an empty cell.
#' @return Character scalar.
#' @examples
#' fmt_mean_sd(c(1.2, 1.4, NA))
#' fmt_mean_sd(5)
#' fmt_mean_sd(NA_real_)
#' fmt_mean_sd(c(55.12, 54.8), digits = 1, sep = " ± ")
#' fmt_mean_span(c(54.3, 55.1, 55.9), digits = 1)
#' @export
fmt_mean_sd <- function(x, digits = 2, decimal.mark = ",",
                        sep = "\n\u00B1 ", na = "\u2013") {
  x <- x[!is.na(x)]
  if (length(x) == 0L) return(na)
  m <- fmt_num(mean(x), digits, decimal.mark)
  if (length(x) < 2L) return(m)
  paste0(m, sep, fmt_num(stats::sd(x), digits, decimal.mark))
}

#' @rdname fmt_mean_sd
#' @export
fmt_mean_span <- function(x, digits = 2, decimal.mark = ",",
                          sep = "\n", na = "\u2013") {
  x <- x[!is.na(x)]
  if (length(x) == 0L) return(na)
  m <- fmt_num(mean(x), digits, decimal.mark)
  if (length(x) < 2L) return(m)
  paste0(m, sep, "(", fmt_num(min(x), digits, decimal.mark), "-",
         fmt_num(max(x), digits, decimal.mark), ")")
}
