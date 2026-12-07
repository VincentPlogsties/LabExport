#' Format numbers with a fixed number of decimals
#'
#' @param x Numeric vector.
#' @param digits Number of decimal places. Default `2`.
#' @param decimal.mark Decimal separator. Default `","`.
#' @return Character vector.
#' @examples
#' fmt_num(c(1.234, 10))
#' @export
fmt_num <- function(x, digits = 2, decimal.mark = ",") {
  formatC(x, format = "f", digits = digits, decimal.mark = decimal.mark)
}
