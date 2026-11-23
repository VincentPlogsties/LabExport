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

#' Build a flextable paragraph from a label with sub-/superscript markup
#'
#' `_{...}` becomes subscript, `^{...}` superscript, e.g. `"CH_{4} [m^{3}]"`.
#'
#' @param label_text Character scalar.
#' @return A flextable paragraph (see [flextable::as_paragraph()]).
#' @keywords internal
build_header_paragraph <- function(label_text) {
  markup_pattern <- "[_^]\\{[^}]*\\}"
  markup_matches <- gregexpr(markup_pattern, label_text)
  markup_tokens  <- regmatches(label_text, markup_matches)[[1]]
  plain_segments <- regmatches(label_text, markup_matches, invert = TRUE)[[1]]

  paragraph_chunks <- list()
  for (i in seq_along(plain_segments)) {
    if (nzchar(plain_segments[i])) {
      paragraph_chunks <- c(paragraph_chunks, list(flextable::as_chunk(plain_segments[i])))
    }
    if (i <= length(markup_tokens)) {
      markup_content <- substr(markup_tokens[i], 3, nchar(markup_tokens[i]) - 1)
      format_chunk <- if (startsWith(markup_tokens[i], "_")) flextable::as_sub else flextable::as_sup
      paragraph_chunks <- c(paragraph_chunks, list(format_chunk(markup_content)))
    }
  }
  do.call(flextable::as_paragraph, paragraph_chunks)
}

#' Apply header labels with sub-/superscript markup
#'
#' @param ft A flextable.
#' @param header_labels Label table with columns `key` and `label` (see
#'   [lab_labels]) or a named character vector (`_{}` = subscript, `^{}` = superscript).
#'   Columns not in `ft` are ignored. If a key occurs more than once, the
#'   last entry is used (same rule as [lookup_labels()]).
#' @return The modified flextable.
#' @export
apply_formatted_header_labels <- function(ft, header_labels) {
  header_labels <- dedupe_labels(header_labels)
  columns_to_label <- intersect(names(header_labels), ft$col_keys)
  for (column_key in columns_to_label) {
    ft <- flextable::compose(
      ft, j = column_key, part = "header",
      value = build_header_paragraph(header_labels[[column_key]])
    )
  }
  ft
}

#' Draw a horizontal line after each group
#'
#' @param ft A flextable built from `data`.
#' @param data The data frame used for `ft` (sorted by `group_cols`).
#' @param group_cols Character vector of grouping columns.
#' @return The modified flextable.
#' @export
add_group_lines <- function(ft, data, group_cols) {
  group_key <- do.call(paste, c(data[group_cols], sep = "\r"))
  next_key  <- c(group_key[-1], NA)
  last_row_of_group <- which(group_key != next_key)
  if (length(last_row_of_group) == 0L) return(ft)
  flextable::hline(
    ft, i = last_row_of_group, part = "body",
    border = officer::fp_border(color = "grey40", width = 1)
  )
}

#' Create a standard report flextable
#'
#' Autofit layout, font size 10, centred values; ID columns left-aligned.
#'
#' @param data A data frame.
#' @param labels Named header labels, see [apply_formatted_header_labels()].
#'   Defaults to [lab_labels]; use `NULL` for raw column names.
#' @param id_cols Optional character vector of columns to left-align.
#' @param group_cols Optional character vector; a line is drawn after
#'   each group, see [add_group_lines()].
#' @return A flextable.
#' @examples
#' df <- data.frame(probe = c("A", "A", "B"), ch4 = c(55.1, 54.8, 56.2))
#' make_ft(df, labels = list(ch4 = "CH_{4} [%]"),
#'         id_cols = "probe", group_cols = "probe")
#' @export
make_ft <- function(data, labels = lab_labels, id_cols = NULL, group_cols = NULL) {
  left_cols <- intersect(id_cols, names(data))
  ft <- flextable::flextable(data)
  if (!is.null(labels)) ft <- apply_formatted_header_labels(ft, labels)
  ft <- ft |>
    flextable::fontsize(size = 10, part = "body") |>
    flextable::set_table_properties(layout = "autofit", width = 1) |>
    flextable::align(align = "center", part = "all")
  if (length(left_cols) > 0) {
    ft <- flextable::align(ft, j = left_cols, align = "left", part = "all")
  }
  if (length(group_cols) > 0 && all(group_cols %in% names(data))) {
    ft <- add_group_lines(ft, data, group_cols)
  }
  ft
}
