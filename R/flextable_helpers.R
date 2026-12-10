#' Build a flextable paragraph from a label with sub-/superscript markup
#'
#' `_{...}` becomes subscript, `^{...}` superscript, e.g. `"CH_{4} [m^{3}]"`.
#'
#' @param label_text Character scalar.
#' @return A flextable paragraph (see [flextable::as_paragraph()]).
#' @keywords internal
build_header_paragraph <- function(label_text) {
  # --- Split the label into markup and plain text -----------------------
  # Markup is "_" or "^" followed by {...}, e.g. "_{4}" or "^{-1}".
  # Example "CH_{4} [m^{3}]":
  #   markup_tokens  = "_{4}", "^{3}"
  #   plain_segments = "CH", " [m", "]"
  # Plain segments and markup tokens alternate: plain 1, markup 1,
  # plain 2, markup 2, ... (a plain segment can be "").
  markup_pattern <- "[_^]\\{[^}]*\\}"
  markup_matches <- gregexpr(markup_pattern, label_text)
  markup_tokens  <- regmatches(label_text, markup_matches)[[1]]
  plain_segments <- regmatches(label_text, markup_matches, invert = TRUE)[[1]]

  # --- Turn the pieces into formatted chunks, in their original order ---
  paragraph_chunks <- list()
  for (i in seq_along(plain_segments)) {
    # Plain text as a normal chunk (empty segments are skipped)
    if (nzchar(plain_segments[i])) {
      paragraph_chunks <- c(paragraph_chunks, list(flextable::as_chunk(plain_segments[i])))
    }
    # The markup token that follows this plain segment, if any:
    # strip "_{" / "^{" and "}", then format as sub- or superscript
    if (i <= length(markup_tokens)) {
      markup_content <- substr(markup_tokens[i], 3, nchar(markup_tokens[i]) - 1)
      format_chunk <- if (startsWith(markup_tokens[i], "_")) flextable::as_sub else flextable::as_sup
      paragraph_chunks <- c(paragraph_chunks, list(format_chunk(markup_content)))
    }
  }
  # as_paragraph() takes the chunks as separate arguments, so the list
  # is passed with do.call()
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
  # Label table or named vector -> named vector, one label per key
  header_labels <- dedupe_labels(header_labels)

  # Only columns that are in the table and have a label; all other
  # headers keep the column name
  columns_to_label <- intersect(names(header_labels), ft$col_keys)

  # Replace each header cell with the formatted label (compose() keeps
  # the cell, but swaps its content)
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
  # One key per row from all grouping columns, e.g. "A\r2024". "\r" is
  # used as separator because it never appears in real values, so
  # different groups can't end up with the same key.
  group_key <- do.call(paste, c(data[group_cols], sep = "\r"))

  # Compare each row with the next one: where the key changes, a group
  # ends. The last row gets NA as "next", so no line is drawn below the
  # table's last row (the table border is already there).
  next_key  <- c(group_key[-1], NA)
  last_row_of_group <- which(group_key != next_key)

  # Only one group -> nothing to separate
  if (length(last_row_of_group) == 0L) return(ft)

  # Grey line below the last row of each group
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
#' @param digits Optional number of decimals. If given, all double columns
#'   except `id_cols` are formatted with [fmt_num()] (decimal comma);
#'   missing values become empty cells. Integer columns (e.g. counts) are
#'   left as they are. Default `NULL`: no formatting.
#' @param bold_label Rows containing this text in any column are bold,
#'   e.g. the summary rows from [add_total()]. Default `"Total"`; `NULL`
#'   for none.
#' @return A flextable.
#' @examples
#' df <- data.frame(probe = c("A", "A", "B"), ch4 = c(55.1, 54.8, 56.2))
#' make_ft(df, labels = list(ch4 = "CH_{4} [%]"),
#'         id_cols = "probe", group_cols = "probe", digits = 1)
#' @export
make_ft <- function(data, labels = lab_labels, id_cols = NULL, group_cols = NULL,
                    digits = NULL, bold_label = "Total") {
  # ID columns that actually exist in data (others are ignored silently)
  left_cols <- intersect(id_cols, names(data))

  # Optional number formatting: decimal comma, fixed decimals, NA -> empty
  # cell. Only doubles: integers (counts) and ID columns stay as they are.
  if (!is.null(digits)) {
    data <- dplyr::mutate(
      data,
      dplyr::across(dplyr::where(is.double) & !dplyr::any_of(left_cols),
                    \(v) ifelse(is.na(v), "", fmt_num(v, digits)))
    )
  }

  # Table with formatted header labels (labels = NULL: raw column names)
  ft <- flextable::flextable(data)
  if (!is.null(labels)) ft <- apply_formatted_header_labels(ft, labels)

  # Standard look: font size 10 in the body; full page width with column
  # widths set by Word ("autofit"); everything centred
  ft <- ft |>
    flextable::fontsize(size = 10, part = "body") |>
    flextable::set_table_properties(layout = "autofit", width = 1) |>
    flextable::align(align = "center", part = "all")
  # ID columns (sample names etc.) read better left-aligned
  if (length(left_cols) > 0) {
    ft <- flextable::align(ft, j = left_cols, align = "left", part = "all")
  }
  # Optional lines between groups; skipped if a grouping column is missing
  if (length(group_cols) > 0 && all(group_cols %in% names(data))) {
    ft <- add_group_lines(ft, data, group_cols)
  }
  # Bold summary rows: every row with bold_label in any cell, e.g. the
  # "Total" rows from add_total()
  if (!is.null(bold_label) && nrow(data) > 0) {
    bold_rows <- which(apply(data == bold_label, 1, any, na.rm = TRUE))
    if (length(bold_rows) > 0) ft <- flextable::bold(ft, i = bold_rows)
  }
  ft
}
