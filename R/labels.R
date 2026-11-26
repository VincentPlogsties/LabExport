#' Look up labels for column names
#'
#' @param cols Character vector of column names.
#' @param labels A label table with columns `key` and `label` (default
#'   [lab_labels]) or a named character vector. If a key occurs more than
#'   once, the last entry is used.
#' @return Named character vector, one label per `cols`; columns without
#'   a label keep their name.
#' @examples
#' lookup_labels(c("day", "unknown_col"))
#' lookup_labels("day", rbind(lab_labels, data.frame(group = NA, key = "day", label = "Day")))
#' @export
lookup_labels <- function(cols, labels = lab_labels) {
  labels <- dedupe_labels(labels)
  out <- ifelse(cols %in% names(labels), labels[cols], cols)
  stats::setNames(unname(out), cols)
}

#' Convert label markup to a plotmath expression
#'
#' `"CH_{4} [%]"` becomes `"CH"[4]*" [%]"`. Labels without markup are
#' returned unchanged as character.
#'
#' @param label Character scalar.
#' @return An expression, or `label` if it has no markup.
#' @keywords internal
markup_to_plotmath <- function(label) {
  pattern <- "[_^]\\{[^}]*\\}"
  if (!grepl(pattern, label)) return(label)
  quote_str <- function(x) paste0('"', gsub('(["\\\\])', "\\\\\\1", x), '"')
  m <- gregexpr(pattern, label)
  tokens <- regmatches(label, m)[[1]]
  plain  <- regmatches(label, m, invert = TRUE)[[1]]
  out <- ""
  for (i in seq_along(plain)) {
    if (nzchar(plain[i])) {
      out <- paste0(out, if (nzchar(out)) "*" else "", quote_str(plain[i]))
    }
    if (i <= length(tokens)) {
      if (!nzchar(out)) out <- '""'
      content <- quote_str(substr(tokens[i], 3, nchar(tokens[i]) - 1))
      out <- if (startsWith(tokens[i], "_")) {
        paste0(out, "[", content, "]")
      } else {
        paste0(out, "^", content)
      }
    }
  }
  parse(text = out)[[1]]
}

#' Label table or named vector -> named vector, last entry per key wins
#' @noRd
dedupe_labels <- function(labels) {
  if (is.null(labels)) return(character(0))
  if (is.data.frame(labels)) {
    labels <- stats::setNames(as.character(labels$label), labels$key)
  }
  labels <- unlist(labels)
  labels[!duplicated(names(labels), fromLast = TRUE)]
}

#' Prepare a label for a plot axis title
#'
#' Default: line breaks are removed (`"-\n"` dropped, `"\n"` -> space).
#' With `keep_linebreaks = TRUE` they are kept; labels with markup are then
#' stacked line by line with plotmath `atop()`, since plotmath has no
#' line breaks.
#' @noRd
plot_label <- function(label, keep_linebreaks = FALSE) {
  if (!keep_linebreaks) {
    label <- gsub("-\n", "", label, fixed = TRUE)
    label <- gsub("\n", " ", label, fixed = TRUE)
    return(markup_to_plotmath(label))
  }

  label_lines <- strsplit(label, "\n", fixed = TRUE)[[1]]
  has_markup  <- grepl("[_^]\\{[^}]*\\}", label)
  if (!has_markup || length(label_lines) < 2) {
    return(markup_to_plotmath(label))
  }

  line_exprs <- lapply(label_lines, markup_to_plotmath)
  stacked <- line_exprs[[length(line_exprs)]]
  for (i in rev(seq_len(length(line_exprs) - 1))) {
    stacked <- call("atop", line_exprs[[i]], stacked)
  }
  call("displaystyle", stacked)
}
