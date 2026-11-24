#' Save several flextables into one Word file
#'
#' Each table starts on a new page, optionally with its name as a
#' heading, and can have its own page orientation.
#'
#' @param tables A named list of flextables; names are used as headings.
#' @param file File name, e.g. `"analytik.docx"`.
#' @param dir Output directory (created if needed). Default `"."`.
#' @param orientation `"portrait"` or `"landscape"` for all tables, or a
#'   named list/vector with one entry per table name.
#' @param titles Add each table name as a "heading 1"? Default `TRUE`.
#' @param date Prefix the file name with today's date (`YYYYMMDD_`)?
#'   Default `TRUE`.
#' @return The file path, invisibly.
#' @examples
#' tabs <- list(Klein = make_ft(head(mtcars[, 1:3])),
#'              Breit = make_ft(head(mtcars)))
#' f <- save_tables_docx(tabs, "beispiel.docx", dir = tempdir(),
#'                       orientation = list(Klein = "portrait",
#'                                          Breit = "landscape"))
#' @export
save_tables_docx <- function(tables, file, dir = ".", orientation = "portrait",
                             titles = TRUE, date = TRUE) {
  if (!is.list(tables) || inherits(tables, "flextable") || is.null(names(tables))) {
    stop("`tables` must be a named list of flextables, ",
         "e.g. list(Ergebnisse = ft).", call. = FALSE)
  }
  single <- length(orientation) == 1L && is.null(names(orientation))
  if (!single) {
    missing_orient <- setdiff(names(tables), names(orientation))
    if (length(missing_orient) > 0) {
      stop("No orientation for: ", paste(missing_orient, collapse = ", "),
           call. = FALSE)
    }
  }

  doc <- officer::read_docx()
  for (i in seq_along(tables)) {
    name <- names(tables)[i]
    orient <- if (single) orientation else orientation[[name]]
    sec <- officer::prop_section(
      page_size = officer::page_size(orient = orient), type = "nextPage"
    )
    if (titles) doc <- officer::body_add_par(doc, name, style = "heading 1")
    doc <- flextable::body_add_flextable(doc, tables[[i]])
    doc <- if (i < length(tables)) {
      officer::body_end_block_section(doc, officer::block_section(sec))
    } else {
      officer::body_set_default_section(doc, sec)  # avoids blank last page
    }
  }

  if (date) file <- paste0(format(Sys.Date(), "%Y%m%d"), "_", file)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(dir, file)
  print(doc, target = path)
  message("DOCX written: ", path)
  invisible(path)
}
