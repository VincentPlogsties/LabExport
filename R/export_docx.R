#' Export tables and plots to one Word file
#'
#' Each element starts on a new page, optionally with its name as a
#' heading, and can have its own page orientation. Elements can be
#' flextables, ggplot objects or paths to image files (e.g. PNGs from
#' [save_plot()]), mixed in one list.
#'
#' @param items A named list of flextables, ggplots and/or image file
#'   paths; names are used as headings.
#' @param file File name, e.g. `"analytik.docx"`.
#' @param dir Output directory (created if needed). Default `"."`.
#' @param orientation `"portrait"` or `"landscape"` for all elements, or
#'   a named list/vector with one entry per element name.
#' @param titles Add each element name as a "heading 1"? Default `TRUE`.
#' @param date Prefix the file name with today's date (`YYYYMMDD_`)?
#'   Default `TRUE`.
#' @param width,height Size of plots and images in cm. Default 15 x 10 cm,
#'   same as [save_plot()], so PNGs are not distorted. Fits a portrait A4
#'   page; tables are not affected.
#' @return The file path, invisibly.
#' @examples
#' tabs <- list(Klein = make_ft(head(mtcars[, 1:3])),
#'              Breit = make_ft(head(mtcars)),
#'              Plot  = line_plot(mtcars, "wt", "mpg"))
#' f <- export_docx(tabs, "beispiel.docx", dir = tempdir(),
#'                  orientation = list(Klein = "portrait",
#'                                     Breit = "landscape",
#'                                     Plot  = "portrait"))
#' @export
export_docx <- function(items, file, dir = ".", orientation = "portrait",
                        titles = TRUE, date = TRUE, width = 15, height = 10) {
  # --- Check the input --------------------------------------------------
  # items must be a named list. A single flextable or ggplot is itself a
  # list internally, so it is caught explicitly.
  if (!is.list(items) || inherits(items, "flextable") ||
      is_ggplot_object(items) || is.null(names(items))) {
    stop("`items` must be a named list, e.g. list(Ergebnisse = ft).",
         call. = FALSE)
  }
  # Classify each element once ("flextable", "ggplot", "image"); the loop
  # below uses this to choose the right officer function. Unknown
  # elements stop here with their names, before any page is written.
  item_types <- vapply(items, docx_item_type, character(1))
  if (any(item_types == "unknown")) {
    bad <- names(items)[item_types == "unknown"]
    stop("Not a flextable, ggplot or existing image file: ",
         paste(bad, collapse = ", "), call. = FALSE)
  }

  # Orientation: one unnamed value applies to all elements; otherwise
  # every element needs its own entry by name
  single <- length(orientation) == 1L && is.null(names(orientation))
  if (!single) {
    missing_orient <- setdiff(names(items), names(orientation))
    if (length(missing_orient) > 0) {
      stop("No orientation for: ", paste(missing_orient, collapse = ", "),
           call. = FALSE)
    }
  }

  # officer works in inches
  width_in  <- width / 2.54
  height_in <- height / 2.54

  # --- Build the document, one section per element ---------------------
  doc <- officer::read_docx()
  for (i in seq_along(items)) {
    name <- names(items)[i]

    # Page settings for this element; "nextPage" starts it on a new page
    orient <- if (single) orientation else orientation[[name]]
    sec <- officer::prop_section(
      page_size = officer::page_size(orient = orient), type = "nextPage"
    )

    # Optional heading with the element's name
    if (titles) doc <- officer::body_add_par(doc, name, style = "heading 1")

    # Add the element with the function that fits its type
    doc <- switch(item_types[[i]],
                  flextable = flextable::body_add_flextable(doc, items[[i]]),
                  ggplot    = officer::body_add_gg(doc, value = items[[i]],
                                                   width = width_in, height = height_in),
                  image     = officer::body_add_img(doc, src = items[[i]],
                                                    width = width_in, height = height_in)
    )

    # Close the section. In Word the page settings are stored at the END
    # of a section, so each element's orientation is set here. The last
    # element uses the document's default section instead of a new one,
    # otherwise Word adds an empty last page.
    doc <- if (i < length(items)) {
      officer::body_end_block_section(doc, officer::block_section(sec))
    } else {
      officer::body_set_default_section(doc, sec)
    }
  }

  # --- Write the file ---------------------------------------------------
  # Optional date prefix, e.g. 20261208_analytik.docx
  if (date) file <- paste0(format(Sys.Date(), "%Y%m%d"), "_", file)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(dir, file)
  # print() on an officer document writes it to disk
  print(doc, target = path)
  message("DOCX written: ", path)
  invisible(path)
}

#' @rdname export_docx
#' @param ... Passed to `export_docx()`.
#' @section Deprecated:
#' `save_tables_docx()` is the old name; it still works but gives a
#' deprecation warning. Use `export_docx()`.
#' @export
save_tables_docx <- function(...) {
  # Old name, kept so existing scripts keep running. .Deprecated() warns
  # and points to the new name; everything is passed on unchanged.
  .Deprecated("export_docx", package = "LabExport")
  export_docx(...)
}

#' What kind of element is this? flextable, ggplot, image file or unknown
#' @noRd
docx_item_type <- function(item) {
  # Also used by export_pptx(), so both functions accept the same input.
  # An image is a single string that points to an existing file.
  if (inherits(item, "flextable")) return("flextable")
  if (is_ggplot_object(item)) return("ggplot")
  if (is.character(item) && length(item) == 1L && file.exists(item)) return("image")
  "unknown"
}

#' Is this a ggplot? Works with old and new ggplot2 versions
#'
#' ggplot2 >= 3.5.2 renamed `is.ggplot()` to `is_ggplot()` and warns on
#' the old name; older versions only have `is.ggplot()`.
#' @noRd
is_ggplot_object <- function(x) {
  # Use is_ggplot() if this ggplot2 version exports it. It is fetched by
  # name, so R CMD check does not complain on older versions without it.
  if ("is_ggplot" %in% getNamespaceExports("ggplot2")) {
    return(getExportedValue("ggplot2", "is_ggplot")(x))
  }
  # Older ggplot2: plain class check
  inherits(x, "ggplot")
}
