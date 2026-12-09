#' Export plots and tables to a PowerPoint file
#'
#' Puts one element per slide (layout "Title and Content"), centred below
#' the slide title. Works like [export_docx()]: elements can be ggplot
#' objects, flextables or paths to image files (e.g. PNGs from
#' [save_plot()]), mixed in one list.
#'
#' @param items A named list of ggplots, flextables and/or image file
#'   paths, or a character vector of image paths (e.g. from
#'   `list.files("plots", full.names = TRUE)`). Names are used as slide
#'   titles; unnamed image paths get their file name without extension.
#' @param file File name, e.g. `"yields.pptx"`.
#' @param dir Output directory (created if needed). Default `"."`.
#' @param titles Add each element name as slide title? Default `TRUE`.
#' @param date Prefix the file name with today's date (`YYYYMMDD_`)?
#'   Default `TRUE`.
#' @param width,height Size of plots and images on the slide in cm.
#'   Default 22.5 x 15 cm: fills the default 4:3 slide and has the same
#'   3:2 ratio as [save_plot()] PNGs, so they are not distorted. If you
#'   save PNGs in another ratio, set these to match. Tables keep their
#'   own size.
#' @param template Optional path to a `.pptx` to use as design (e.g. your
#'   institute template). Default `NULL`: officer's blank template.
#' @param layout,master Slide layout and master name in the template.
#'   Defaults fit officer's blank template; see
#'   `officer::layout_summary(officer::read_pptx(template))` for yours.
#' @return The file path, invisibly.
#' @examples
#' \dontrun{
#' # slide title = list name, so the plot title can be left out
#' plots <- lst_variante |>
#'   purrr::imap(\(df, name) line_plot(df, "day", "y"))
#' export_pptx(plots, "yields.pptx", dir = "plots")
#'
#' # or from saved PNGs
#' export_pptx(list.files("plots", pattern = "yields", full.names = TRUE),
#'             "yields.pptx", dir = "plots")
#' }
#' @export
export_pptx <- function(items, file, dir = ".", titles = TRUE, date = TRUE,
                        width = 22.5, height = 15, template = NULL,
                        layout = "Title and Content", master = "Office Theme") {
  # --- Check the input --------------------------------------------------
  # A character vector of image paths is allowed as well as a list.
  # Unnamed paths get their file name (without .png) as slide title, then
  # the vector is turned into a list like all other input.
  if (is.character(items)) {
    if (is.null(names(items))) {
      names(items) <- tools::file_path_sans_ext(basename(items))
    }
    items <- as.list(items)
  }
  # Same checks as in export_docx(): a named list, and every element must
  # be a flextable, ggplot or existing image file
  if (!is.list(items) || inherits(items, "flextable") ||
      is_ggplot_object(items) || is.null(names(items))) {
    stop("`items` must be a named list, e.g. list(Ertrag = p), ",
         "or a character vector of image paths.", call. = FALSE)
  }
  item_types <- vapply(items, docx_item_type, character(1))
  if (any(item_types == "unknown")) {
    bad <- names(items)[item_types == "unknown"]
    stop("Not a flextable, ggplot or existing image file: ",
         paste(bad, collapse = ", "), call. = FALSE)
  }

  # --- Presentation and position of the element -------------------------
  # Start from the template (or officer's blank one) and read its slide
  # size, so the position also fits templates with other slide sizes
  pres <- officer::read_pptx(template)
  slide <- officer::slide_size(pres)

  # officer works in inches
  width_in  <- width / 2.54
  height_in <- height / 2.54

  # Same position on every slide: centred horizontally, placed at the
  # bottom with a small margin (0.2 inch) so the title above stays free
  plot_location <- officer::ph_location(
    left   = (slide$width - width_in) / 2,
    top    = slide$height - height_in - 0.2,
    width  = width_in,
    height = height_in
  )

  # --- One slide per element --------------------------------------------
  for (i in seq_along(items)) {
    pres <- officer::add_slide(pres, layout = layout, master = master)

    # Slide title into the layout's title placeholder
    if (titles) {
      pres <- officer::ph_with(pres, value = names(items)[i],
                               location = officer::ph_location_type("title"))
    }
    # Prepare the element for ph_with(): images need their size as
    # external_img(); ggplots are drawn at the size of plot_location
    item_value <- switch(item_types[[i]],
                         image     = officer::external_img(items[[i]], width = width_in,
                                                           height = height_in),
                         # PowerPoint ignores Word's autofit layout -> set column widths
                         # from the content
                         flextable = flextable::autofit(items[[i]]),
                         ggplot    = items[[i]]
    )
    pres <- officer::ph_with(pres, value = item_value, location = plot_location)
  }

  # --- Write the file ---------------------------------------------------
  # Optional date prefix, e.g. 20261208_yields.pptx
  if (date) file <- paste0(format(Sys.Date(), "%Y%m%d"), "_", file)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(dir, file)
  # print() on an officer presentation writes it to disk
  print(pres, target = path)
  message("PPTX written: ", path)
  invisible(path)
}
