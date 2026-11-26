#' Export plots to a PowerPoint file
#'
#' Puts one plot per slide (layout "Title and Content"), centred below
#' the slide title. Accepts either ggplot objects or saved image files.
#'
#' @param plots A named list of ggplot objects (e.g. collected with
#'   `purrr::imap()` + [save_plot()]) **or** a character vector of PNG
#'   file paths (e.g. from `list.files("plots", full.names = TRUE)`).
#' @param file Path of the `.pptx` to write. Its folder is created if
#'   missing; an existing file is overwritten.
#' @param titles Slide titles, one per plot. Default: the list names, or
#'   the file names without extension for PNG paths. `NULL` entries or
#'   `""` give slides without title text.
#' @param width,height Size of the plot on the slide in cm. Default
#'   22.5 x 15 cm: fills the default 4:3 slide and has the same 3:2
#'   ratio as [save_plot()] PNGs, so they are not distorted. If you save
#'   PNGs in another ratio, set these to match.
#' @param template Optional path to a `.pptx` to use as design (e.g. your
#'   institute template). Default `NULL`: officer's blank template.
#' @param layout,master Slide layout and master name in the template.
#'   Defaults fit officer's blank template; see
#'   `officer::layout_summary(officer::read_pptx(template))` for yours.
#' @return Invisibly returns `file`.
#' @examples
#' \dontrun{
#' # slide title = list name, so the plot title can be left out
#' plots <- lst_variante |>
#'   purrr::imap(\(df, name) line_plot(df, "day", "y"))
#' export_pptx(plots, "plots/yields.pptx")
#'
#' # or from saved PNGs
#' export_pptx(list.files("plots", pattern = "yields", full.names = TRUE),
#'             "plots/yields.pptx")
#' }
#' @export
export_pptx <- function(plots, file, titles = NULL, width = 22.5, height = 15,
                        template = NULL, layout = "Title and Content",
                        master = "Office Theme") {
  plots_are_files <- is.character(plots)
  if (plots_are_files) {
    missing_files <- plots[!file.exists(plots)]
    if (length(missing_files) > 0) {
      stop("File(s) not found: ", paste(missing_files, collapse = ", "),
           call. = FALSE)
    }
  } else if (!is.list(plots) || !all(vapply(plots, ggplot2::is.ggplot, logical(1)))) {
    stop("`plots` must be a list of ggplot objects or a character vector ",
         "of image file paths.", call. = FALSE)
  }

  if (is.null(titles)) {
    titles <- if (plots_are_files) {
      tools::file_path_sans_ext(basename(plots))
    } else {
      names(plots)
    }
  }
  if (is.null(titles)) titles <- rep("", length(plots))

  pres <- officer::read_pptx(template)
  slide <- officer::slide_size(pres)
  width_in  <- width / 2.54
  height_in <- height / 2.54
  # centred horizontally, placed at the bottom with a small margin so the
  # title above stays free
  plot_location <- officer::ph_location(
    left   = (slide$width - width_in) / 2,
    top    = slide$height - height_in - 0.2,
    width  = width_in,
    height = height_in
  )

  for (i in seq_along(plots)) {
    pres <- officer::add_slide(pres, layout = layout, master = master)
    pres <- officer::ph_with(pres, value = titles[[i]],
                             location = officer::ph_location_type("title"))
    plot_value <- if (plots_are_files) {
      officer::external_img(plots[[i]], width = width_in, height = height_in)
    } else {
      plots[[i]]
    }
    pres <- officer::ph_with(pres, value = plot_value, location = plot_location)
  }

  output_dir <- dirname(file)
  if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
  print(pres, target = file)
  message("PPTX written: ", file)
  invisible(file)
}
