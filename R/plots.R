#' Simple line and point plots
#'
#' Generic plots by column name. Axis titles come from [lookup_labels()],
#' so the same label table serves tables and plots.
#'
#' * `line_plot()`: lines over a continuous `x` (e.g. yield over days).
#' * `point_plot()`: one point per category on `x` (e.g. CH4 content per
#'   variant).
#'
#' @param data A data frame.
#' @param x,y Column names (strings).
#' @param colour Optional grouping column for colour (string).
#' @param y_sd Optional column with standard deviations; draws
#'   `y +/- y_sd` error bars.
#' @param colours Colours for the `colour` levels (named or in level
#'   order). Default [excel_colors]; ignored with more than 8 levels
#'   (ggplot2 defaults are used then).
#' @param labels Label lookup, see [lookup_labels()].
#' @param title Plot title. Default `NULL`.
#' @param ylim Optional numeric length-2 y-axis zoom (data are kept).
#' @param theme A ggplot2 theme. Default [theme_excel()].
#' @param y_linebreaks Logical. Keep the line breaks of the y label (as
#'   defined in `labels`)? Default `FALSE`: line breaks are removed.
#' @param y_label Optional y-axis title as text, e.g. a variable value.
#'   Overrides the lookup in `labels`. Markup (`_{}`, `^{}`) works here too.
#' @param y_wrap Optional number of characters: wrap the y-axis title at
#'   spaces so no line is longer than this. Replaces existing line breaks.
#' @return A ggplot object. Save it with [save_plot()].
#' @examples
#' df <- data.frame(day = rep(1:5, 2), y = c(1:5, 2:6), sd = 0.3,
#'                  variante = rep(c("A", "B"), each = 5))
#' line_plot(df, "day", "y", colour = "variante", y_sd = "sd")
#' point_plot(df[df$day == 5, ], "variante", "y", colour = "variante", y_sd = "sd")
#' @name lab_plots
NULL

#' @rdname lab_plots
#' @export
line_plot <- function(data, x, y, colour = NULL, y_sd = NULL, colours = excel_colors,
                      labels = lab_labels, title = NULL, ylim = NULL,
                      theme = theme_excel(), y_linebreaks = FALSE,
                      y_label = NULL, y_wrap = NULL) {
  base_plot(data, x, y, colour, y_sd, colours, labels, title, ylim, theme,
            y_linebreaks, y_label, y_wrap,
            geom = ggplot2::geom_line(linewidth = 0.7), errorbar_width = 0.15)
}

#' @rdname lab_plots
#' @export
point_plot <- function(data, x, y, colour = NULL, y_sd = NULL, colours = excel_colors,
                       labels = lab_labels, title = NULL, ylim = NULL,
                       theme = theme_excel(), y_linebreaks = FALSE,
                      y_label = NULL, y_wrap = NULL) {
  base_plot(data, x, y, colour, y_sd, colours, labels, title, ylim, theme,
            y_linebreaks, y_label, y_wrap,
            geom = ggplot2::geom_point(size = 1.5), errorbar_width = 0.2) +
    ggplot2::scale_x_discrete(drop = FALSE, labels = scales::label_wrap(10))
}

#' @importFrom ggplot2 .data
#' @noRd
base_plot <- function(data, x, y, colour, y_sd, colours, labels, title, ylim,
                      theme, y_linebreaks, y_label, y_wrap, geom,
                      errorbar_width) {
  missing_cols <- setdiff(c(x, y, colour, y_sd), names(data))
  if (length(missing_cols) > 0) {
    stop("Column(s) not in `data`: ", paste(missing_cols, collapse = ", "),
         call. = FALSE)
  }
  mapping <- ggplot2::aes(x = .data[[x]], y = .data[[y]])
  if (!is.null(colour)) {
    mapping$colour <- ggplot2::aes(colour = .data[[colour]])$colour
    if (!is.factor(data[[colour]])) {
      data[[colour]] <- factor(data[[colour]], levels = unique(data[[colour]]))
    }
  }
  p <- ggplot2::ggplot(data, mapping)
  if (!is.null(y_sd)) {
    p <- p + ggplot2::geom_errorbar(
      ggplot2::aes(ymin = .data[[y]] - .data[[y_sd]],
                   ymax = .data[[y]] + .data[[y_sd]]),
      width = errorbar_width, linewidth = 0.2, colour = "black"
    )
  }
  axis <- lookup_labels(c(x, y), labels)
  y_title <- if (is.null(y_label)) axis[[2]] else as.character(y_label)
  if (!is.null(y_wrap)) {
    y_title <- scales::label_wrap(y_wrap)(y_title)
    y_linebreaks <- TRUE
  }
  p <- p + geom +
    ggplot2::labs(title = title,
                  x = plot_label(axis[[1]]),
                  y = plot_label(y_title, keep_linebreaks = y_linebreaks),
                  colour = NULL) +
    theme +
    ggplot2::theme(legend.position = "bottom") +
    ggplot2::guides(colour = ggplot2::guide_legend(nrow = 1))
  n_levels <- if (is.null(colour)) 0L else nlevels(data[[colour]])
  if (!is.null(colours) && n_levels > 0L && n_levels <= length(colours)) {
    p <- p + ggplot2::scale_colour_manual(values = colours)
  }
  if (!is.null(ylim)) p <- p + ggplot2::coord_cartesian(ylim = ylim)
  p
}

#' Save a plot as PNG with a sanitised file name
#'
#' File name is `<name>[_<suffix>].png`, with every run of characters
#' other than letters/digits replaced by `_`.
#'
#' @param p A ggplot object.
#' @param name Base name, e.g. the plot title.
#' @param suffix Optional suffix, e.g. `"yields"`.
#' @param dir Output directory, created if missing. Default `"plots"`.
#' @param width,height,units,dpi Passed to [ggplot2::ggsave()].
#'   Defaults 15 x 10 cm, 300 dpi.
#' @return Invisibly returns `p`, so it can end a pipe.
#' @examples
#' \dontrun{
#' line_plot(df, "day", "y") |> save_plot("Projekt A", suffix = "yields")
#' }
#' @export
save_plot <- function(p, name, suffix = NULL, dir = "plots",
                      width = 15, height = 10, units = "cm", dpi = 300) {
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  stem <- gsub("[^A-Za-z0-9]+", "_", paste(c(name, suffix), collapse = "_"))
  file <- file.path(dir, paste0(stem, ".png"))
  ggplot2::ggsave(file, p, width = width, height = height, units = units, dpi = dpi)
  message("Plot written: ", file)
  invisible(p)
}
