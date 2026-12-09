#' Simple line and point plots
#'
#' Generic plots by column name. Axis titles come from [lookup_labels()],
#' so the same label table serves tables and plots.
#'
#' * `line_plot()`: lines over a continuous `x` (e.g. yield over days).
#' * `point_plot()`: one point per category on `x` (e.g. CH4 content per
#'   variant).
#' * `bar_plot()`: one bar per category on `x`, coloured via `fill`. If
#'   `colour` is a different column than `x`, the bars per `x` are shown
#'   side by side (`position = "dodge"`), stacked (`"stack"`) or stacked
#'   to 100 % (`"fill"`).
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
#' @param legend_wrap Optional number of characters: wrap legend entries
#'   at spaces so no line is longer than this. Default `NULL` (no wrap).
#' @param legend_nrow Number of legend rows. Default `1`.
#'
#'   The legend is hidden when `colour` is the same column as `x`, since
#'   it would only repeat the x-axis categories. To show it anyway, add
#'   `+ ggplot2::theme(legend.position = "bottom")`.
#' @param position (`bar_plot()` only) How bars with the same `x` are
#'   arranged: `"dodge"` (side by side, default), `"stack"` (on top of
#'   each other) or `"fill"` (stacked, scaled to 100 %; y-axis in percent,
#'   titled `"Anteil [%]"` -- change with `+ ggplot2::labs(y = ...)`).
#'   Error bars (`y_sd`) are only drawn with `"dodge"`; stacked bars
#'   have no meaningful place for them.
#' @param x_wrap (`point_plot()`, `bar_plot()`) Number of characters to wrap the
#'   category names on the x-axis at spaces. Default `10`; `NULL` = no wrap.
#' @return A ggplot object. Save it with [save_plot()].
#' @examples
#' df <- data.frame(day = rep(1:5, 2), y = c(1:5, 2:6), sd = 0.3,
#'                  variante = rep(c("A", "B"), each = 5))
#' line_plot(df, "day", "y", colour = "variante", y_sd = "sd")
#' point_plot(df[df$day == 5, ], "variante", "y", colour = "variante", y_sd = "sd")
#' bar_plot(df[df$day == 5, ], "variante", "y", colour = "variante", y_sd = "sd")
#' bar_plot(df[df$day %in% c(3, 5), ], "day", "y", colour = "variante", y_sd = "sd")
#' bar_plot(df[df$day %in% c(3, 5), ], "day", "y", colour = "variante", position = "stack")
#' bar_plot(df[df$day %in% c(3, 5), ], "day", "y", colour = "variante", position = "fill")
#' @name lab_plots
NULL

#' @rdname lab_plots
#' @export
line_plot <- function(data, x, y, colour = NULL, y_sd = NULL, colours = excel_colors,
                      labels = lab_labels, title = NULL, ylim = NULL,
                      theme = theme_excel(), y_linebreaks = FALSE,
                      legend_wrap = NULL, legend_nrow = 1) {
  # All shared work happens in base_plot(); a line plot only adds the
  # line geom and narrow error bars (x is continuous, e.g. days).
  base_plot(data, x, y, colour, y_sd, colours, labels, title, ylim, theme,
            y_linebreaks, legend_wrap, legend_nrow,
            geom = ggplot2::geom_line(linewidth = 0.7), errorbar_width = 0.15)
}

#' @rdname lab_plots
#' @export
point_plot <- function(data, x, y, colour = NULL, y_sd = NULL, colours = excel_colors,
                       labels = lab_labels, title = NULL, ylim = NULL,
                       theme = theme_excel(), y_linebreaks = FALSE,
                       legend_wrap = NULL, legend_nrow = 1, x_wrap = 10) {
  # Category names on the x-axis: wrap long names at spaces, or keep as is
  x_labels <- if (is.null(x_wrap)) ggplot2::waiver() else scales::label_wrap(x_wrap)

  # Shared plot from base_plot() with points, plus a discrete x-axis.
  # drop = FALSE keeps empty factor levels, so all variants stay in the
  # same place across plots.
  base_plot(data, x, y, colour, y_sd, colours, labels, title, ylim, theme,
            y_linebreaks, legend_wrap, legend_nrow,
            geom = ggplot2::geom_point(size = 1.5), errorbar_width = 0.2) +
    ggplot2::scale_x_discrete(drop = FALSE, labels = x_labels)
}

#' @rdname lab_plots
#' @export
bar_plot <- function(data, x, y, colour = NULL, y_sd = NULL, colours = excel_colors,
                     labels = lab_labels, title = NULL, ylim = NULL,
                     theme = theme_excel(), y_linebreaks = FALSE,
                     legend_wrap = NULL, legend_nrow = 1, x_wrap = 10,
                     position = c("dodge", "stack", "fill")) {
  # --- Check and prepare the inputs -------------------------------------
  # match.arg() picks "dodge" if nothing is given and stops on typos
  position <- match.arg(position)

  # Category names on the x-axis: wrap long names at spaces, or keep as is
  x_labels <- if (is.null(x_wrap)) ggplot2::waiver() else scales::label_wrap(x_wrap)

  # x is plotted as categories, also if it is numeric (e.g. day).
  # Order of first appearance in the data is kept.
  if (!is.factor(data[[x]])) {
    data[[x]] <- factor(data[[x]], levels = unique(data[[x]]))
  }

  # Error bars only make sense for bars side by side; in stacked bars the
  # top of each segment is not the value itself
  if (position != "dodge" && !is.null(y_sd)) {
    warning("Error bars are not drawn for position = \"", position,
            "\"; `y_sd` is ignored.", call. = FALSE)
    y_sd <- NULL
  }

  # --- How bars with the same x are arranged ----------------------------
  # dodge: side by side; stack: on top of each other; fill: stacked and
  # scaled to 100 %. The same position is used for the error bars, so
  # they sit on the right bar.
  bar_position <- switch(position,
                         dodge = ggplot2::position_dodge(width = 0.9),
                         stack = ggplot2::position_stack(),
                         fill  = ggplot2::position_fill()
  )

  # --- Build the plot ---------------------------------------------------
  # Bars are coloured via fill (not the outline colour), and error bars
  # are drawn on top so the lower half is not hidden by the bar
  p <- base_plot(data, x, y, colour, y_sd, colours, labels, title, ylim, theme,
                 y_linebreaks, legend_wrap, legend_nrow,
                 geom = ggplot2::geom_col(position = bar_position, width = 0.8),
                 errorbar_width = 0.2,
                 colour_aes = "fill",
                 errorbar_position = bar_position,
                 errorbar_on_top = TRUE) +
    ggplot2::scale_x_discrete(drop = FALSE, labels = x_labels)

  # --- y-axis -----------------------------------------------------------
  # Bars start directly at 0 (no gap below). For "fill" the axis shows
  # shares 0-100 without the % sign, since the title already says [%].
  if (position == "fill") {
    p <- p +
      ggplot2::scale_y_continuous(labels = scales::label_percent(suffix = ""),
                                  expand = ggplot2::expansion(mult = c(0, 0))) +
      ggplot2::labs(y = "Anteil [%]")
  } else {
    p <- p +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.05)))
  }
  p
}

#' Shared core of line_plot(), point_plot() and bar_plot()
#'
#' Builds the plot from column names: mapping, error bars, axis titles,
#' theme, legend and colours. The calling function passes the geom and
#' adds its own scales afterwards.
#' @importFrom ggplot2 .data
#' @noRd
base_plot <- function(data, x, y, colour, y_sd, colours, labels, title, ylim,
                      theme, y_linebreaks, legend_wrap, legend_nrow, geom,
                      errorbar_width, colour_aes = "colour",
                      errorbar_position = "identity",
                      errorbar_on_top = FALSE) {
  # --- Check that all named columns exist -------------------------------
  missing_cols <- setdiff(c(x, y, colour, y_sd), names(data))
  if (length(missing_cols) > 0) {
    stop("Column(s) not in `data`: ", paste(missing_cols, collapse = ", "),
         call. = FALSE)
  }

  # --- Map columns to x, y and colour/fill ------------------------------
  # .data[[x]] lets us use column names given as strings
  mapping <- ggplot2::aes(x = .data[[x]], y = .data[[y]])
  if (!is.null(colour)) {
    # colour_aes is "colour" (lines, points) or "fill" (bars)
    mapping[[colour_aes]] <- ggplot2::aes(colour = .data[[colour]])$colour
    # As factor, so legend and colours follow the order in the data
    if (!is.factor(data[[colour]])) {
      data[[colour]] <- factor(data[[colour]], levels = unique(data[[colour]]))
    }
  }

  # --- Error bars (optional): y +/- y_sd --------------------------------
  errorbar_layer <- NULL
  if (!is.null(y_sd)) {
    errorbar_layer <- ggplot2::geom_errorbar(
      ggplot2::aes(ymin = .data[[y]] - .data[[y_sd]],
                   ymax = .data[[y]] + .data[[y_sd]]),
      width = errorbar_width, linewidth = 0.2, colour = "black",
      position = errorbar_position
    )
  }

  # --- Layers -----------------------------------------------------------
  # Layer order decides what is drawn on top: error bars below lines and
  # points, but on top of bars. Adding NULL (no y_sd) adds nothing.
  p <- ggplot2::ggplot(data, mapping)
  if (errorbar_on_top) {
    p <- p + geom + errorbar_layer
  } else {
    p <- p + errorbar_layer + geom
  }

  # --- Titles, theme and legend layout ----------------------------------
  # Axis titles come from the label table (lab_labels by default);
  # columns without a label keep their name. plot_label() turns _{} and
  # ^{} into sub-/superscript. The legend has no title (colour/fill = NULL).
  axis <- lookup_labels(c(x, y), labels)
  p <- p +
    ggplot2::labs(title = title,
                  x = plot_label(axis[[1]]),
                  y = plot_label(axis[[2]], keep_linebreaks = y_linebreaks),
                  colour = NULL, fill = NULL) +
    theme +
    ggplot2::theme(legend.position = "bottom") +
    ggplot2::guides(colour = ggplot2::guide_legend(nrow = legend_nrow),
                    fill   = ggplot2::guide_legend(nrow = legend_nrow))

  # --- Colours and legend entries ---------------------------------------
  if (!is.null(colour)) {
    # Legend entries: wrap long names at spaces, or keep as is
    legend_labels <- if (is.null(legend_wrap)) ggplot2::waiver() else scales::label_wrap(legend_wrap)

    # Use the given colours only if there is one for every group;
    # otherwise ggplot2 would draw the extra groups grey without warning
    enough_colours <- !is.null(colours) && nlevels(data[[colour]]) <= length(colours)
    if (enough_colours) {
      p <- p + ggplot2::scale_discrete_manual(colour_aes, values = colours,
                                              labels = legend_labels)
    } else if (colour_aes == "fill") {
      p <- p + ggplot2::scale_fill_discrete(labels = legend_labels)
    } else {
      p <- p + ggplot2::scale_colour_discrete(labels = legend_labels)
    }
  }

  # Legend would only repeat the x-axis categories -> hide it
  if (identical(colour, x)) {
    p <- p + ggplot2::theme(legend.position = "none")
  }

  # --- Zoom (optional) --------------------------------------------------
  # coord_cartesian() zooms without removing data, so lines and error
  # bars running outside the range are cut at the edge, not dropped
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
#' plot_dir <- file.path(tempdir(), "plots")
#'
#' # simple: plot and save in one pipe
#' df <- data.frame(day = 1:5, y = c(1, 3, 4, 4.5, 5))
#' line_plot(df, "day", "y") |>
#'   save_plot("Projekt A", suffix = "yields", dir = plot_dir)
#'
#' # one plot per group, with extra ggplot2 elements added before saving.
#' # `+` binds weaker than `|>`, so build the plot first, then save it.
#' results <- data.frame(
#'   versuch  = rep(c("Versuch 1", "Versuch 2"), each = 3),
#'   variante = rep(c("Referenz", "Blende 15", "Blende 25"), times = 2),
#'   methane_yield_odm_k_mean = c(290, 310, 330, 280, 300, 320),
#'   methane_yield_odm_k_sd   = c(10, 12, 9, 11, 8, 10)
#' )
#' colors_variante <- c(Referenz = "#A5A5A5", "Blende 15" = "#4472C4",
#'                      "Blende 25" = "#ED7D31")
#'
#' split(results, results$versuch) |>
#'   purrr::iwalk(\(df, name) {
#'     p <- bar_plot(
#'       df,
#'       x       = "variante",
#'       y       = "methane_yield_odm_k_mean",
#'       colour  = "variante",
#'       colours = colors_variante,
#'       y_sd    = "methane_yield_odm_k_sd",
#'       title   = name
#'     ) +
#'       ggplot2::theme(legend.position = "bottom") +
#'       ggplot2::geom_hline(yintercept = 300, linetype = "dashed")
#'
#'     save_plot(p, paste0("ext_vars_", name), suffix = "final_yields",
#'               dir = plot_dir)
#'   })
#' @export
save_plot <- function(p, name, suffix = NULL, dir = "plots",
                      width = 15, height = 10, units = "cm", dpi = 300) {
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)

  # File name: name and suffix joined with "_"; every run of characters
  # other than letters/digits (spaces, "=", umlauts, ...) becomes "_",
  # so the name is safe on every system
  stem <- gsub("[^A-Za-z0-9]+", "_", paste(c(name, suffix), collapse = "_"))
  file <- file.path(dir, paste0(stem, ".png"))

  ggplot2::ggsave(file, p, width = width, height = height, units = units, dpi = dpi)
  message("Plot written: ", file)

  # Return the plot (not the path), so save_plot() can end a pipe and the
  # plot can still be collected, e.g. with purrr::imap()
  invisible(p)
}
