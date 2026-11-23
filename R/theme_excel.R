#' Excel-style ggplot2 theme
#'
#' @param base_size Base font size in points. Default 11.
#' @return A `ggplot2::theme` object.
#' @export
theme_excel <- function(base_size = 11) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.background  = ggplot2::element_rect(fill = "white", color = NA),
      panel.background = ggplot2::element_rect(fill = "white", color = NA),
      panel.grid.major.y = ggplot2::element_line(color = "#D9D9D9",
                                                 linewidth = 0.5),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor   = ggplot2::element_blank(),
      axis.line.x = ggplot2::element_line(color = "#808080", linewidth = 0.5),
      axis.line.y = ggplot2::element_line(color = "#808080", linewidth = 0.5),
      axis.ticks  = ggplot2::element_line(color = "#808080", linewidth = 0.5),
      axis.ticks.length = grid::unit(2, "pt"),
      text       = ggplot2::element_text(family = "sans", color = "#404040"),
      axis.text  = ggplot2::element_text(size = base_size, color = "#404040"),
      axis.title = ggplot2::element_text(size = base_size, color = "#404040"),
      plot.title = ggplot2::element_text(size = base_size + 1,
                                         color = "#404040", hjust = 0),
      legend.background = ggplot2::element_rect(fill = "white", color = NA),
      legend.key        = ggplot2::element_rect(fill = "white", color = NA),
      legend.text       = ggplot2::element_text(size = base_size,
                                                color = "#404040"),
      legend.title      = ggplot2::element_text(size = base_size,
                                                color = "#404040"),
      legend.position   = "right",
      plot.margin = ggplot2::margin(10, 10, 10, 10)
    )
}

#' Excel default chart color palette
#'
#' @format A character vector of 8 hex codes.
#' @export
excel_colors <- c("#4472C4", "#ED7D31", "#A5A5A5", "#FFC000",
                  "#5B9BD5", "#70AD47", "#264478", "#9E480E")
