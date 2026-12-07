test_that("lookup_labels falls back to column name, later entries win", {
  expect_equal(unname(lookup_labels(c("day", "zzz"))), c("Prozess-\ndauer", "zzz"))
  override <- rbind(lab_labels, data.frame(group = "custom", key = "day", label = "Day"))
  expect_equal(unname(lookup_labels("day", override)), "Day")
  expect_equal(unname(lookup_labels("day", c(day = "Day"))), "Day")
  expect_equal(unname(lookup_labels("x", NULL)), "x")
})

test_that("markup_to_plotmath builds expressions", {
  expect_equal(markup_to_plotmath("plain"), "plain")
  expect_equal(deparse(markup_to_plotmath("CH_{4} [%]")), '"CH"["4"] * " [%]"')
  expect_equal(deparse(markup_to_plotmath("L kg^{-1} ODM")), '"L kg"^"-1" * " ODM"')
  expect_equal(deparse(markup_to_plotmath("_{x}")), '""["x"]')
})

df <- data.frame(day = rep(1:3, 2), y = c(1:3, 2:4), sd = 0.2,
                 variante = rep(c("A", "B"), each = 3))

test_that("plots build and render", {
  p1 <- line_plot(df, "day", "y", colour = "variante", y_sd = "sd",
                  colours = c(A = "red", B = "blue"), ylim = c(0, 5))
  p2 <- point_plot(df, "variante", "y", colour = "variante")
  expect_s3_class(p1, "ggplot")
  expect_silent(ggplot2::ggplot_build(p1))
  expect_silent(ggplot2::ggplot_build(p2))
  expect_error(line_plot(df, "day", "nope"), "nope")
})

test_that("save_plot writes sanitised file and returns plot", {
  dir <- tempfile()
  p <- line_plot(df, "day", "y")
  out <- suppressMessages(save_plot(p, "Projekt A/1", suffix = "yields", dir = dir))
  expect_identical(out, p)
  expect_true(file.exists(file.path(dir, "Projekt_A_1_yields.png")))
})

test_that("lab_labels: unique keys, line breaks and escapes decode", {
  expect_s3_class(lab_labels, "tbl_df")
  expect_equal(anyDuplicated(lab_labels$key), 0L)
  lab <- stats::setNames(lab_labels$label, lab_labels$key)
  expect_equal(lab[["methane_perc"]], "Methan\ngehalt\n[Vol%]")
  expect_equal(lab[["staerke_perc_ts_k"]], "St\u00e4rke\n[% TM_{k}]")
  expect_setequal(unique(lab_labels$group), c("samples", "batch", "analytik", "plots"))
})

test_that("plot_label flattens line breaks", {
  expect_equal(plot_label("Prozess-\ndauer"), "Prozessdauer")
  expect_equal(deparse(plot_label("Y_{M}\n[LN kg oTM^{-1}]")),
               '""["M"] * " [LN kg oTM"^"-1" * "]"' |> sub(pattern = '^""', replacement = '"Y"'))
})

test_that("header labels: later entries override", {
  override <- rbind(lab_labels, data.frame(group = "custom", key = "day", label = "Tag"))
  expect_equal(dedupe_labels(override)[["day"]], "Tag")
  ft <- flextable::flextable(data.frame(day = 1))
  expect_s3_class(apply_formatted_header_labels(ft, override), "flextable")
})

test_that("plot_label keeps line breaks on request", {
  expect_equal(plot_label("Prozess-\ndauer", keep_linebreaks = TRUE), "Prozess-\ndauer")
  stacked <- plot_label("Y_{M}\n[LN kg oTM^{-1}]", keep_linebreaks = TRUE)
  expect_true(is.call(stacked))
  expect_equal(deparse(stacked),
               'displaystyle(atop("Y"["M"], "[LN kg oTM"^"-1" * "]"))')
  three <- plot_label("A\nB_{k}\nC", keep_linebreaks = TRUE)
  expect_equal(deparse(three), 'displaystyle(atop("A", atop("B"["k"], "C")))')
  p <- line_plot(df, "day", "y", y_linebreaks = TRUE)
  expect_silent(ggplot2::ggplot_build(p))
})

test_that("legend_wrap, legend_nrow and x_wrap", {
  long <- data.frame(day = rep(1:3, 2), y = 1:6,
                     v = rep(c("blende=25 Zielfeuchte=40", "blende=15 Zielfeuchte=40"), each = 3))
  p <- line_plot(long, "day", "y", colour = "v", legend_wrap = 12, legend_nrow = 2)
  b <- ggplot2::ggplot_build(p)
  expect_equal(b$plot$scales$get_scales("colour")$get_labels(),
               c("blende=25\nZielfeuchte=40", "blende=15\nZielfeuchte=40"))
  expect_equal(p$labels$y, "y")   # y axis untouched
  p2 <- point_plot(long, "v", "y", x_wrap = NULL)
  expect_silent(ggplot2::ggplot_build(p2))
})

test_that("bar_plot: fill, dodge, error bars on top", {
  p <- bar_plot(df, "day", "y", colour = "variante", y_sd = "sd")
  expect_s3_class(p, "ggplot")
  b <- ggplot2::ggplot_build(p)
  expect_true("fill" %in% names(p$mapping))
  expect_equal(class(p$layers[[1]]$geom)[1], "GeomCol")
  expect_equal(class(p$layers[[2]]$geom)[1], "GeomErrorbar")
  expect_true(is.factor(p$data$day))
  p2 <- bar_plot(df[df$day == 1, ], "variante", "y", colour = "variante", legend_wrap = 5)
  expect_silent(ggplot2::ggplot_build(p2))
  p3 <- bar_plot(df, "variante", "y")   # no colour
  expect_silent(ggplot2::ggplot_build(p3))
})

test_that("legend hidden when colour equals x", {
  hidden <- point_plot(df, "variante", "y", colour = "variante")
  expect_equal(hidden$theme$legend.position, "none")
  shown <- bar_plot(df, "day", "y", colour = "variante")
  expect_equal(shown$theme$legend.position, "bottom")
})

test_that("bar_plot position: stack and fill", {
  stacked <- bar_plot(df, "day", "y", colour = "variante", position = "stack")
  expect_s3_class(stacked$layers[[1]]$position, "PositionStack")
  expect_silent(ggplot2::ggplot_build(stacked))

  filled <- bar_plot(df, "day", "y", colour = "variante", position = "fill")
  expect_s3_class(filled$layers[[1]]$position, "PositionFill")
  expect_equal(filled$labels$y, "Anteil [%]")
  built <- ggplot2::ggplot_build(filled)
  expect_equal(max(built$data[[1]]$ymax), 1)

  expect_warning(bar_plot(df, "day", "y", colour = "variante", y_sd = "sd",
                          position = "stack"), "y_sd")
  expect_error(bar_plot(df, "day", "y", position = "pie"))
})
