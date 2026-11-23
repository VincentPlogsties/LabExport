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
