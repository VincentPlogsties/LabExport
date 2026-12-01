plot_data <- data.frame(day = 1:3, y = c(1, 3, 2))

test_that("export_pptx: one slide per element, titles from names", {
  items <- list(A = line_plot(plot_data, "day", "y"),
                B = make_ft(plot_data))
  path <- suppressMessages(export_pptx(items, "x.pptx", dir = tempfile(),
                                       date = FALSE))
  expect_equal(basename(path), "x.pptx")
  pres <- officer::read_pptx(path)
  expect_equal(length(pres), 2)
  expect_true("A" %in% officer::slide_summary(pres, index = 1)$text)
})

test_that("export_pptx accepts a character vector of PNG paths", {
  png_dir <- tempfile()
  suppressMessages(save_plot(line_plot(plot_data, "day", "y"), "first", dir = png_dir))
  path <- suppressMessages(export_pptx(list.files(png_dir, full.names = TRUE),
                                       "plots.pptx", dir = file.path(tempfile(), "sub")))
  expect_match(basename(path), paste0("^", format(Sys.Date(), "%Y%m%d"), "_plots\\.pptx$"))
  pres <- officer::read_pptx(path)
  expect_equal(length(pres), 1)
  expect_true("first" %in% officer::slide_summary(pres, index = 1)$text)
})

test_that("export_pptx: titles = FALSE leaves titles empty", {
  path <- suppressMessages(export_pptx(list(A = line_plot(plot_data, "day", "y")),
                                       "t.pptx", dir = tempfile(), titles = FALSE))
  expect_false("A" %in% officer::slide_summary(officer::read_pptx(path), index = 1)$text)
})

test_that("export_pptx rejects wrong input", {
  expect_error(export_pptx(list(1, 2), "x.pptx"), "named list")
  expect_error(export_pptx(list(A = 1), "x.pptx"), "Not a flextable, ggplot")
  expect_error(export_pptx("does_not_exist.png", "x.pptx"), "Not a flextable, ggplot")
})
