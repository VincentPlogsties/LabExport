plot_data <- data.frame(day = 1:3, y = c(1, 3, 2))

test_that("export_pptx writes one slide per ggplot, titles from names", {
  plots <- list(A = line_plot(plot_data, "day", "y"),
                B = point_plot(plot_data, "day", "y"))
  file <- tempfile(fileext = ".pptx")
  out <- suppressMessages(export_pptx(plots, file))
  expect_identical(out, file)
  pres <- officer::read_pptx(file)
  expect_equal(length(pres), 2)
  slide_text <- officer::slide_summary(pres, index = 1)$text
  expect_true("A" %in% slide_text)
})

test_that("export_pptx accepts PNG files", {
  dir <- tempfile()
  suppressMessages(save_plot(line_plot(plot_data, "day", "y"), "first", dir = dir))
  file <- file.path(tempfile(), "sub", "plots.pptx")   # folder is created
  suppressMessages(export_pptx(list.files(dir, full.names = TRUE), file))
  pres <- officer::read_pptx(file)
  expect_equal(length(pres), 1)
  expect_true("first" %in% officer::slide_summary(pres, index = 1)$text)
})

test_that("export_pptx rejects wrong input", {
  expect_error(export_pptx(list(1, 2), tempfile()), "ggplot")
  expect_error(export_pptx("does_not_exist.png", tempfile()), "not found")
})
