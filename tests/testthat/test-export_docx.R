docx_data <- data.frame(day = 1:3, y = c(1, 3, 2))

test_that("export_docx mixes flextables, ggplots and PNG files", {
  png_dir <- tempfile()
  suppressMessages(save_plot(line_plot(docx_data, "day", "y"), "saved", dir = png_dir))

  items <- list(
    Tabelle = make_ft(docx_data),
    Plot    = point_plot(docx_data, "day", "y"),
    Bild    = list.files(png_dir, full.names = TRUE)
  )
  path <- suppressMessages(export_docx(items, "mixed.docx", dir = tempfile(),
                                       date = FALSE))
  expect_true(file.exists(path))

  content <- officer::docx_summary(officer::read_docx(path))
  expect_true(all(c("Tabelle", "Plot", "Bild") %in% content$text))
  expect_true("table cell" %in% content$content_type)
})

test_that("export_docx: date prefix and per-element orientation", {
  dir <- tempfile()
  items <- list(A = make_ft(docx_data), B = line_plot(docx_data, "day", "y"))
  path <- suppressMessages(export_docx(items, "x.docx", dir = dir,
                                       orientation = list(A = "portrait",
                                                          B = "landscape")))
  expect_match(basename(path), paste0("^", format(Sys.Date(), "%Y%m%d"), "_x\\.docx$"))
  expect_error(export_docx(items, "x.docx", dir = dir, orientation = list(A = "portrait")),
               "No orientation for: B")
})

test_that("export_docx rejects wrong input", {
  expect_error(export_docx(make_ft(docx_data), "x.docx"), "named list")
  expect_error(export_docx(list(A = 1), "x.docx"), "Not a flextable, ggplot")
  expect_error(export_docx(list(A = "missing.png"), "x.docx"), "Not a flextable, ggplot")
})

test_that("save_tables_docx still works, with deprecation warning", {
  expect_warning(
    suppressMessages(save_tables_docx(list(A = make_ft(docx_data)), "old.docx",
                                      dir = tempfile())),
    "deprecated"
  )
})
