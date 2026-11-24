test_that("one docx with dated name and per-table orientation", {
  dir <- tempfile()
  tabs <- list(A = make_ft(data.frame(x = 1:2)),
               B = make_ft(data.frame(y = 3:4)))
  path <- suppressMessages(save_tables_docx(
    tabs, "t.docx", dir = dir, orientation = list(A = "portrait", B = "landscape")
  ))
  expect_equal(basename(path), paste0(format(Sys.Date(), "%Y%m%d"), "_t.docx"))
  expect_true(file.exists(path))

  xml <- paste(readLines(unz(path, "word/document.xml"), warn = FALSE), collapse = "")
  expect_equal(lengths(regmatches(xml, gregexpr("<w:sectPr", xml))), 2L)
  expect_match(xml, 'w:orient="landscape"')
})

test_that("input checks", {
  ft <- make_ft(data.frame(x = 1))
  expect_error(save_tables_docx(ft, "x.docx"), "named list")
  expect_error(save_tables_docx(list(A = ft), "x.docx", dir = tempfile(),
                                orientation = list(B = "landscape")),
               "No orientation for: A")
})
