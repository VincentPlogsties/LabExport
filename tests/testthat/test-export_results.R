test_that("writes xlsx and rds, skips non-writable elements", {
  dir <- tempfile()
  res <- list(a = data.frame(x = 1:2), b = lm(mpg ~ wt, mtcars),
              c = data.frame(y = I(list(1, 2))))
  out <- suppressMessages(export_results(res, projekt = "P1", output_dir = dir))
  expect_identical(out, res)
  stem <- paste0(format(Sys.Date(), "%Y%m%d"), "_P1_results")
  xlsx <- file.path(dir, paste0(stem, ".xlsx"))
  expect_true(file.exists(xlsx))
  expect_equal(openxlsx::getSheetNames(xlsx), "a")
  expect_equal(names(readRDS(file.path(dir, paste0(stem, ".rds")))), c("a", "b", "c"))
})

test_that("single data frame via named list", {
  dir <- tempfile()
  suppressMessages(export_results(list(Ergebnisse = mtcars), output_dir = dir, write_rds = FALSE))
  f <- list.files(dir, full.names = TRUE)
  expect_equal(openxlsx::getSheetNames(f), "Ergebnisse")
})

test_that("bare data frame warns and writes no xlsx", {
  dir <- tempfile()
  expect_warning(suppressMessages(export_results(mtcars, output_dir = dir)), "No xlsx-writable")
  expect_false(any(grepl("\\.xlsx$", list.files(dir))))
})

test_that("non-list errors", {
  expect_error(export_results(1:3), "must be a list")
})
