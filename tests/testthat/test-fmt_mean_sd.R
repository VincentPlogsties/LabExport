test_that("mean and sd are formatted", {
  expect_equal(fmt_mean_sd(c(1, 3)), "2,00\n± 1,41")
  expect_equal(fmt_mean_sd(c(1, 3), digits = 1, decimal.mark = ".", sep = " +/- "),
               "2.0 +/- 1.4")
})

test_that("NA handling", {
  expect_equal(fmt_mean_sd(c(1, 3, NA)), fmt_mean_sd(c(1, 3)))
  expect_equal(fmt_mean_sd(c(5, NA)), "5,00")
  expect_equal(fmt_mean_sd(NA_real_), "–")
  expect_equal(fmt_mean_sd(numeric(0), na = ""), "")
})
