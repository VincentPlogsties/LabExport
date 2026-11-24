test_that("mean and sd are formatted", {
  expect_equal(fmt_mean_sd(c(1, 3)), "2,00\n± 1,41")
  expect_equal(fmt_mean_sd(c(1, 3), digits = 1, decimal.mark = ".", sep = " +/- "),
               "2.0 +/- 1.4")
})

test_that("mean and span are formatted", {
  expect_equal(fmt_mean_span(c(1, 2, 6)), "3,00\n(1,00-6,00)")
  expect_equal(fmt_mean_span(c(1, 3), digits = 0, sep = " "), "2 (1-3)")
})

test_that("NA handling", {
  for (f in list(fmt_mean_sd, fmt_mean_span)) {
    expect_equal(f(c(5, NA)), "5,00")
    expect_equal(f(NA_real_), "–")
    expect_equal(f(numeric(0), na = ""), "")
  }
  expect_equal(fmt_mean_sd(c(1, 3, NA)), fmt_mean_sd(c(1, 3)))
})
