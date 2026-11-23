test_that("fmt_num uses comma and digits", {
  expect_equal(fmt_num(1.234), "1,23")
  expect_equal(fmt_num(1.5, digits = 1, decimal.mark = "."), "1.5")
})

test_that("header markup becomes sub/superscript chunks", {
  p <- build_header_paragraph("CH_{4} [m^{3}]")[[1]]
  expect_equal(p$txt, c("CH", "4", " [m", "3", "]"))
  expect_true(p$vertical.align[2] == "subscript")
  expect_true(p$vertical.align[4] == "superscript")
})

test_that("make_ft works with and without optional args", {
  df <- data.frame(g = c("a", "a", "b"), v = 1:3)
  expect_s3_class(make_ft(df), "flextable")
  ft <- make_ft(df, labels = list(v = "V_{1}"), id_cols = "g", group_cols = "g")
  expect_s3_class(ft, "flextable")
})

test_that("add_group_lines handles a single group", {
  df <- data.frame(g = c("a", "a"))
  expect_s3_class(add_group_lines(flextable::flextable(df), df, "g"), "flextable")
})
