test_that("islh_label_rate() gives one decimal place with separators", {
  expect_equal(
    islh_label_rate(c(422.27, 1234.56, 72, NA)),
    c("422.3", "1,234.6", "72.0", NA)
  )
  expect_equal(islh_label_rate(1234.56, digits = 0, big_mark = ""), "1235")
})

test_that("halves round away from zero, as Excel does", {
  # round(0.25, 1) and sprintf("%.1f", 0.25) both give 0.2.
  expect_equal(islh_label_rate(c(0.25, 0.35, -0.25)), c("0.3", "0.4", "-0.3"))
  expect_equal(islh_label_rate(-0.04), "0.0")
  # 1.005 * 100 is stored as 100.49999999999999.
  expect_equal(islh_label_rate(1.005 * 100, digits = 0), "101")
  # A real value just under a half is not pushed up.
  expect_equal(islh_label_rate(0.49999999, digits = 0), "0")
  expect_equal(islh_label_rate(9.94999999), "9.9")
})

test_that("islh_label_pct() drops decimals except below 10%", {
  expect_equal(
    islh_label_pct(c(0.732, 0.653, 0.074, 0.0996, NA)),
    c("73%", "65%", "7.4%", "10%", NA)
  )
  expect_equal(islh_label_pct(c(73.2, 7.4), scale = 1), c("73%", "7.4%"))
  expect_equal(islh_label_pct(0.732, digits = 1), "73.2%")
  expect_equal(
    islh_label_pct(c(0.41, -0.035, 0), sign = TRUE),
    c("+41%", "-3.5%", "0%")
  )
})

test_that("the formatters work as ggplot2 axis labels", {
  plot <- ggplot2::ggplot(data.frame(x = 1:3, y = c(0.1, 0.5, 0.9))) +
    ggplot2::geom_point(ggplot2::aes(x, y)) +
    ggplot2::scale_y_continuous(labels = islh_label_pct)
  built <- ggplot2::ggplot_build(plot)
  labels <- built$layout$panel_params[[1]]$y$get_labels()
  expect_true(all(grepl("%$", labels[!is.na(labels)])))
})

test_that("the formatters refuse what they cannot write", {
  expect_error(islh_label_rate("1"), "numeric")
  expect_error(islh_label_rate(Inf), "infinite")
  expect_error(islh_label_rate(1, digits = 1.5), "whole number")
  expect_error(islh_label_pct(0.5, scale = 0), "positive")
  expect_error(islh_label_pct(0.5, sign = NA), "TRUE or FALSE")
})
