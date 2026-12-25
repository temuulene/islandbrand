test_that("two colour families cover up to seven classes, light to dark", {
  for (family in list(c("fern", "blue"), c("cedar", "blue"))) {
    for (n in 1:7) {
      colours <- .islh_pal_ordinal(n, family = family, fill = TRUE)
      expect_length(colours, n)
      # Order has to survive a greyscale print.
      if (n > 1L) {
        expect_true(all(diff(.islh_lightness(colours)) < -9))
      }
    }
  }
  seven <- .islh_pal_ordinal(7, family = c("fern", "blue"), fill = TRUE)
  expect_equal(
    seven,
    c(islh_hex("fern", c(90, 75, 60)), islh_hex("blue", c(50, 40, 30, 20)))
  )
  expect_equal(
    .islh_pal_ordinal(7, c("fern", "blue"), reverse = TRUE, fill = TRUE),
    rev(seven)
  )
})

test_that("one colour family keeps its colours and its limit of five", {
  expect_equal(
    .islh_pal_ordinal(3, fill = TRUE),
    islh_hex("blue", c(20, 45, 70))
  )
  expect_error(
    .islh_pal_ordinal(7, fill = TRUE),
    "family = c(\"fern\", \"blue\")",
    fixed = TRUE,
    class = "islh_error"
  )
  expect_error(.islh_pal_ordinal(8, fill = TRUE), "at most 7")
  expect_error(.islh_pal_ordinal(6), "at most 5")
  expect_error(.islh_pal_ordinal(8, c("fern", "blue"), fill = TRUE), "not 8")
})

test_that("scale_fill_islh_ordinal() maps seven classes in a figure", {
  data <- data.frame(class = factor(1:7), n = 1)
  scale <- scale_fill_islh_ordinal(family = c("Fern", "Blue"))
  plot <- ggplot2::ggplot(data, ggplot2::aes(class, n, fill = class)) +
    ggplot2::geom_col() +
    scale
  expect_equal(
    ggplot2::ggplot_build(plot)$data[[1]]$fill,
    .islh_pal_ordinal(7, c("fern", "blue"), fill = TRUE)
  )

  # With limits, an empty class does not shift the colours of the others.
  gap <- ggplot2::ggplot(data[-2, ], ggplot2::aes(class, n, fill = class)) +
    ggplot2::geom_col() +
    scale_fill_islh_ordinal(
      family = c("fern", "blue"),
      limits = levels(data$class)
    )
  expect_equal(
    ggplot2::ggplot_build(gap)$data[[1]]$fill,
    .islh_pal_ordinal(7, c("fern", "blue"), fill = TRUE)[-2]
  )
})

test_that("ordinal scales refuse colour families that were not tested", {
  expect_error(
    scale_fill_islh_ordinal(family = c("blue", "fern")),
    "light colour comes",
    class = "islh_error"
  )
  expect_error(
    scale_fill_islh_ordinal(family = c("red", "green")),
    "colour pair"
  )
  expect_error(scale_fill_islh_ordinal(family = letters[1:3]), "one or two")
  expect_error(scale_fill_islh_ordinal(family = 1), "one or two")
  # Light fern lines would vanish on white.
  expect_error(
    scale_colour_islh_ordinal(family = c("fern", "blue")),
    "too pale",
    class = "islh_error"
  )
})
