test_that("islh_save_plot checks its arguments", {
  skip_if_not_installed("ragg")
  plot <- ggplot2::ggplot()

  expect_error(islh_save_plot(c("a.png", "b.png"), plot), "one file path")
  expect_error(islh_save_plot(NA_character_, plot), "one file path")
  expect_error(islh_save_plot("figure.jpg", plot), ".png")
  expect_error(islh_save_plot("figure.png", plot, width = 650), "inches")
  expect_error(islh_save_plot("figure.png", plot, dpi = 0), "dots per inch")
})

test_that("islh_save_plot writes a PNG at the preset size", {
  skip_if_not_installed("ragg")
  path <- withr::local_tempfile(fileext = ".png")
  plot <- ggplot2::ggplot(datasets::mtcars, ggplot2::aes(wt, mpg)) +
    ggplot2::geom_point()

  expect_equal(islh_save_plot(path, plot, preset = "slide"), path)
  # 10 x 5.625 inches at 192 dots per inch. A PNG stores its width and height
  # as big-endian integers in bytes 17 to 24.
  header <- readBin(path, "raw", n = 24L)
  size <- readBin(header[17:24], "integer", n = 2L, size = 4L, endian = "big")
  expect_equal(size, c(1920L, 1080L))
})

test_that("the PHS presets record their size and draw text larger", {
  skip_if_not_installed("ragg")
  plot <- ggplot2::ggplot(datasets::mtcars, ggplot2::aes(wt, mpg)) +
    ggplot2::geom_point()
  sizes <- list(
    phs_wide = c(13, 6),
    phs_half = c(10, 6),
    phs_third = c(6.5, 6),
    phs_callout = c(4, 2.5)
  )
  for (preset in names(sizes)) {
    path <- withr::local_tempfile(fileext = ".png")
    islh_save_plot(path, plot, preset = preset, dpi = 50)
    size <- .islh_png_size(path)
    expect_equal(c(size$width, size$height), sizes[[preset]], tolerance = 0.01)
  }

  # text_scale reaches the device: a larger scale draws more ink.
  small <- withr::local_tempfile(fileext = ".png")
  large <- withr::local_tempfile(fileext = ".png")
  islh_save_plot(small, plot, preset = "phs_half", dpi = 50, text_scale = 1)
  islh_save_plot(large, plot, preset = "phs_half", dpi = 50)
  expect_false(identical(
    readBin(small, "raw", file.size(small)),
    readBin(large, "raw", file.size(large))
  ))
})

test_that("islh_save_plot checks text_scale", {
  skip_if_not_installed("ragg")
  plot <- ggplot2::ggplot()
  expect_error(islh_save_plot("f.png", plot, text_scale = 0), "0.5 to 4")
  expect_error(islh_save_plot("f.png", plot, scaling = 2), "text_scale")
})

test_that("saving a crowded figure too short says what would fit", {
  trends <- islh_example_trends()
  areas <- subset(trends, area_level != "HSDA")
  for (layout in c("dumbbell", "small_multiples")) {
    plot <- islh_trend_plot(areas, layout = layout, title = "Areas")
    expect_warning(
      .islh_check_layout_height(plot, height = 6, text_scale = 1.75),
      "text_scale = 1"
    )
    expect_no_warning(
      .islh_check_layout_height(plot, height = 6, text_scale = 1.3)
    )
  }
  # Ordinary figures suit every preset.
  hsda <- islh_trend_plot(
    subset(trends, area_level != "LHA"),
    title = "Regions"
  )
  expect_no_warning(
    .islh_check_layout_height(hsda, height = 6, text_scale = 1.75)
  )
  expect_no_warning(
    .islh_check_layout_height(ggplot2::ggplot(), height = 2, text_scale = 1.75)
  )
})
