target_rows <- function(level = "LHA") {
  trends <- islh_example_trends()
  keep <- c("Island Health", "British Columbia", level)
  trends[trends$area_level %in% keep, ]
}

layer_data_of <- function(plot, geom) {
  at <- which(vapply(
    plot$layers,
    function(l) class(l$geom)[1] == geom,
    logical(1)
  ))
  lapply(at, function(i) ggplot2::layer_data(plot, i))
}

rows_two <- function() target_rows(NULL)

test_that("a target range is a band behind the lines", {
  plot <- islh_trend_plot(
    rows_two(),
    target = c(-Inf, 450),
    target_label = "Meets target"
  )
  expect_s3_class(plot$layers[[1]]$geom, "GeomRect")
  band <- layer_data_of(plot, "GeomRect")[[1]]
  expect_equal(c(band$ymin, band$ymax), c(-Inf, 450))
  expect_equal(layer_data_of(plot, "GeomHline")[[1]]$yintercept, 450)
  text <- do.call(c, lapply(layer_data_of(plot, "GeomText"), `[[`, "label"))
  expect_true("Meets target" %in% text)
  # Named in the panel, so not a second time in the caption.
  expect_null(plot$labels$caption)
  expect_no_warning(ggplot2::ggplot_build(plot))
})

test_that("limits can come in either order", {
  bands <- lapply(list(c(400, 450), c(450, 400)), function(target) {
    plot <- islh_trend_plot(rows_two(), target = target)
    layer_data_of(plot, "GeomRect")[[1]][c("ymin", "ymax")]
  })
  expect_equal(bands[[1]], bands[[2]])
})

test_that("a single target is a dotted line on an axis that includes it", {
  plot <- islh_trend_plot(rows_two(), target = 300)
  expect_length(layer_data_of(plot, "GeomRect"), 0L)
  line <- layer_data_of(plot, "GeomHline")[[1]]
  expect_equal(line$yintercept, 300)
  expect_equal(line$linetype, "dotted")
  built <- ggplot2::ggplot_build(plot)
  expect_lt(built$layout$panel_params[[1]]$y.range[1], 300)
})

test_that("figures without a target are unchanged", {
  plot <- islh_trend_plot(rows_two())
  expect_length(layer_data_of(plot, "GeomRect"), 0L)
  expect_length(layer_data_of(plot, "GeomHline"), 0L)
  expect_null(plot$labels$caption)
})

test_that("the target is written the way people say it", {
  note <- function(target, format = "rate", label = NULL) {
    .islh_check_target(target, label, .islh_value_format(format), format)
  }
  expect_equal(note(c(-Inf, 450))$label, "Target: 450 or lower")
  expect_equal(note(c(1250.5, Inf))$label, "Target: 1,250.5 or higher")
  expect_equal(note(c(0.9, Inf), "percent")$label, "Target: 90% or higher")
  expect_equal(note(c(0.07, 0.125), "percent")$label, "Target: 7% to 12.5%")
  expect_equal(note(3.5)$label, "Target: 3.5")
  expect_equal(note(3.5)$note, "Dotted green line: target, 3.5")
  expect_equal(
    note(c(-Inf, 450), label = "Meets target")$note,
    "Green band: Meets target (450 or lower)"
  )
})

test_that("a label that would touch a line goes in the caption", {
  crowded <- data.frame(
    area = rep(LETTERS[1:5], each = 6),
    period = rep(2019:2024, 5),
    value = rep(seq(10, 50, by = 10), each = 6) + rep(c(-6, 6), 15)
  )
  plot <- islh_trend_plot(crowded, target = c(20, 40), caption = "Simulated.")
  expect_equal(
    plot$labels$caption,
    "Green band: target, 20 to 40\nSimulated."
  )
})

test_that("clearance sees lines and ribbons that cross the label", {
  line <- data.frame(.xpos = 1:3, .y = c(0, 10, 0), .group = "a")
  expect_lt(.islh_line_clearance(line, 1.5, 2.5, 6, 8), 0)
  expect_equal(.islh_line_clearance(line, 1, 3, 12, 14), 2)
  expect_equal(.islh_line_clearance(line, 4, 5, 0, 1), Inf)
  ribbon <- transform(line, .lower = .y - 3, .upper = .y + 3)
  expect_lt(.islh_line_clearance(ribbon, 1, 3, 12, 14), 0)
  one_dot <- data.frame(.xpos = 1:3, .y = c(NA, 5, NA), .group = "a")
  expect_equal(.islh_line_clearance(one_dot, 1, 3, 6, 7), 1)
})

test_that("every layout draws and names the target", {
  skip_if_not_installed("patchwork")
  words <- "Green band: target, 450 or lower"
  for (layout in c("hsda_spotlight", "small_multiples", "dumbbell")) {
    plot <- islh_trend_plot(
      target_rows(),
      layout = layout,
      target = c(-Inf, 450)
    )
    expect_length(layer_data_of(plot, "GeomRect"), 1L)
    notes <- paste(plot$labels$subtitle, plot$labels$caption)
    expect_match(gsub("\n", " ", notes), words, fixed = TRUE)
  }
  dumbbell <- layer_data_of(plot, "GeomRect")[[1]]
  expect_equal(unique(dumbbell$xmax), 450)

  sparkbar <- islh_trend_plot(
    target_rows(),
    layout = "sparkbar",
    target = c(-Inf, 450)
  )
  expect_match(
    gsub("\n", " ", sparkbar$patches$annotation$subtitle),
    words,
    fixed = TRUE
  )
  expect_length(layer_data_of(sparkbar[[2]], "GeomRect"), 1L)

  # A target outside the data still shows, though these rows share limits.
  hsda <- islh_trend_plot(
    target_rows(),
    layout = "hsda",
    target = c(900, 950),
    caption = "Simulated."
  )
  expect_equal(
    hsda$patches$annotation$caption,
    "Green band: target, 900 to 950\nSimulated."
  )
  expect_equal(unique(layer_data_of(hsda[[2]], "GeomRect")[[1]]$ymax), 950)
})

test_that("a faceted figure names the target once, in the caption", {
  data <- data.frame(
    area = rep(c("A", "B"), each = 3),
    sex = rep(c("Female", "Male"), each = 3),
    period = rep(2022:2024, 2),
    value = c(10, 12, 14, 20, 22, 24)
  )
  plot <- islh_trend_plot(data, facet = sex, target = c(-Inf, 15))
  expect_equal(plot$labels$caption, "Green band: target, 15 or lower")
})

test_that("targets that cannot be drawn stop with a clear message", {
  data <- rows_two()
  expect_error(islh_trend_plot(data, target = "450"), "one number, or two")
  expect_error(islh_trend_plot(data, target = 1:3), "one number, or two")
  expect_error(islh_trend_plot(data, target = NA_real_), "one number, or two")
  expect_error(islh_trend_plot(data, target = c(-Inf, Inf)), "at least one")
  expect_error(islh_trend_plot(data, target = c(450, 450)), "must differ")
  expect_error(
    islh_trend_plot(data, target_label = "Goal"),
    "needs `target`",
    class = "islh_error"
  )
  data$share <- data$value / 1000
  expect_error(
    islh_trend_plot(data, y = share, format = "percent", target = c(90, Inf)),
    "proportions"
  )
})

test_that("islh_plotly() keeps an open-ended band and plain line figures", {
  skip_if_not_installed("plotly")
  skip_if_not_installed("htmltools")
  # No end label moves here, which used to leave a layer plotly cannot convert.
  expect_no_error(islh_plotly(islh_trend_plot(rows_two()), embed_fonts = FALSE))

  widget <- plotly::plotly_build(islh_plotly(
    islh_trend_plot(rows_two(), target = c(-Inf, 450)),
    embed_fonts = FALSE
  ))
  band <- widget$x$data[[1]]
  expect_true(all(is.finite(c(band$x, band$y))))
  expect_equal(max(band$y), 450)
  expect_equal(min(band$y), min(widget$x$layout$yaxis$range))
  expect_equal(band$hoverinfo, "skip")
})
