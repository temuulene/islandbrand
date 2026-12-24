# Regression tests for the slide figures: year labels, area colours, Island
# Health in the dumbbell layout, and values next to missing ones.

local_no_font <- function(env = parent.frame()) {
  old <- .islh_slot("font")
  .islh_state$font <- ""
  withr::defer(.islh_restore_slot("font", old), envir = env)
}

lha_rows <- function() {
  trends <- islh_example_trends()
  trends[trends$area_level != "HSDA", ]
}

hsda_rows <- function() {
  trends <- islh_example_trends()
  trends[trends$area_level != "LHA", ]
}

# Comox Valley and Alberni-Clayoquot are also local health areas.
district_rows <- function() {
  data <- expand.grid(
    area = c("Capital", "Comox Valley", "Alberni-Clayoquot", "Island Health"),
    period = c(2019, 2024),
    stringsAsFactors = FALSE
  )
  data$value <- c(2, 3, 4, 5, 6, 7, 8, 9)
  data
}

# The data of the point layers, one data frame per layer.
point_data <- function(plot) {
  points <- vapply(
    plot$layers,
    function(layer) inherits(layer$geom, "GeomPoint"),
    logical(1)
  )
  lapply(which(points), function(i) ggplot2::layer_data(plot, i))
}

test_that("year labels are evenly spaced and keep both ends", {
  expect_equal(.islh_year_breaks(2021:2026), 2021:2026)
  expect_equal(.islh_year_breaks(2020:2026), 2020:2026)
  expect_equal(.islh_year_breaks(2018:2026), seq(2018, 2026, 2))
  expect_equal(.islh_year_breaks(2015:2024), seq(2015, 2024, 3))
  expect_equal(.islh_year_breaks(2019:2026), c(2019, 2021, 2023, 2025, 2026))

  for (n_breaks in c(3L, 5L)) {
    for (span in 1:60) {
      breaks <- .islh_year_breaks(c(2000, 2000 + span), n_breaks)
      gaps <- diff(breaks)
      steps <- gaps[-length(gaps)]
      last <- gaps[length(gaps)]
      expect_equal(range(breaks), c(2000, 2000 + span))
      expect_lte(length(breaks), if (n_breaks == 5L) 7L else n_breaks)
      expect_lte(length(unique(steps)), 1L)
      if (length(steps) > 0L) {
        expect_lte(last, steps[1])
        expect_gte(last, steps[1] / 2)
      }
    }
  }
})

test_that("HSDA colours need every group to be an Island Health area", {
  districts <- c("Capital", "Comox Valley", "Alberni-Clayoquot")
  styles <- .islh_group_styles(c(districts, "Island Health"), "Island Health")
  expect_equal(styles$role, c(rep("other", 3), "comparator"))
  expect_equal(styles$colour[1:3], .islh_pal_lines()[1:3])
  expect_equal(styles$colour[4], islh_hex("blue", 20))
  expect_equal(
    unname(.islh_subject_focus_colours(styles)),
    rep(islh_hex("blue", 45), 3)
  )

  # All local health areas, or all HSDAs, keep their colours.
  lha <- islh_areas("lha")
  expect_equal(
    .islh_group_styles(lha$name, character())$colour,
    lha$line_colour
  )
  hsda <- islh_areas("hsda")
  expect_equal(
    .islh_group_styles(hsda$name, character())$colour,
    hsda$line_colour
  )
  # Island Health and BC keep theirs beside any group.
  styles <- .islh_group_styles(c("Group", "BC", "Island Health"), character())
  expect_equal(
    styles$colour[2:3],
    c(islh_hex("grey", 45), islh_hex("blue", 20))
  )
})

test_that("a partial match to area names is reported, and names are kept", {
  local_no_font()
  data <- district_rows()
  expect_message(
    plot <- islh_trend_plot(data, layout = "dumbbell"),
    "Only some groups match"
  )
  expect_contains(levels(plot$data$.name), "Alberni-Clayoquot")
  expect_equal(unique(plot$data$.colour), islh_hex("blue", 45))

  latest <- data[data$period == 2024, ]
  expect_message(bars <- islh_bar_compare(latest), "Only some groups match")
  fills <- ggplot2::layer_data(bars, 1)$fill
  expect_setequal(fills, c(islh_hex("blue", 80), islh_hex("blue", 20)))
  expect_no_message(islh_bar_compare(latest, area_colours = FALSE))
  expect_no_message(islh_trend_plot(hsda_rows()))
})

test_that("Island Health is a diamond in the dumbbell layout", {
  local_no_font()
  data <- hsda_rows()

  # At the head of its line when it is a comparator.
  plot <- islh_trend_plot(data, layout = "dumbbell")
  diamond <- Filter(function(d) all(d$shape == 18), point_data(plot))
  expect_length(diamond, 1L)
  expect_equal(as.character(diamond[[1]]$colour), islh_hex("blue", 20))
  latest <- data$value[data$area == "Island Health" & data$period == 2024]
  expect_equal(diamond[[1]]$x, latest)
  expect_match(plot$labels$subtitle, "Diamond: Island Health")

  # One diamond only, on the first panel, when areas group by HSDA.
  grouped <- islh_trend_plot(lha_rows(), layout = "dumbbell")
  diamond <- Filter(function(d) all(d$shape == 18), point_data(grouped))
  expect_equal(as.integer(diamond[[1]]$PANEL), 1L)

  # As a row of its own, in its own colour and not South Island's.
  plot <- islh_trend_plot(data, layout = "dumbbell", comparators = character())
  rows <- stats::setNames(plot$data$.colour, as.character(plot$data$.name))
  expect_equal(rows[["Island Health"]], islh_hex("blue", 20))
  expect_equal(rows[["BC"]], islh_hex("grey", 45))
  expect_equal(rows[["South Island"]], islh_hex("blue", 45))
  shapes <- stats::setNames(
    plot$data$.shape_last,
    as.character(plot$data$.name)
  )
  expect_equal(names(shapes)[shapes == 18], "Island Health")
})

test_that("a value between missing ones is drawn as a dot", {
  local_no_font()
  data <- hsda_rows()
  south <- data$area == "South Vancouver Island"
  data$value[south & data$period %in% c(2017, 2019, 2024)] <- NA
  lone <- data$value[south & data$period == 2018]

  alone <- .islh_isolated_rows(
    data.frame(
      .g = c("a", "a", "a", "a", "b", "c", "c"),
      .xpos = c(1, 2, 3, 4, 1, 1, 2),
      .y = c(NA, 5, NA, 6, 7, 8, 9)
    ),
    ".g"
  )
  expect_equal(alone$.y, c(5, 6, 7))

  for (layout in c("lines", "small_multiples")) {
    plot <- islh_trend_plot(data, layout = layout)
    drawn <- unlist(lapply(point_data(plot), function(d) d$y))
    expect_true(lone %in% drawn, label = layout)
    expect_no_warning(ggplot2::ggplotGrob(plot))
  }

  seasons <- data.frame(
    season_week = rep(1:5, 2),
    season = rep(c("2024-25", "2025-26"), each = 5),
    value = c(1:5, NA, 77, NA, 8, 9)
  )
  drawn <- unlist(lapply(point_data(islh_season_plot(seasons)), function(d) {
    d$y
  }))
  expect_true(77 %in% drawn)
})

test_that("sparkbar lines break at a missing value", {
  skip_if_not_installed("patchwork")
  local_no_font()
  data <- lha_rows()
  data$value[data$area == "Oceanside" & data$period %in% c(2018, 2020)] <- NA
  left <- islh_trend_plot(data, layout = "sparkbar")[[1]]
  oceanside <- left$data[left$data$.group == "Oceanside", ]
  expect_equal(nrow(oceanside), 10L)
  expect_equal(oceanside$.xpos[is.na(oceanside$.spark_y)], c(2018, 2020))
})

test_that("a latest value from an earlier period names its period", {
  local_no_font()
  data <- lha_rows()
  data$value[data$area == "Comox Valley" & data$period == 2024] <- NA
  data$value[data$area == "British Columbia" & data$period == 2024] <- NA

  dumbbell <- islh_trend_plot(data, layout = "dumbbell")
  labels <- stats::setNames(dumbbell$data$.label, dumbbell$data$.group)
  expect_match(labels[["Comox Valley"]], "2015\u20132023)", fixed = TRUE)
  expect_no_match(labels[["Oceanside"]], "20[12]")
  expect_match(dumbbell$labels$subtitle, "BC \\([0-9.]+, 2023\\)")

  multiples <- islh_trend_plot(data, layout = "small_multiples")
  strips <- unlist(
    multiples$facet$params$labeller(data.frame(.panel = "Comox Valley"))
  )
  expect_match(strips, "(2023)", fixed = TRUE)

  skip_if_not_installed("patchwork")
  right <- islh_trend_plot(data, layout = "sparkbar")[[2]]
  labels <- stats::setNames(right$data$.label, right$data$.group)
  expect_match(labels[["Comox Valley"]], " \\(2023\\)$")
  expect_no_match(labels[["Oceanside"]], "(", fixed = TRUE)
})

test_that("an area with no values at all does not warn", {
  local_no_font()
  data <- lha_rows()
  data <- data[data$area %in% c("Comox Valley", "Island Health"), ]
  data$value[data$area == "Comox Valley"] <- NA
  layouts <- c("lines", "small_multiples", "hsda_spotlight")
  if (requireNamespace("patchwork", quietly = TRUE)) {
    layouts <- c(layouts, "sparkbar", "hsda")
  }
  for (layout in layouts) {
    expect_no_warning(islh_trend_plot(data, layout = layout))
  }
})

test_that("the dumbbell legend names the periods the areas cover", {
  local_no_font()
  data <- rbind(
    district_rows(),
    data.frame(area = "Island Health", period = 2010, value = 1)
  )
  plot <- suppressMessages(islh_trend_plot(data, layout = "dumbbell"))
  expect_match(plot$labels$subtitle, "Open: 2019 \u00b7 Filled: 2024")
})

test_that("a change that rounds to zero has no plus sign", {
  local_no_font()
  data <- data.frame(
    area = "A",
    period = 1:2,
    value = c(0.5, 0.5001)
  )
  plot <- islh_trend_plot(data, layout = "dumbbell", format = "percent")
  expect_equal(plot$data$.label, "50% (0.0 pp)")
})

test_that("a long epidemic curve is labelled by year", {
  local_no_font()
  labels_of <- function(months) {
    data <- data.frame(
      month = seq(as.Date("2015-01-01"), by = "month", length.out = months),
      cases = 1
    )
    built <- ggplot2::ggplot_build(islh_epi_curve(data, month, cases))
    labels <- built$layout$panel_params[[1]]$x$get_labels()
    labels[!is.na(labels)]
  }
  long <- labels_of(132)
  expect_true(all(grepl("^[0-9]{4}$", long)))
  expect_lte(length(long), 11L)
  # Two years are still labelled by quarter.
  expect_true(all(grepl("^[A-Z][a-z]{2}\n[0-9]{4}$", labels_of(24))))
})

test_that("islh_plotly() keeps value labels, beside their points", {
  skip_if_not_installed("plotly")
  skip_if_not_installed("htmlwidgets")
  local_no_font()
  text_traces <- function(plot) {
    traces <- islh_plotly(plot, embed_fonts = FALSE)$x$data
    Filter(function(trace) identical(trace$mode, "text"), traces)
  }
  dumbbell <- islh_trend_plot(hsda_rows(), layout = "dumbbell")
  expect_no_warning(traces <- text_traces(dumbbell))
  text <- unlist(lapply(traces, function(trace) trace$text))
  expect_contains(text, dumbbell$data$.label)
  # The plot passed in keeps its boxed labels.
  expect_true(any(vapply(
    dumbbell$layers,
    function(layer) inherits(layer$geom, "GeomLabel"),
    logical(1)
  )))

  traces <- text_traces(islh_trend_plot(hsda_rows()))
  sides <- unique(unlist(lapply(traces, function(trace) trace$textposition)))
  expect_equal(sides, "middle right")

  skip_if_not_installed("patchwork")
  expect_error(
    islh_plotly(islh_trend_plot(lha_rows(), layout = "sparkbar")),
    "combines several plots"
  )
})

test_that("cached themes follow the size, grid and font", {
  local_no_font()
  expect_identical(theme_islh(), theme_islh())
  expect_equal(theme_islh(11)$text$size, 11)
  expect_equal(theme_islh(20)$text$size, 20)
  expect_false(identical(theme_islh(grid = "x"), theme_islh(grid = "y")))
  .islh_state$font <- "Noto Sans"
  expect_equal(theme_islh()$text$family, "Noto Sans")
  .islh_state$font <- ""
  expect_equal(theme_islh()$text$family, "")
})

test_that("number labels are the same however many values are written", {
  x <- c(-1234.56, -0.04, 0, 0.25, 999.94, 999.95, 1e6, NA, 0.25)
  expect_equal(
    islh_label_rate(x),
    c(
      "-1,234.6",
      "0.0",
      "0.0",
      "0.3",
      "999.9",
      "1,000.0",
      "1,000,000.0",
      NA,
      "0.3"
    )
  )
  expect_equal(islh_label_rate(x), vapply(x, islh_label_rate, ""))
  expect_equal(islh_label_rate(1234.5, big_mark = ""), "1234.5")
})
