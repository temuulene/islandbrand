# Regression tests for the review of the slide figures. Each test names the
# behaviour it protects.

local_font_off <- function(env = parent.frame()) {
  old <- get0("font", .islh_state, inherits = FALSE)
  assign("font", "", envir = .islh_state)
  withr::defer(
    if (is.null(old)) {
      rm("font", envir = .islh_state)
    } else {
      assign("font", old, envir = .islh_state)
    },
    envir = env
  )
}

layer_of <- function(plot, geom) {
  which(vapply(
    plot$layers,
    function(layer) inherits(layer$geom, geom),
    logical(1)
  ))
}

hsda_with <- function(bc_name = "British Columbia") {
  trends <- islh_example_trends()
  data <- trends[trends$area_level %in% c("HSDA", "British Columbia"), ]
  data$area[data$area == "British Columbia"] <- bc_name
  data
}

test_that("a comparator the package does not know is still a comparator", {
  local_font_off()
  data <- hsda_with("Canada")
  styles <- .islh_group_styles(unique(data$area), "canada ")
  canada <- styles[styles$level == "Canada", ]
  expect_equal(canada$role, "comparator")
  expect_equal(canada$colour, islh_hex("grey", 25))
  expect_equal(canada$linetype, "42")

  # It is left out of the line count, and copied into every panel.
  groups <- data.frame(
    period = rep(1:2, 7),
    area = rep(c(paste("Group", 1:6), "Total"), each = 2),
    value = 1:14
  )
  expect_error(
    islh_trend_plot(groups, comparators = character(), layout = "lines"),
    "too many"
  )
  plot <- islh_trend_plot(
    groups,
    comparators = "Total",
    layout = "small_multiples"
  )
  comps <- plot$layers[[2]]$data
  expect_equal(unique(comps$.group), "Total")
  expect_equal(length(unique(comps$.panel)), 6L)

  # Bars highlight it rather than giving it the light blue of other areas.
  latest <- data[data$period == 2024, ]
  bars <- islh_bar_compare(latest, comparators = "Canada")
  fills <- ggplot2::layer_data(bars, 1)
  canada_bar <- fills$fill[levels(bars$data$.area)[fills$x] == "Canada"]
  expect_equal(canada_bar, islh_hex("grey", 25))
})

test_that("comparators are drawn under the areas, whatever their names", {
  local_font_off()
  trends <- islh_example_trends()
  plot <- islh_trend_plot(trends[trends$area_level != "LHA", ])
  lines <- ggplot2::layer_data(plot, layer_of(plot, "GeomLine"))
  first_two <- unique(lines$colour[lines$group %in% 1:2])
  expect_setequal(first_two, c(islh_hex("blue", 20), islh_hex("grey", 45)))
})

test_that("the current season is drawn last, even when it is not the latest", {
  local_font_off()
  seasons <- expand.grid(
    season_week = 1:5,
    season = c("2022-23", "2023-24", "2024-25")
  )
  seasons$value <- seq_len(nrow(seasons))
  plot <- islh_season_plot(seasons, current = "2023-24")
  lines <- ggplot2::layer_data(plot, 1)
  top <- lines$colour[lines$group == max(lines$group)][1]
  expect_equal(top, islh_hex("blue", 20))

  # A numeric season can be named as a number.
  seasons$season <- rep(2022:2024, each = 5)
  expect_no_error(islh_season_plot(seasons, current = 2023))
})

test_that("season labels move apart only when their lines end close by", {
  local_font_off()
  seasons <- expand.grid(season_week = 1:30, season = c("2024-25", "2025-26"))
  seasons$value <- 50
  seasons <- seasons[
    !(seasons$season == "2025-26" & seasons$season_week > 15),
  ]
  plot <- islh_season_plot(seasons)
  text <- ggplot2::layer_data(plot, 3)
  # Same height, 15 weeks apart: both stay at their own line ends.
  expect_equal(text$y, c(50, 50))
})

test_that("end labels near zero stay above the axis", {
  labels <- .islh_spread_by_x(
    x = c(10, 10, 10),
    y = c(0, 0.1, 0.2),
    gap = 1,
    tolerance = 1,
    floor = 0
  )
  expect_gte(min(labels), 0)
  expect_true(all(diff(sort(labels)) >= 1 - 1e-9))
  # Far apart along x, they are left alone.
  far <- .islh_spread_by_x(c(1, 50), c(5, 5), gap = 1, tolerance = 5)
  expect_equal(far, c(5, 5))
})

test_that("empty inputs give empty character vectors", {
  expect_identical(islh_label_pct(numeric(0)), character(0))
  expect_identical(islh_label_rate(numeric(0)), character(0))
  expect_identical(islh_area_name(character(0)), character(0))
})

test_that("percentage axes write every tick with the same decimals", {
  expect_equal(
    .islh_pct_axis(c(0, 0.005, 0.01, 0.015, 0.02)),
    c("0.0%", "0.5%", "1.0%", "1.5%", "2.0%")
  )
  expect_equal(.islh_pct_axis(c(0, 0.25, 0.5)), c("0%", "25%", "50%"))
  expect_equal(islh_label_pct(c(0, 0.0004)), c("0%", "0.0%"))
})

test_that("age and sex bars keep count breaks whole and slots even", {
  local_font_off()
  counts <- data.frame(
    age_group = c("0-19", "0-19", "20+"),
    sex = c("F", "M", "F"),
    value = c(1, 3, 5)
  )
  plot <- islh_age_sex_bars(counts, format = "count")
  breaks <- ggplot2::ggplot_build(plot)$layout$panel_params[[1]]$y$breaks
  breaks <- stats::na.omit(breaks)
  expect_true(all(breaks == round(breaks)))
  # The missing male 20+ bar keeps its slot: female 20+ is no wider.
  bars <- ggplot2::layer_data(plot, 1)
  widths <- bars$xmax - bars$xmin
  expect_equal(max(widths), min(widths))
  expect_error(
    islh_age_sex_bars(transform(counts, value = NA_real_)),
    "no values"
  )
})

test_that("every figure refuses a value column with nothing in it", {
  trends <- islh_example_trends()
  empty <- trends[trends$area_level == "HSDA", ]
  empty$value <- NA_real_
  expect_error(islh_trend_plot(empty), "no values")
  expect_error(islh_bar_compare(empty), "no values")
  seasons <- data.frame(season_week = 1:3, season = "a", value = NA_real_)
  expect_error(islh_season_plot(seasons), "no values")
})

test_that("confidence limits are checked like the values", {
  trends <- islh_example_trends()
  data <- trends[trends$area_level == "HSDA" & trends$period == 2024, ]
  data$value <- data$value / 1000
  data$lower <- data$lower / 1000
  expect_error(
    islh_bar_compare(data, lower = lower, upper = upper, format = "percent"),
    "upper"
  )
})

test_that("bars handle negative values, columns and facets", {
  local_font_off()
  change <- data.frame(
    area = c("South Island", "Central Island", "North Island"),
    value = c(-12.5, 4.2, 8.8),
    year = 2024
  )
  plot <- islh_bar_compare(change, horizontal = FALSE, facet = year)
  text <- ggplot2::layer_data(plot, layer_of(plot, "GeomText"))
  south <- text[text$label == "-12.5", ]
  expect_equal(south$vjust, 1.5)
  expect_lt(
    ggplot2::ggplot_build(plot)$layout$panel_params[[1]]$y.range[1],
    -12.5
  )
  change$year[1] <- NA
  expect_error(islh_bar_compare(change, facet = year), "missing values")
})

test_that("ordered shares run from light to dark", {
  local_font_off()
  cases <- data.frame(
    period = 2025,
    category = c("Mild", "Moderate", "Severe"),
    value = c(60, 30, 10)
  )
  plot <- islh_share_bars(cases, ordered = TRUE, horizontal = TRUE)
  fills <- unique(ggplot2::layer_data(plot, 1)[c("group", "fill")])
  mild <- fills$fill[fills$group == 1]
  severe <- fills$fill[fills$group == 3]
  expect_gt(.islh_lightness(mild), .islh_lightness(severe))
})

test_that("callouts treat missing fields as absent and read counts", {
  local_font_off()
  # Long notes wrap onto two lines; compare their words.
  labels_of <- function(plot) {
    labels <- unlist(lapply(plot$layers, function(layer) {
      layer$aes_params$label
    }))
    unname(gsub("\n", " ", labels, fixed = TRUE))
  }
  row <- data.frame(
    value = 532.3,
    reference_value = NA_real_,
    direction = factor("higher"),
    reference_name = NA_character_,
    type = "count",
    per = NA_real_
  )
  plot <- islh_stat_callout(row)
  expect_equal(labels_of(plot), "532")

  expect_error(islh_stat_callout(73.2, format = "percent"), "per = 100")
  expect_no_error(islh_stat_callout(73.2, format = "percent", per = 100))

  zero <- islh_stat_callout(4, reference = 0, direction = "higher")
  expect_contains(labels_of(zero), "Higher than the comparison (0.0)")
  # A ratio of two or more reads as "times" only when the area is higher.
  odd <- islh_stat_callout(10, reference = 4, direction = "lower")
  expect_false(any(grepl("times", labels_of(odd))))
})

test_that("many areas from one HSDA default to a single-panel spotlight and flat dumbbell", {
  local_font_off()
  trends <- islh_example_trends()
  central <- trends[
    trends$hsda %in% "Central Vancouver Island" & trends$area_level == "LHA",
  ]
  expect_message(plot <- islh_trend_plot(central), "hsda_spotlight")
  expect_false(inherits(plot, "patchwork"))
  built <- ggplot2::ggplot_build(plot)
  expect_equal(nlevels(built$layout$layout$PANEL), 1L)

  dumb <- islh_trend_plot(central, layout = "dumbbell")
  expect_false(".hsda" %in% names(dumb$data))
})

test_that("period labels thin out in small panels, keeping the latest", {
  axis <- .islh_trend_x(sprintf("%d/%02d", 2015:2024, 16:25), n_breaks = 3L)
  expect_equal(axis$scale$breaks, c(2L, 6L, 10L))
  expect_equal(axis$scale$labels, c("2016/17", "2020/21", "2024/25"))
  axis <- .islh_trend_x(sprintf("%d/%02d", 2015:2020, 16:21))
  expect_equal(axis$scale$breaks, 1:6)
})

test_that("dates and times label the axis without repeating", {
  local_font_off()
  data <- data.frame(
    period = rep(seq(as.Date("2026-01-05"), by = "week", length.out = 6), 2),
    area = rep(c("Island Health", "British Columbia"), each = 6),
    value = 1:12
  )
  plot <- islh_trend_plot(data, zero = FALSE)
  labels <- ggplot2::ggplot_build(plot)$layout$panel_params[[1]]$x$get_labels()
  labels <- stats::na.omit(labels)
  expect_false(anyDuplicated(labels) > 0)
  data$period <- as.POSIXct(data$period, tz = "America/Vancouver")
  expect_no_error(islh_trend_plot(data, zero = FALSE))
})

test_that("saving a figure too narrow for its layout warns", {
  skip_if_not_installed("ragg")
  local_font_off()
  trends <- islh_example_trends()
  plot <- suppressMessages(islh_trend_plot(
    trends[trends$area_level == "LHA", ],
    layout = "small_multiples"
  ))
  path <- withr::local_tempfile(fileext = ".png")
  expect_warning(
    islh_save_plot(path, plot, preset = "phs_third", dpi = 20),
    "needs more width"
  )
  expect_no_warning(islh_save_plot(path, plot, preset = "phs_wide", dpi = 20))
})

test_that("legends list areas before comparators whatever names are used", {
  values <- .islh_area_values("hsda", "line_colour")
  keys <- names(values)
  expect_lt(match("South Island", keys), match("Island Health", keys))
  expect_lt(match("South Island", keys), match("BC", keys))
})

test_that("the HSDA layout joins subtitle and axis title without '..'", {
  skip_if_not_installed("patchwork")
  local_font_off()
  trends <- islh_example_trends()
  plot <- suppressMessages(islh_trend_plot(
    trends[trends$area_level == "LHA", ],
    layout = "hsda",
    subtitle = "Simulated data.",
    y_title = "Rate per 100,000"
  ))
  expect_equal(
    plot$patches$annotation$subtitle,
    "Simulated data. Rate per 100,000"
  )
})

test_that("bars without a comparator are dark enough to see", {
  local_font_off()
  yearly <- data.frame(year = 2020:2022, cases = c(3, 5, 4))
  plot <- islh_bar_compare(
    yearly,
    value = cases,
    area = year,
    comparators = character(),
    format = "count",
    sort = FALSE,
    horizontal = FALSE
  )
  fills <- unique(ggplot2::layer_data(plot, 1)$fill)
  expect_equal(fills, islh_hex("blue", 45))
  expect_gte(.islh_contrast_ratio(fills, "#FFFFFF"), 3)
  expect_equal(levels(plot$data$.area), c("2020", "2021", "2022"))
})

test_that("callout notes wrap at the tile's width, whatever the text size", {
  local_font_off()
  note_of <- function(plot) {
    labels <- unlist(lapply(plot$layers, function(layer) {
      layer$aes_params$label
    }))
    unname(labels[grepl("than|Similar", labels)])
  }
  long <- function(size) {
    islh_stat_callout(
      0.732,
      reference = 0.653,
      direction = "higher",
      reference_label = "British Columbia",
      format = "percent",
      base_size = size
    )
  }
  # Larger text wraps sooner; smaller text that fits stays on one line.
  expect_match(note_of(long(18)), "\n", fixed = TRUE)
  expect_false(grepl("\n", note_of(long(8)), fixed = TRUE))
})

test_that("share bars refuse a value column with nothing in it", {
  cases <- data.frame(period = 2025, category = c("A", "B"), value = NA_real_)
  expect_error(islh_share_bars(cases), "no values")
})

test_that("bar error bars with a missing limit draw without a warning", {
  local_font_off()
  data <- data.frame(
    area = c("Island Health", "British Columbia", "South Island"),
    value = c(10, 8, 9),
    lower = c(9, NA, 8),
    upper = c(11, NA, 10)
  )
  plot <- islh_bar_compare(data, lower = lower, upper = upper)
  expect_no_warning(ggplot2::ggplot_build(plot))
})

test_that("a PNG chunk length near the integer limit stops cleanly", {
  int <- function(x) writeBin(as.integer(x), raw(), size = 4L, endian = "big")
  signature <- as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a))
  ihdr <- c(
    int(13L),
    charToRaw("IHDR"),
    int(100L),
    int(50L),
    as.raw(rep(0, 5)),
    int(0L)
  )
  bytes <- c(signature, ihdr, int(2147483640L), charToRaw("tEXt"))
  path <- withr::local_tempfile(fileext = ".png")
  writeBin(bytes, path)
  expect_error(.islh_png_size(path), "does not record its size")
})

test_that("the width warning names a preset at the same text size", {
  skip_if_not_installed("ragg")
  local_font_off()
  trends <- islh_example_trends()
  plot <- suppressMessages(islh_trend_plot(
    trends[trends$area_level == "LHA", ],
    layout = "small_multiples"
  ))
  path <- withr::local_tempfile(fileext = ".png")
  expect_warning(
    islh_save_plot(path, plot, preset = "phs_third", dpi = 20),
    "phs_wide"
  )
  expect_warning(
    islh_save_plot(path, plot, preset = "half_width", dpi = 20),
    "report"
  )
  expect_no_warning(islh_save_plot(path, plot, preset = "report", dpi = 20))
})

test_that("islh_stat_callout() width avoids premature wrap and keeps ordered slots", {
  local_font_off()
  note_of <- function(plot) {
    labels <- unlist(lapply(plot$layers, function(layer) {
      layer$aes_params$label
    }))
    unname(labels[grepl("than|Similar", labels)])
  }
  wide_tile <- islh_stat_callout(
    534.4,
    reference = 448.4,
    direction = "higher",
    label = "Island Health",
    reference_label = "British Columbia",
    unit = "per 100,000",
    base_size = 34,
    width = 9
  )
  expect_false(grepl("\n", note_of(wide_tile), fixed = TRUE))
  slots <- .islh_callout_layout(TRUE, TRUE, 2L)
  expect_gt(slots$label_y, slots$num_y)
  expect_gt(slots$num_y, slots$unit_y)
  expect_gt(slots$unit_y, slots$note_y)
})

test_that("slide figures warn when mixing LHAs and HSDAs in one panel", {
  local_font_off()
  trends <- islh_example_trends()
  expect_warning(
    suppressMessages(islh_trend_plot(trends)),
    "mixes local health areas and HSDAs"
  )
  latest <- trends[trends$period == 2024, ]
  expect_warning(
    islh_bar_compare(latest),
    "mixes local health areas and HSDAs"
  )

  # No warning when separated by facet or when the HSDA is a comparator.
  split_levels <- latest[latest$area_level %in% c("LHA", "HSDA"), ]
  expect_no_warning(islh_bar_compare(split_levels, facet = area_level))

  south <- trends[
    trends$hsda %in% "South Vancouver Island" &
      trends$area_level %in% c("LHA", "HSDA"),
  ]
  expect_no_warning(islh_trend_plot(
    south,
    comparators = "South Vancouver Island"
  ))
})

test_that("islh_stat_callout() writes tiny non-zero differences as Less than 0.1", {
  local_font_off()
  note_of <- function(plot) {
    labels <- unlist(lapply(plot$layers, function(layer) {
      layer$aes_params$label
    }))
    unname(labels[grepl("than|Similar", labels)])
  }
  rate_tile <- islh_stat_callout(
    100.04,
    reference = 100,
    direction = "higher",
    reference_label = "British Columbia",
    width = 8
  )
  expect_equal(note_of(rate_tile), "Less than 0.1% higher than BC (100.0)")

  pct_tile <- islh_stat_callout(
    0.5004,
    reference = 0.5,
    direction = "higher",
    reference_label = "British Columbia",
    format = "percent",
    width = 8
  )
  expect_equal(note_of(pct_tile), "Less than 0.1 points higher than BC (50%)")
})

test_that("a callout can lead with the difference", {
  parts <- function(...) {
    plot <- islh_stat_callout(
      ...,
      reference_label = "BC",
      highlight = "difference"
    )
    callout <- attr(plot, "islh_callout")
    c(callout$number, callout$unit, callout$note)
  }
  expect_equal(
    parts(534.4, reference = 448.4, direction = "higher", unit = "per 100,000"),
    c("19%", "higher than BC", "534.4 vs 448.4 per 100,000")
  )
  expect_equal(
    parts(0.732, reference = 0.653, direction = "higher", format = "percent"),
    c("7.9 points", "higher than BC", "73% vs 65%")
  )
  expect_equal(
    parts(534.4, reference = 200, direction = "higher")[1:2],
    c("2.7 times", "the value for BC")
  )
  expect_equal(
    parts(534.4, reference = 530, direction = "similar")[1:2],
    c("Similar", "to BC")
  )
  expect_equal(
    parts(1, reference = 0, direction = "higher")[1:2],
    c("Higher", "than BC")
  )
  expect_error(
    islh_stat_callout(534.4, highlight = "difference"),
    "needs"
  )
})
