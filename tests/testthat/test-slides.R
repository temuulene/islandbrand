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

comparison_rows <- function() {
  trends <- islh_example_trends()
  trends[trends$area %in% c("Island Health", "British Columbia"), ]
}

test_that("islh_example_trends() is complete and adds up", {
  trends <- islh_example_trends()
  expect_equal(nrow(trends), 190L)
  expect_named(
    trends,
    c(
      "area",
      "area_code",
      "area_level",
      "hsda",
      "period",
      "cases",
      "population",
      "value",
      "lower",
      "upper"
    )
  )
  lha <- trends[trends$area_level == "LHA" & trends$period == 2024, ]
  hsda <- trends[trends$area_level == "HSDA" & trends$period == 2024, ]
  islh <- trends[trends$area_level == "Island Health" & trends$period == 2024, ]
  bc <- trends[
    trends$area_level == "British Columbia" & trends$period == 2024,
  ]
  expect_equal(sum(lha$cases), islh$cases)
  expect_false(anyNA(lha$area_code))
  expect_setequal(hsda$area_code, c("41", "42", "43"))
  expect_true(is.na(islh$area_code) && is.na(bc$area_code))
  expect_true(all(trends$lower <= trends$value & trends$value <= trends$upper))
})

test_that("islh_trend_plot() fixes comparator colours and labels line ends", {
  local_font_off()
  plot <- islh_trend_plot(comparison_rows())
  expect_s3_class(plot, "ggplot")
  built <- ggplot2::ggplot_build(plot)

  lines <- built$data[[which(vapply(
    plot$layers,
    function(l) inherits(l$geom, "GeomLine"),
    logical(1)
  ))]]
  expect_setequal(
    unique(lines$colour),
    c(islh_hex("blue", 20), islh_hex("grey", 45))
  )
  expect_setequal(unique(lines$linetype), c("solid", "22"))

  text <- built$data[[which(vapply(
    plot$layers,
    function(l) inherits(l$geom, "GeomText"),
    logical(1)
  ))]]
  expect_setequal(
    trimws(text$label),
    c("Island Health: 534.4", "BC: 448.4")
  )
  # Official names remain available on demand.
  official <- islh_trend_plot(comparison_rows(), area_names = "official")
  off_text <- ggplot2::ggplot_build(official)$data[[which(vapply(
    official$layers,
    function(l) inherits(l$geom, "GeomText"),
    logical(1)
  ))]]
  expect_setequal(
    trimws(off_text$label),
    c("Island Health: 534.4", "British Columbia: 448.4")
  )
  expect_true(all(.islh_contrast_ratio(text$colour, "#FFFFFF") >= 4.5))
  # No legend: the lines are named at their ends.
  expect_equal(plot$theme$legend.position, "none")
  # Auto zero frames rates sitting well above zero instead of wasting space.
  expect_gt(built$layout$panel_params[[1]]$y.range[1], 300)
})

test_that("islh_trend_plot() accepts short names and other column names", {
  local_font_off()
  data <- data.frame(
    yr = rep(2020:2022, 2),
    place = rep(c("BC", "Central Island"), each = 3),
    rate = c(10, 11, 12, 14, 15, 16)
  )
  plot <- islh_trend_plot(data, x = yr, y = rate, group = place)
  built <- ggplot2::ggplot_build(plot)
  colours <- unique(built$data[[1]]$colour)
  hsda <- islh_areas("hsda")
  expect_setequal(colours, c(islh_hex("grey", 45), hsda$line_colour[2]))
})

test_that("many LHA lines default to hsda_spotlight and support all LHA layouts", {
  local_font_off()
  trends <- islh_example_trends()
  lha <- trends[
    trends$area_level %in% c("LHA", "Island Health", "British Columbia"),
  ]

  # Default ("auto") draws a 3-panel HSDA spotlight plot with a message.
  expect_message(
    spot_auto <- islh_trend_plot(lha, y_title = "Rate per 100,000"),
    "hsda_spotlight"
  )
  expect_s3_class(spot_auto, "ggplot")
  expect_false(inherits(spot_auto, "patchwork"))
  built_auto <- ggplot2::ggplot_build(spot_auto)
  expect_equal(nlevels(built_auto$layout$layout$PANEL), 3L)

  # Dumbbell grouped by HSDA and flat ranked dumbbell without HSDA grouping.
  dumb <- islh_trend_plot(lha, layout = "dumbbell", y_title = "Rate per 100,000")
  expect_s3_class(dumb, "ggplot")
  built_dumb <- ggplot2::ggplot_build(dumb)
  expect_equal(nlevels(built_dumb$layout$layout$.hsda), 3L)

  flat_dumb <- islh_trend_plot(lha, layout = "dumbbell", group_by = "none")
  expect_s3_class(flat_dumb, "ggplot")
  expect_equal(nrow(flat_dumb$data), 14L)

  # Redesigned small multiples: aligned grid, min-max band, two-line headers.
  expect_message(
    sm <- islh_trend_plot(lha, layout = "small_multiples", group_by = "none"),
    NA
  )
  built <- ggplot2::ggplot_build(sm)
  expect_equal(nlevels(built$layout$layout$PANEL), 14L)
  expect_equal(max(built$layout$layout$COL), 5L)
  expect_equal(max(built$layout$layout$ROW), 3L)

  latest <- lha[lha$period == 2024 & lha$area_level == "LHA", ]
  expected <- latest$area[order(-latest$value)]
  expect_equal(levels(built$layout$layout$.panel), expected)
  expect_match(sm$labels$caption, "Shaded band")
  expect_match(sm$labels$caption, "Dark blue: Island Health")

  # Legacy peer-lines context remains available.
  sm_lines <- islh_trend_plot(
    lha,
    layout = "small_multiples",
    context = "lines"
  )
  expect_match(sm_lines$labels$caption, "Grey lines")

  # 3-panel HSDA spotlight highlights extremes or named areas.
  spot <- islh_trend_plot(lha, layout = "hsda_spotlight")
  built_spot <- ggplot2::ggplot_build(spot)
  expect_equal(nlevels(built_spot$layout$layout$PANEL), 3L)
  spot_named <- islh_trend_plot(
    lha,
    layout = "hsda_spotlight",
    highlight = c("Alberni/Clayoquot", "Greater Victoria")
  )
  expect_s3_class(spot_named, "ggplot")
})

test_that("sparkbar and hsda row layouts render cleanly with patchwork", {
  skip_if_not_installed("patchwork")
  local_font_off()
  trends <- islh_example_trends()
  lha <- trends[
    trends$area_level %in% c("LHA", "Island Health", "British Columbia"),
  ]

  spark <- islh_trend_plot(
    lha,
    lower = lower,
    upper = upper,
    layout = "sparkbar",
    y_title = "Rate per 100,000"
  )
  expect_s3_class(spark, "patchwork")
  expect_length(spark, 2L)

  plot <- islh_trend_plot(
    lha,
    layout = "hsda",
    y_title = "Rate per 100,000"
  )
  expect_s3_class(plot, "patchwork")
  # A key, then South, Central and North.
  expect_length(plot, 4L)
  rows <- lapply(2:4, function(i) plot[[i]])
  expect_equal(
    vapply(
      rows,
      function(row) nlevels(row$layers[[1]]$data$.panel),
      integer(1)
    ),
    c(4L, 6L, 4L)
  )
  expect_equal(
    vapply(rows, function(row) row$labels$y, character(1)),
    c("South\nIsland", "Central\nIsland", "North\nIsland")
  )
  limits <- lapply(rows, function(row) row$scales$get_scales("y")$limits)
  expect_true(all(vapply(limits, identical, logical(1), limits[[1]])))
  expect_equal(plot$patches$annotation$subtitle, "Rate per 100,000")
  central <- levels(rows[[2]]$layers[[1]]$data$.panel)
  expect_equal(central[1], "Alberni/Clayoquot")

  path <- withr::local_tempfile(fileext = ".png")
  skip_if_not_installed("ragg")
  expect_no_warning(islh_save_plot(path, plot, preset = "phs_wide", dpi = 40))
  expect_no_warning(islh_save_plot(path, spark, preset = "phs_wide", dpi = 40))

  groups <- data.frame(
    period = rep(1:2, 6),
    area = rep(letters[1:6], each = 2),
    value = 1
  )
  expect_error(islh_trend_plot(groups, layout = "hsda"), "local health area")
  expect_error(
    islh_trend_plot(groups, layout = "hsda_spotlight"),
    "local health area"
  )
})

test_that("layout can be chosen, and lines refuse too many groups", {
  local_font_off()
  data <- comparison_rows()
  expect_error(
    islh_trend_plot(data, layout = "small_multiples"),
    "at least one group"
  )
  plot <- islh_trend_plot(
    data,
    comparators = "Island Health",
    layout = "small_multiples"
  )
  expect_equal(levels(plot$layers[[1]]$data$.panel), "British Columbia")
  expect_match(plot$labels$caption, "Dark blue")

  groups <- data.frame(
    period = rep(1:3, 8),
    area = rep(paste("Group", 1:8), each = 3),
    value = 1:24
  )
  expect_error(islh_trend_plot(groups, layout = "lines"), "too many")
  plot <- islh_trend_plot(
    groups,
    layout = "small_multiples",
    context = "lines",
    sort = FALSE
  )
  built <- ggplot2::ggplot_build(plot)
  expect_equal(levels(built$layout$layout$.panel), paste("Group", 1:8))
  expect_match(plot$labels$caption, "the other groups")

  groups$set <- rep(c("a", "b"), each = 12)
  plot <- islh_trend_plot(groups, facet = set)
  expect_equal(nlevels(ggplot2::ggplot_build(plot)$layout$layout$PANEL), 2L)
  expect_error(
    islh_trend_plot(groups, facet = set, layout = "small_multiples"),
    "arranges the groups itself"
  )
})

test_that("islh_trend_plot() spreads labels that would overlap", {
  labels <- .islh_spread_labels(c(10, 10.1, 10.2, 50), gap = 2)
  expect_true(all(diff(sort(labels)) >= 2 - 1e-9))
  expect_equal(labels[4], 50)
  expect_equal(mean(labels[1:3]), mean(c(10, 10.1, 10.2)))
})

test_that("islh_trend_plot() handles period labels, percentages and CI modes", {
  local_font_off()
  data <- data.frame(
    period = rep(c("2021/22", "2022/23", "2023/24"), 2),
    area = rep(c("Island Health", "British Columbia"), each = 3),
    value = c(0.70, 0.72, 0.732, 0.64, 0.65, 0.653)
  )
  plot <- islh_trend_plot(data, format = "percent")
  text <- ggplot2::layer_data(plot, 4)
  expect_setequal(trimws(text$label), c("Island Health: 73%", "BC: 65%"))
  expect_error(
    islh_trend_plot(transform(data, value = value * 100), format = "percent"),
    "divide them"
  )

  # 5 lines with lower/upper default to end-year whiskers instead of ribbons.
  trends <- islh_example_trends()
  hsda <- trends[trends$area_level != "LHA", ]
  auto_ci <- islh_trend_plot(hsda, lower = lower, upper = upper)
  geoms <- vapply(auto_ci$layers, function(l) class(l$geom)[1], character(1))
  expect_true("GeomErrorbar" %in% geoms)
  expect_false("GeomRibbon" %in% geoms)

  rib <- islh_trend_plot(hsda, lower = lower, upper = upper, ci = "ribbon")
  r_geoms <- vapply(rib$layers, function(l) class(l$geom)[1], character(1))
  expect_true("GeomRibbon" %in% r_geoms)
})

test_that("islh_trend_plot() refuses data it would draw wrongly", {
  data <- comparison_rows()
  expect_error(islh_trend_plot(rbind(data, data[1, ])), "more than one row")
  expect_error(islh_trend_plot(data, lower = lower), "both")
  expect_error(islh_trend_plot(data, max_lines = 6), "5 or fewer")
  expect_error(islh_trend_plot(data, y = area), "numeric")
  expect_error(islh_trend_plot(data[0, ]), "at least one row")
  expect_error(islh_trend_plot(data, x = nonsense), "not found")
  expect_error(islh_trend_plot(data, zero = "maybe"), "auto")
})

test_that("islh_bar_compare() uses fixed HSDA/comparator colours and sorts bars", {
  local_font_off()
  trends <- islh_example_trends()
  latest <- trends[trends$period == 2024 & trends$area_level != "LHA", ]
  plot <- islh_bar_compare(latest, lower = lower, upper = upper)
  bars <- ggplot2::layer_data(plot, 1)
  fills <- stats::setNames(bars$fill, levels(plot$data$.area)[bars$x])
  expect_equal(unname(fills["Island Health"]), islh_hex("blue", 20))
  expect_equal(unname(fills["British Columbia"]), islh_hex("grey", 45))
  expect_equal(unname(fills["South Vancouver Island"]), islh_hex("blue", 45))
  expect_equal(unname(fills["Central Vancouver Island"]), islh_hex("fern", 45))
  expect_equal(unname(fills["North Vancouver Island"]), islh_hex("thistle", 50))

  # area_colours = FALSE mutes non-comparator bars to Blue 80.
  muted <- islh_bar_compare(latest, area_colours = FALSE)
  mbars <- ggplot2::layer_data(muted, 1)
  mfills <- stats::setNames(mbars$fill, levels(muted$data$.area)[mbars$x])
  expect_equal(unname(mfills["South Vancouver Island"]), islh_hex("blue", 80))

  # Across, the highest is at the top: the last level.
  expect_equal(
    utils::tail(levels(plot$data$.area), 1),
    "Central Vancouver Island"
  )
  # Values are written with one decimal place.
  expect_equal(
    plot$data$.label[plot$data$.area == "Central Vancouver Island"],
    "580.5"
  )
})

test_that("islh_age_sex_bars() keeps sex colours fixed", {
  local_font_off()
  rates <- data.frame(
    age_group = rep(c("0-19", "20+"), each = 2),
    sex = rep(c("M", "F"), times = 2),
    value = c(1, 2, 3, 4)
  )
  plot <- islh_age_sex_bars(rates)
  bars <- ggplot2::layer_data(plot, 1)
  expect_equal(levels(plot$data$.sex), c("F", "M"))
  expect_setequal(
    unique(bars$fill),
    c(islh_hex("thistle", 55), islh_hex("blue", 35))
  )
  expect_error(islh_age_sex_bars(rbind(rates, rates[1, ])), "more than one row")
})

test_that("islh_season_plot() makes the current season darkest", {
  local_font_off()
  seasons <- expand.grid(
    season_week = 1:5,
    season = c("2023-24", "2024-25", "2025-26")
  )
  seasons$value <- seq_len(nrow(seasons))
  plot <- islh_season_plot(seasons)
  lines <- ggplot2::layer_data(plot, 1)
  current <- lines$colour[lines$group == 3][1]
  expect_equal(current, islh_hex("blue", 20))
  expect_true(all(
    lines$colour[lines$group != 3] %in%
      islh_hex("grey", c(60, 65, 70, 75, 80, 85))
  ))
  text <- ggplot2::layer_data(plot, 3)
  expect_setequal(text$label, c("2024-25", "2025-26: 15"))

  dated <- data.frame(season_week = Sys.Date(), season = "a", value = 1)
  expect_error(islh_season_plot(dated), "calendar date")
  expect_error(islh_season_plot(seasons, current = "1999"), "one season")
})

test_that("islh_share_bars() writes shares in readable colours", {
  local_font_off()
  cases <- data.frame(
    period = rep(2024:2025, each = 3),
    category = rep(c("A", "B", "C"), 2),
    value = c(70, 26, 4, 50, 25, 25)
  )
  plot <- islh_share_bars(cases)
  expect_equal(plot$data$.share[1:3], c(0.70, 0.26, 0.04))
  text <- ggplot2::layer_data(plot, 2)
  # 4% is below the default minimum, so it is not written.
  expect_setequal(stats::na.omit(text$label), c("70%", "26%", "50%", "25%"))
  fills <- .islh_pal_lines()[1:3]
  expect_true(all(
    pmax(
      .islh_contrast_ratio("#FFFFFF", fills),
      .islh_contrast_ratio(islh_hex("grey", 10), fills)
    ) >=
      4.5
  ))
  expect_error(islh_share_bars(transform(cases, value = -value)), "negative")
  many <- data.frame(period = 1, category = letters[1:6], value = 1)
  expect_error(islh_share_bars(many), "at most 5")
})

test_that("islh_stat_callout() builds the comparison sentence", {
  local_font_off()
  # Long notes wrap onto two lines; compare their words.
  labels_of <- function(plot) {
    labels <- unlist(lapply(plot$layers, function(layer) {
      layer$aes_params$label
    }))
    gsub("\n", " ", labels, fixed = TRUE)
  }
  rate <- islh_stat_callout(
    data.frame(
      value = 532.3,
      reference_value = 449.1,
      direction = "higher",
      reference_name = "British Columbia",
      type = "rate",
      per = 100000
    ),
    label = "Island Health"
  )
  expect_contains(
    labels_of(rate),
    c("532.3", "Island Health", "per 100,000", "19% higher than BC (449.1)")
  )
  pct <- islh_stat_callout(
    0.732,
    reference = 0.653,
    direction = "higher",
    reference_label = "British Columbia",
    format = "percent"
  )
  expect_contains(labels_of(pct), c("73%", "7.9 points higher than BC (65%)"))
  twice <- islh_stat_callout(10, reference = 4, direction = "higher")
  expect_contains(labels_of(twice), "2.5 times the comparison (4.0)")
  similar <- islh_stat_callout(41.2, reference = 40.1, direction = "similar")
  expect_contains(labels_of(similar), "Similar to the comparison (40.1)")

  expect_equal(
    .islh_callout_arrow_colour("higher", "better"),
    islh_brand("success")
  )
  expect_equal(
    .islh_callout_arrow_colour("higher", "worse"),
    islh_brand("danger")
  )
  expect_equal(
    .islh_callout_arrow_colour("lower", "neutral"),
    islh_hex("grey", 35)
  )
  expect_error(islh_stat_callout(1, direction = "up"), "higher")
  expect_error(islh_stat_callout(data.frame(value = 1:2)), "one-row")
})

test_that("qualitative and line palettes separate lightness for colour vision", {
  qual <- .islh_pal_qualitative(5)
  lines <- .islh_pal_lines()
  expected <- c(
    islh_hex("blue", 35),
    islh_hex("thistle", 60),
    islh_hex("fern", 40),
    islh_hex("cedar", 60)
  )
  expect_equal(qual[1:4], expected)
  expect_equal(lines[1:4], expected)
  expect_true(all(.islh_contrast_ratio(qual, "#FFFFFF") >= 3))
  expect_true(all(.islh_contrast_ratio(lines, "#FFFFFF") >= 3))
})

test_that("end-year confidence whiskers dodge apart when intervals overlap", {
  local_font_off()
  trends <- islh_example_trends()
  hsda <- trends[trends$area_level != "LHA", ]
  plot <- islh_trend_plot(hsda, lower = lower, upper = upper)
  eb_idx <- which(vapply(
    plot$layers,
    function(l) inherits(l$geom, "GeomErrorbar"),
    logical(1)
  ))
  expect_length(eb_idx, 1L)
  eb <- ggplot2::layer_data(plot, eb_idx)
  # Central, North and Island Health overlap at 2024, so at least 2 distinct
  # x columns are used instead of stacking every whisker at x = 2024.
  expect_gte(length(unique(round(eb$x, 4))), 2L)
})

test_that("auto-layout message only suggests layouts that work on the data", {
  local_font_off()
  trends <- islh_example_trends()
  lha <- trends[trends$area_level != "HSDA", ]
  msgs_lha <- character()
  withCallingHandlers(
    islh_trend_plot(lha),
    message = function(m) {
      msgs_lha <<- c(msgs_lha, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  joined_lha <- paste(msgs_lha, collapse = " ")
  expect_match(joined_lha, "hsda_spotlight")
  expect_match(joined_lha, "dumbbell")
  expect_no_match(joined_lha, '"lines"')

  other <- data.frame(
    period = rep(2020:2024, each = 6),
    area = rep(paste("Group", 1:6), 5),
    value = seq_len(30)
  )
  msgs_other <- character()
  withCallingHandlers(
    islh_trend_plot(other),
    message = function(m) {
      msgs_other <<- c(msgs_other, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  joined_other <- paste(msgs_other, collapse = " ")
  expect_match(joined_other, "dumbbell")
  expect_match(joined_other, "sparkbar")
  expect_no_match(joined_other, "hsda_spotlight")
  expect_no_match(joined_other, '"lines"')
})

test_that("dumbbell, sparkbar and spotlight value labels use knockout backgrounds", {
  local_font_off()
  trends <- islh_example_trends()
  lha <- trends[trends$area_level != "HSDA", ]
  db <- islh_trend_plot(lha, layout = "dumbbell")
  expect_true(any(vapply(
    db$layers,
    function(l) inherits(l$geom, "GeomLabel"),
    logical(1)
  )))

  sp <- islh_trend_plot(lha, layout = "hsda_spotlight")
  expect_true(any(vapply(
    sp$layers,
    function(l) inherits(l$geom, "GeomLabel"),
    logical(1)
  )))

  skip_if_not_installed("patchwork")
  sb <- islh_trend_plot(lha, layout = "sparkbar", lower = lower, upper = upper)
  expect_true(any(vapply(
    sb[[2]]$layers,
    function(l) inherits(l$geom, "GeomLabel"),
    logical(1)
  )))
})

test_that("age-sex spare categories use colour-vision-safe Fern 40 and Cedar 60", {
  cols <- .islh_sex_colours(c("Female", "Male", "Another gender", "Unknown"))
  expect_equal(
    unname(cols),
    c(
      islh_hex("thistle", 55),
      islh_hex("blue", 35),
      islh_hex("fern", 40),
      islh_hex("cedar", 60)
    )
  )
})

test_that("hsda_spotlight uses HSDA colours for both highest and lowest areas", {
  local_font_off()
  trends <- islh_example_trends()
  lha <- trends[trends$area_level != "HSDA", ]
  plot <- islh_trend_plot(lha, layout = "hsda_spotlight")
  # Layer 3 is the highlighted spotlight lines.
  spot_cols <- unique(ggplot2::layer_data(plot, 3)$colour)
  expect_setequal(spot_cols, unname(.islh_hsda_focus_colours()))
  expect_false(islh_hex("grey", 25) %in% spot_cols)
})

test_that("layouts without confidence limits inform when lower/upper are passed", {
  local_font_off()
  trends <- islh_example_trends()
  lha <- trends[trends$area_level != "HSDA", ]
  expect_message(
    islh_trend_plot(lha, lower = lower, upper = upper, layout = "hsda_spotlight"),
    "sparkbar"
  )
  expect_message(
    islh_trend_plot(lha, lower = lower, upper = upper, layout = "dumbbell"),
    "sparkbar"
  )
  expect_no_message(
    islh_trend_plot(
      lha,
      lower = lower,
      upper = upper,
      layout = "hsda_spotlight",
      ci = "none"
    )
  )
})

test_that("hsda_spotlight warns when a highlight name does not match", {
  local_font_off()
  trends <- islh_example_trends()
  lha <- trends[trends$area_level != "HSDA", ]
  expect_warning(
    islh_trend_plot(
      lha,
      layout = "hsda_spotlight",
      highlight = c("Comox Vally", "Oceanside")
    ),
    "Comox Vally"
  )
})

test_that("hsda row key shows each HSDA colour rather than a single blue line", {
  local_font_off()
  skip_if_not_installed("patchwork")
  trends <- islh_example_trends()
  lha <- trends[trends$area_level != "HSDA", ]
  plot <- islh_trend_plot(lha, layout = "hsda")
  key_plot <- plot[[1]]
  # Patchwork wraps the key ggplot inside wrap_elements().
  key_obj <- key_plot$patches$plots[[1]]
  if (is.null(key_obj)) {
    key_obj <- key_plot
  }
  # Also verify the helper directly for its colour entries.
  parts <- .islh_small_multiples_parts(
    transform(
      lha,
      .x = period,
      .y = value,
      .group = as.character(area),
      .facet = NA
    ),
    .islh_group_styles(unique(as.character(lha$area)), c("Island Health", "British Columbia")),
    .islh_value_format("rate"),
    sort = TRUE,
    group_by = "hsda",
    area_names = "short"
  )
  key <- .islh_trend_key(
    parts,
    .islh_group_styles(unique(as.character(lha$area)), c("Island Health", "British Columbia")),
    .islh_value_format("rate"),
    base_size = 13,
    context = "range",
    rows = islh_areas("hsda")$name
  )
  keys <- levels(key$data$key)
  expect_contains(keys, c("South", "Central", "North"))
  expect_false("This area" %in% keys)
})

