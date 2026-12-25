visits <- data.frame(
  period = rep(2024:2025, each = 2),
  category = rep(c("In person", "Virtual"), 2),
  value = c(1200, 300, 1000, 40)
)

test_that("islh_stack_bars() writes counts and totals", {
  local_font_off()
  plot <- islh_stack_bars(visits)
  expect_equal(
    ggplot2::layer_data(plot, 2)$label[
      order(ggplot2::layer_data(plot, 2)$x, ggplot2::layer_data(plot, 2)$y)
    ],
    # 40 is under 8% of the longest bar, so it is not written.
    c("1,200", "300", "1,000", NA)
  )
  totals <- ggplot2::layer_data(plot, 3)
  expect_equal(totals$label, c("1,500", "1,040"))
  expect_equal(totals$y, c(1500, 1040))

  bare <- islh_stack_bars(visits, totals = FALSE, labels = FALSE)
  expect_length(bare$layers, 1L)
  every <- ggplot2::layer_data(islh_stack_bars(visits, min_label = 0), 2)
  expect_contains(every$label, "40")
})

test_that("the first category sits at the base with its label", {
  local_font_off()
  for (horizontal in c(FALSE, TRUE)) {
    plot <- islh_stack_bars(visits, horizontal = horizontal)
    bars <- ggplot2::layer_data(plot, 1)
    base <- bars[bars$ymin == 0, ]
    expect_equal(unique(base$fill), islh_hex("blue", 35))
    expect_setequal(base$ymax, c(1200, 1000))
    text <- ggplot2::layer_data(plot, 2)
    expect_setequal(text$y[text$label %in% c("1,200", "1,000")], c(600, 500))
  }
  # Across, the first bar sits at the top.
  expect_equal(levels(plot$data$.x), c("2025", "2024"))
})

test_that("a bar with a missing count gets no total and a message", {
  local_font_off()
  visits$value[4] <- NA
  expect_message(plot <- islh_stack_bars(visits), "2025")
  expect_equal(ggplot2::layer_data(plot, 3)$label, c("1,500", NA))
  expect_no_warning(ggplot2::ggplotGrob(plot))
  expect_no_message(islh_stack_bars(visits, totals = FALSE))
})

test_that("a category with no row for a bar counts as zero", {
  local_font_off()
  expect_no_message(plot <- islh_stack_bars(visits[-4, ]))
  expect_equal(ggplot2::layer_data(plot, 3)$label, c("1,500", "1,000"))
})

test_that("facets total each bar in its own panel", {
  local_font_off()
  data <- rbind(
    transform(visits, area = "South"),
    transform(visits, area = "North", value = value * 2)
  )
  plot <- islh_stack_bars(data, facet = area)
  totals <- ggplot2::layer_data(plot, 3)
  expect_equal(
    totals$label[order(totals$PANEL, totals$x)],
    c("3,000", "2,080", "1,500", "1,040")
  )
})

test_that("colours follow category names and set readable text", {
  local_font_off()
  colours <- c(Virtual = "#003053", "In person" = "#FFFFFF", Other = "red")
  plot <- islh_stack_bars(visits, colours = colours, min_label = 0)
  bars <- ggplot2::layer_data(plot, 1)
  expect_equal(unique(bars$fill[bars$ymin == 0]), "#FFFFFF")
  text <- ggplot2::layer_data(plot, 2)
  expect_equal(
    unique(as.character(text$colour[text$label == "1,200"])),
    islh_hex("grey", 10)
  )
  expect_equal(
    unique(as.character(text$colour[text$label == "300"])),
    islh_brand("white")
  )

  expect_error(islh_stack_bars(visits, colours = "#003053"), "1 colour for 2")
  expect_error(islh_stack_bars(visits, colours = c(Virtual = "red")), "named")
  expect_error(islh_stack_bars(visits, colours = c("a", "b")), "must be col")
})

test_that("islh_stack_bars() explains data it cannot stack", {
  expect_error(islh_stack_bars(transform(visits, value = -value)), "negative")
  expect_error(
    islh_stack_bars(transform(visits, value = value / 1200)),
    "islh_share_bars"
  )
  many <- data.frame(period = 1, category = letters[1:5], value = 1)
  expect_error(islh_stack_bars(many), "at most 4")
  expect_error(islh_stack_bars(rbind(visits, visits)), "more than one row")
  expect_error(islh_stack_bars(visits, min_label = 2), "0 to 1")
  visits$category[1] <- NA
  expect_error(islh_stack_bars(visits), "category")
})

test_that("islh_share_bars() leaves out a bar whose whole is unknown", {
  local_font_off()
  visits$value[4] <- NA
  expect_message(plot <- islh_share_bars(visits), "2025")
  expect_equal(plot$data$.share, c(0.8, 0.2, NA, NA))
  expect_equal(
    stats::na.omit(ggplot2::layer_data(plot, 2)$label),
    c("80%", "20%"),
    ignore_attr = TRUE
  )
  expect_no_warning(built <- ggplot2::ggplot_build(plot))
  # The year keeps its place on the axis.
  expect_equal(
    built$layout$panel_params[[1]]$x$get_labels(),
    c("2024", "2025")
  )

  visits$value[2] <- NA
  expect_error(islh_share_bars(visits), "no shares to draw")
})

test_that("islh_share_bars() is unchanged when nothing is missing", {
  local_font_off()
  expect_no_message(plot <- islh_share_bars(visits))
  expect_equal(plot$data$.share, c(0.8, 0.2, 1000 / 1040, 40 / 1040))
  expect_no_message(gap <- islh_share_bars(visits[-4, ]))
  expect_equal(gap$data$.share, c(0.8, 0.2, 1))
})
