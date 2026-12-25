#' Compare areas in a bar chart with fixed brand colours
#'
#' One bar per area, sorted by value, with each value written at the end of
#' its bar. Island Health and British Columbia keep their fixed colours, Blue
#' 20 and Grey 45. Recognized Island Health areas (HSDAs and LHAs) keep their
#' fixed HSDA colours by default (South in Blue 45, Central in Fern 45, North
#' in Thistle 50), matching [islh_trend_plot()] across every slide. Set
#' `area_colours = FALSE` to draw every non-comparator bar in light Blue 80
#' instead. When only some names match an Island Health area, as with regional
#' districts, none of them takes an HSDA colour. For non-area groups (such as
#' counts by year or leading causes), bars take Blue 45 when no comparator is present, or Blue 80 alongside a
#' comparator.
#'
#' The same function draws counts by year (`area = year`, `format = "count"`,
#' `sort = FALSE`, `horizontal = FALSE`) and ranked causes
#' (`area = cause`), with `comparators = character()`.
#'
#' @inheritSection islh_trend_plot Data shape
#'
#' @param data A data frame with one row per area (and facet).
#' @param value Value column.
#' @param area Area or group column.
#' @param comparators Groups drawn in their fixed comparator colours. Names are
#'   matched as [islh_area_name()] matches them. Use `character()` for none.
#' @param lower,upper Optional confidence-limit columns, drawn as error bars.
#'   Give both or neither.
#' @param facet Optional column for small multiples, such as a year.
#' @param format `"rate"`, `"percent"` (proportions from 0 to 1) or
#'   `"count"`. Sets how values and the axis are written.
#' @param sort Sort bars from highest to lowest. With `FALSE`, bars keep
#'   factor-level order, or the order of the data.
#' @param horizontal Draw bars across, which leaves room for long area names.
#' @param area_colours If `TRUE` (the default), recognized Island Health areas
#'   take their fixed HSDA colours (South Blue 45, Central Fern 45, North
#'   Thistle 50). Set `FALSE` to mute all non-comparator bars to Blue 80.
#' @param area_names How area names are written on the axis: `"short"`
#'   (`"Central Island"`, `"BC"`), `"official"` (`"Central Vancouver Island"`,
#'   `"British Columbia"`), or `"as_is"` (exact strings from `data`).
#' @param title,subtitle,caption Plot labels. On a slide, make the title the
#'   takeaway.
#' @param value_title Title for the value axis. Left out by default.
#' @param base_size Base font size in points, as for [theme_islh()].
#'
#' @return A ggplot object.
#'
#' @examples
#' \dontshow{.islh_example_font <- get0("font", getFromNamespace(".islh_state", "islandbrand"), inherits = FALSE)
#' assign("font", "", envir = getFromNamespace(".islh_state", "islandbrand"))}
#' trends <- islh_example_trends()
#' latest <- trends[trends$period == 2024 & trends$area_level != "LHA", ]
#'
#' islh_bar_compare(
#'   latest,
#'   lower = lower,
#'   upper = upper,
#'   title = "Central and North Island lead in 2024"
#' )
#' \dontshow{if (is.null(.islh_example_font)) rm("font", envir = getFromNamespace(".islh_state", "islandbrand")) else assign("font", .islh_example_font, envir = getFromNamespace(".islh_state", "islandbrand")); rm(.islh_example_font)}
#'
#' @export
islh_bar_compare <- function(
  data,
  value = value,
  area = area,
  comparators = c("Island Health", "British Columbia"),
  lower = NULL,
  upper = NULL,
  facet = NULL,
  format = c("rate", "percent", "count"),
  sort = TRUE,
  horizontal = TRUE,
  area_colours = TRUE,
  area_names = c("short", "official", "as_is"),
  title = NULL,
  subtitle = NULL,
  caption = NULL,
  value_title = NULL,
  base_size = 13
) {
  data <- .islh_check_data(data)
  format <- match.arg(format)
  fmt <- .islh_value_format(format)
  sort <- .islh_check_flag(sort, "sort")
  horizontal <- .islh_check_flag(horizontal, "horizontal")
  area_colours <- .islh_check_flag(area_colours, "area_colours")
  area_names <- match.arg(area_names)
  base_size <- .islh_check_size(base_size)
  comparators <- .islh_check_comparators(comparators)
  for (arg in c("title", "subtitle", "caption", "value_title")) {
    .islh_check_label(get(arg), arg)
  }

  value_name <- .islh_plot_column(data, rlang::enquo(value), "value")
  area_name <- .islh_plot_column(data, rlang::enquo(area), "area")
  lower_name <- .islh_plot_column(data, rlang::enquo(lower), "lower", TRUE)
  upper_name <- .islh_plot_column(data, rlang::enquo(upper), "upper", TRUE)
  if (is.null(lower_name) != is.null(upper_name)) {
    .islh_abort("Give both {.arg lower} and {.arg upper}, or neither.")
  }
  facet_name <- .islh_plot_column(data, rlang::enquo(facet), "facet", TRUE)

  df <- data.frame(
    .value = .islh_check_numeric_column(data[[value_name]], value_name),
    .area = data[[area_name]],
    stringsAsFactors = FALSE
  )
  fmt$check(df$.value, value_name)
  .islh_check_some_values(df$.value, value_name)
  if (anyNA(df$.area)) {
    .islh_abort("Column {.field {area_name}} must not have missing values.")
  }
  df$.facet <- if (is.null(facet_name)) NA else data[[facet_name]]
  if (!is.null(facet_name) && anyNA(df$.facet)) {
    .islh_abort("Column {.field {facet_name}} must not have missing values.")
  }
  .islh_check_unique_rows(df, c(".area", ".facet"))
  if (!is.null(lower_name)) {
    limits <- .islh_limit_columns(data, lower_name, upper_name, fmt)
    df$.lower <- limits$lower
    df$.upper <- limits$upper
  }

  levels <- if (is.factor(df$.area)) {
    levels(droplevels(df$.area))
  } else {
    unique(as.character(df$.area))
  }
  df$.area <- as.character(df$.area)
  if (sort) {
    # Highest first; with facets, by the mean across them.
    means <- tapply(df$.value, df$.area, mean, na.rm = TRUE)
    levels <- names(sort(means[levels], decreasing = TRUE, na.last = TRUE))
  }
  # Across, the first bar sits at the top.
  df$.area <- factor(df$.area, levels = if (horizontal) rev(levels) else levels)

  styles <- .islh_group_styles(levels, comparators)
  .islh_warn_mixed_area_levels(
    df$.area,
    styles,
    facets = if (is.null(facet_name)) NULL else df$.facet
  )
  if (area_colours) {
    .islh_inform_partial_areas(styles)
  }
  # Comparators keep their fixed colours (Island Health Blue 20, BC Grey 45).
  # Recognized Island Health areas keep their HSDA colours when area_colours is
  # TRUE so bar charts match trend charts across the deck; non-area bars stay
  # uniform (Blue 80 beside comparators, or Blue 45 on their own for 3:1
  # contrast).
  other <- if (any(styles$role == "comparator")) {
    islh_hex("blue", 80)
  } else {
    islh_hex("blue", 45)
  }
  fills <- ifelse(styles$role == "comparator", styles$colour, other)
  fills <- stats::setNames(fills, styles$level)
  if (area_colours && any(styles$role == "area")) {
    focus <- .islh_subject_focus_colours(styles)
    area_levels <- styles$level[styles$role == "area"]
    fills[area_levels] <- unname(focus[area_levels])
  }

  # Each label sits past the end of its bar and its error bar: right of (or
  # above) a positive bar, left of (or below) a negative one.
  df$.label <- fmt$label(df$.value)
  negative <- !is.na(df$.value) & df$.value < 0
  reach <- if (is.null(lower_name)) {
    df$.value
  } else {
    ifelse(
      negative,
      pmin(df$.value, df$.lower, na.rm = TRUE),
      pmax(df$.value, df$.upper, na.rm = TRUE)
    )
  }
  df$.label_at <- ifelse(is.na(reach), df$.value, reach)
  df$.hjust <- if (horizontal) ifelse(negative, 1.15, -0.15) else 0.5
  df$.vjust <- if (horizontal) 0.5 else ifelse(negative, 1.5, -0.5)
  label_pt <- base_size * 0.92

  axis_labels <- stats::setNames(
    .islh_display_name(levels, area_names, styles),
    levels
  )

  plot <- ggplot2::ggplot(df, ggplot2::aes(x = .data$.area, y = .data$.value)) +
    ggplot2::geom_col(
      ggplot2::aes(fill = .data$.area),
      width = 0.72,
      na.rm = TRUE
    )
  if (!is.null(lower_name)) {
    plot <- plot +
      ggplot2::geom_errorbar(
        ggplot2::aes(ymin = .data$.lower, ymax = .data$.upper),
        width = 0.25,
        linewidth = 0.45,
        colour = islh_hex("grey", 20),
        na.rm = TRUE
      )
  }
  plot <- plot +
    ggplot2::geom_text(
      ggplot2::aes(
        y = .data$.label_at,
        label = .data$.label,
        hjust = .data$.hjust,
        vjust = .data$.vjust
      ),
      size = label_pt / ggplot2::.pt,
      na.rm = TRUE,
      colour = islh_hex("grey", 15),
      family = .islh_font()
    ) +
    ggplot2::scale_x_discrete(labels = axis_labels) +
    ggplot2::scale_fill_manual(values = fills, guide = "none") +
    ggplot2::scale_y_continuous(
      labels = fmt$axis,
      breaks = if (format == "count") {
        .islh_count_breaks()
      } else {
        ggplot2::waiver()
      },
      expand = ggplot2::expansion(
        mult = c(if (any(negative)) 0.14 else 0, 0.14)
      )
    ) +
    ggplot2::expand_limits(y = 0) +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      caption = caption,
      x = NULL,
      y = value_title
    ) +
    theme_islh(base_size = base_size, grid = if (horizontal) "x" else "y")
  if (horizontal) {
    # The space past the longest bar shrinks with the figure, but its label
    # does not. Room at the edge keeps the label whole on a narrow figure.
    label_width <- max(.islh_text_width_pt(unique(df$.label), label_pt))
    plot <- plot +
      ggplot2::coord_flip(clip = "off") +
      ggplot2::theme(
        plot.margin = ggplot2::margin(6, max(10, 0.7 * label_width), 6, 6)
      )
  } else {
    plot <- plot + ggplot2::coord_cartesian(clip = "off")
  }
  if (!is.null(facet_name)) {
    plot <- plot + ggplot2::facet_wrap(ggplot2::vars(.data$.facet))
  }
  plot
}

#' Draw bars by age group and sex
#'
#' Bars for each age group, side by side for each sex, with values written
#' above them. Sex keeps the same colour on every slide: female Thistle 55,
#' male Blue 35, and a total, if present, Grey 45. Separating lightness keeps
#' female and male distinct in greyscale and colour-blind vision. Other
#' categories take Fern 40, Cedar 60 and Thistle 30.
#'
#' @param data A data frame with one row per age group and sex.
#' @param age Age group column. Groups are drawn in factor-level order, or in
#'   the order they first appear, so `"5-9"` stays after `"0-4"`.
#' @param value Value column.
#' @param sex Sex column. `"F"`, `"Female"`, `"Women"`, `"M"`, `"Male"`,
#'   `"Men"`, `"T"`, `"Total"` and `"All"` are recognized for colour, in any
#'   case.
#' @param lower,upper Optional confidence-limit columns, drawn as error bars.
#' @param format `"rate"`, `"percent"` (proportions from 0 to 1) or
#'   `"count"`.
#' @param labels Write each value above its bar. The default does so for up
#'   to 10 age groups, beyond which the numbers crowd.
#' @inheritParams islh_bar_compare
#' @param age_title Title for the age axis. Left out by default.
#'
#' @return A ggplot object.
#'
#' @examples
#' \dontshow{.islh_example_font <- get0("font", getFromNamespace(".islh_state", "islandbrand"), inherits = FALSE)
#' assign("font", "", envir = getFromNamespace(".islh_state", "islandbrand"))}
#' # Simulated rates per 100,000.
#' rates <- data.frame(
#'   age_group = rep(c("0-19", "20-39", "40-59", "60-79", "80+"), each = 2),
#'   sex = rep(c("Female", "Male"), times = 5),
#'   value = c(12.4, 15.1, 30.2, 41.8, 55.0, 70.3, 120.5, 151.2, 260.4, 301.9)
#' )
#'
#' islh_age_sex_bars(rates, title = "Rates rise with age in both sexes")
#' \dontshow{if (is.null(.islh_example_font)) rm("font", envir = getFromNamespace(".islh_state", "islandbrand")) else assign("font", .islh_example_font, envir = getFromNamespace(".islh_state", "islandbrand")); rm(.islh_example_font)}
#'
#' @export
islh_age_sex_bars <- function(
  data,
  age = age_group,
  value = value,
  sex = sex,
  lower = NULL,
  upper = NULL,
  format = c("rate", "percent", "count"),
  labels = NULL,
  title = NULL,
  subtitle = NULL,
  caption = NULL,
  age_title = NULL,
  value_title = NULL,
  base_size = 13
) {
  data <- .islh_check_data(data)
  format <- match.arg(format)
  fmt <- .islh_value_format(format)
  base_size <- .islh_check_size(base_size)
  for (arg in c("title", "subtitle", "caption", "age_title", "value_title")) {
    .islh_check_label(get(arg), arg)
  }

  age_name <- .islh_plot_column(data, rlang::enquo(age), "age")
  value_name <- .islh_plot_column(data, rlang::enquo(value), "value")
  sex_name <- .islh_plot_column(data, rlang::enquo(sex), "sex")
  lower_name <- .islh_plot_column(data, rlang::enquo(lower), "lower", TRUE)
  upper_name <- .islh_plot_column(data, rlang::enquo(upper), "upper", TRUE)
  if (is.null(lower_name) != is.null(upper_name)) {
    .islh_abort("Give both {.arg lower} and {.arg upper}, or neither.")
  }

  df <- data.frame(
    .age = data[[age_name]],
    .sex = data[[sex_name]],
    .value = .islh_check_numeric_column(data[[value_name]], value_name),
    stringsAsFactors = FALSE
  )
  fmt$check(df$.value, value_name)
  .islh_check_some_values(df$.value, value_name)
  if (anyNA(df$.age) || anyNA(df$.sex)) {
    .islh_abort(
      "Columns {.field {age_name}} and {.field {sex_name}} must not have
       missing values."
    )
  }
  .islh_check_unique_rows(df, c(".age", ".sex"))
  if (!is.null(lower_name)) {
    limits <- .islh_limit_columns(data, lower_name, upper_name, fmt)
    df$.lower <- limits$lower
    df$.upper <- limits$upper
  }

  age_levels <- if (is.factor(df$.age)) {
    levels(droplevels(df$.age))
  } else {
    unique(as.character(df$.age))
  }
  df$.age <- factor(as.character(df$.age), levels = age_levels)
  sex_levels <- .islh_sex_order(
    if (is.factor(df$.sex)) levels(droplevels(df$.sex)) else unique(df$.sex)
  )
  df$.sex <- factor(as.character(df$.sex), levels = sex_levels)
  fills <- .islh_sex_colours(sex_levels)

  # Every age group gets a slot for every sex, so a missing or suppressed
  # value leaves a gap rather than widening its neighbour.
  grid <- expand.grid(
    .age = factor(age_levels, levels = age_levels),
    .sex = factor(sex_levels, levels = sex_levels)
  )
  df <- merge(grid, df, by = c(".age", ".sex"), all.x = TRUE, sort = FALSE)

  if (is.null(labels)) {
    labels <- length(age_levels) <= 10L
  }
  labels <- .islh_check_flag(labels, "labels")

  dodge <- ggplot2::position_dodge(width = 0.8)
  plot <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = .data$.age, y = .data$.value, fill = .data$.sex)
  ) +
    ggplot2::geom_col(position = dodge, width = 0.78, na.rm = TRUE)
  if (!is.null(lower_name)) {
    plot <- plot +
      ggplot2::geom_errorbar(
        ggplot2::aes(ymin = .data$.lower, ymax = .data$.upper),
        position = dodge,
        width = 0.25,
        linewidth = 0.45,
        colour = islh_hex("grey", 20),
        na.rm = TRUE
      )
  }
  if (labels) {
    df$.label <- fmt$label(df$.value)
    df$.label_at <- if (is.null(lower_name)) {
      df$.value
    } else {
      pmax(df$.value, df$.upper, na.rm = TRUE)
    }
    plot <- plot +
      ggplot2::geom_text(
        data = df,
        ggplot2::aes(y = .data$.label_at, label = .data$.label),
        position = dodge,
        vjust = -0.5,
        size = base_size * 0.75 / ggplot2::.pt,
        colour = islh_hex("grey", 15),
        family = .islh_font(),
        na.rm = TRUE
      )
  }
  plot +
    ggplot2::scale_fill_manual(values = fills, name = NULL) +
    ggplot2::scale_y_continuous(
      labels = fmt$axis,
      breaks = if (format == "count") {
        .islh_count_breaks()
      } else {
        ggplot2::waiver()
      },
      expand = ggplot2::expansion(mult = c(0, 0.1))
    ) +
    ggplot2::expand_limits(y = 0) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      caption = caption,
      x = age_title,
      y = value_title
    ) +
    theme_islh(base_size = base_size) +
    ggplot2::theme(
      legend.position = "top",
      legend.justification = "left",
      legend.location = "plot"
    )
}

# Female, then male, then any other category in the order given, then the
# total last.
.islh_sex_role <- function(x) {
  key <- tolower(trimws(as.character(x)))
  ifelse(
    key %in% c("f", "female", "females", "women", "woman", "girls"),
    "female",
    ifelse(
      key %in% c("m", "male", "males", "men", "man", "boys"),
      "male",
      ifelse(
        key %in% c("t", "total", "all", "both", "both sexes"),
        "total",
        "other"
      )
    )
  )
}

.islh_sex_order <- function(levels) {
  role <- .islh_sex_role(levels)
  rank <- match(role, c("female", "male", "other", "total"))
  levels[order(rank, seq_along(levels))]
}

.islh_sex_colours <- function(levels, call = rlang::caller_env()) {
  role <- .islh_sex_role(levels)
  colour <- character(length(levels))
  colour[role == "female"] <- islh_hex("thistle", 55)
  colour[role == "male"] <- islh_hex("blue", 35)
  colour[role == "total"] <- islh_hex("grey", 45)
  others <- which(role == "other")
  spare <- c(
    islh_hex("fern", 40),
    islh_hex("cedar", 60),
    islh_hex("thistle", 30)
  )
  if (length(others) > length(spare)) {
    .islh_abort(
      c(
        "{.arg sex} has {length(levels)} categories, more than can be told
       apart.",
        i = "Combine categories before plotting."
      ),
      call = call
    )
  }
  colour[others] <- spare[seq_along(others)]
  stats::setNames(colour, levels)
}

#' Draw one line per season, with the current season darkest
#'
#' Overlays respiratory or other seasons on one axis of season weeks, so this
#' season can be read against earlier ones. The current season is a heavy
#' Blue 20 line, labelled with its latest value. Earlier seasons are grey,
#' lighter the older they are, and the most recent of them is labelled too.
#'
#' The x axis must be a position within the season, such as a season week,
#' not a calendar date. `islandepi::islh_reporting_calendar()` gives
#' `season` and `season_week` for each date.
#'
#' @param data A data frame with one row per season and week.
#' @param x Position within the season: a number such as season week, or
#'   labels such as `"Sep 1"`, drawn in factor-level or sorted order.
#' @param y Value column.
#' @param season Season column, such as `"2025-26"`.
#' @param current The season to emphasize. Defaults to the last season in
#'   factor-level or sorted order.
#' @param format `"count"`, `"rate"` or `"percent"` (proportions from 0 to
#'   1).
#' @param x_title,y_title Axis titles. `x_title` defaults to
#'   `"Week of season"`.
#' @inheritParams islh_bar_compare
#'
#' @return A ggplot object.
#'
#' @examples
#' \dontshow{.islh_example_font <- get0("font", getFromNamespace(".islh_state", "islandbrand"), inherits = FALSE)
#' assign("font", "", envir = getFromNamespace(".islh_state", "islandbrand"))}
#' # Simulated weekly counts for four seasons; the current one is half over.
#' seasons <- expand.grid(
#'   week = 1:30,
#'   season = c("2022-23", "2023-24", "2024-25", "2025-26")
#' )
#' peak <- c(14, 18, 12, 16)[as.integer(seasons$season)]
#' seasons$cases <- round(
#'   peak * 10 * exp(-((seasons$week - peak) / 5)^2) + 5
#' )
#' seasons <- seasons[!(seasons$season == "2025-26" & seasons$week > 15), ]
#'
#' islh_season_plot(
#'   seasons,
#'   x = week,
#'   y = cases,
#'   title = "This season peaked early"
#' )
#' \dontshow{if (is.null(.islh_example_font)) rm("font", envir = getFromNamespace(".islh_state", "islandbrand")) else assign("font", .islh_example_font, envir = getFromNamespace(".islh_state", "islandbrand")); rm(.islh_example_font)}
#'
#' @export
islh_season_plot <- function(
  data,
  x = season_week,
  y = value,
  season = season,
  current = NULL,
  format = c("count", "rate", "percent"),
  title = NULL,
  subtitle = NULL,
  caption = NULL,
  x_title = "Week of season",
  y_title = NULL,
  base_size = 13
) {
  data <- .islh_check_data(data)
  format <- match.arg(format)
  fmt <- .islh_value_format(format)
  base_size <- .islh_check_size(base_size)
  for (arg in c("title", "subtitle", "caption", "x_title", "y_title")) {
    .islh_check_label(get(arg), arg)
  }

  x_name <- .islh_plot_column(data, rlang::enquo(x), "x")
  y_name <- .islh_plot_column(data, rlang::enquo(y), "y")
  season_name <- .islh_plot_column(data, rlang::enquo(season), "season")

  if (inherits(data[[x_name]], c("Date", "POSIXt"))) {
    .islh_abort(c(
      "{.arg x} must be a position within the season, not a calendar date.",
      i = "Seasons only line up on season weeks. Use
           {.fn islandepi::islh_reporting_calendar} with
           {.arg season_start_month} to get {.field season_week}."
    ))
  }
  df <- data.frame(
    .x = data[[x_name]],
    .y = .islh_check_numeric_column(data[[y_name]], y_name),
    .season = data[[season_name]],
    stringsAsFactors = FALSE
  )
  fmt$check(df$.y, y_name)
  .islh_check_some_values(df$.y, y_name)
  if (anyNA(df$.season) || anyNA(df$.x)) {
    .islh_abort(
      "Columns {.field {x_name}} and {.field {season_name}} must not have
       missing values."
    )
  }
  .islh_check_unique_rows(df, c(".x", ".season"))

  seasons <- levels(.islh_as_ordered(df$.season))
  if (is.null(current)) {
    current <- seasons[length(seasons)]
  }
  # A season may be written as a number or a factor, such as 2024.
  if (
    (is.character(current) || is.numeric(current) || is.factor(current)) &&
      length(current) == 1L &&
      !is.na(current)
  ) {
    current <- as.character(current)
  }
  if (
    !is.character(current) ||
      length(current) != 1L ||
      !current %in% seasons
  ) {
    .islh_abort(c(
      "{.arg current} must be one season in the data.",
      i = "Seasons: {.val {seasons}}."
    ))
  }
  past <- setdiff(seasons, current)
  df$.season <- as.character(df$.season)

  # Older seasons lighter. Grey 60 for the most recent past season reaches
  # 3:1 on white; older ones fade towards Grey 85 as context.
  past_colours <- if (length(past) > 0L) {
    steps <- round(seq(85, 60, length.out = max(length(past), 2L)) / 5) * 5
    steps <- steps[
      seq_len(length(past)) + max(length(steps) - length(past), 0L)
    ]
    islh_hex("grey", steps)
  }
  colours <- stats::setNames(
    c(past_colours, islh_hex("blue", 20)),
    c(past, current)
  )

  axis <- .islh_trend_x(df$.x)
  df$.xpos <- axis$position
  x_span <- diff(range(df$.xpos))
  if (x_span == 0) {
    x_span <- 1
  }

  df <- df[order(match(df$.season, c(past, current)), df$.xpos), , drop = FALSE]
  labelled <- c(utils::tail(past, 1L), current)
  ends <- df[df$.season %in% labelled & !is.na(df$.y), , drop = FALSE]
  ends <- ends[!duplicated(ends$.season, fromLast = TRUE), , drop = FALSE]
  ends$.label <- ifelse(
    ends$.season == current,
    paste0(ends$.season, ": ", fmt$label(ends$.y)),
    ends$.season
  )
  ends$.text_colour <- ifelse(
    ends$.season == current,
    islh_hex("blue", 20),
    islh_hex("grey", 35)
  )
  label_pt <- base_size * 0.92
  label_width <- .islh_text_width_pt(ends$.label, label_pt)
  y_span <- diff(range(c(df$.y, 0), na.rm = TRUE))
  if (!is.finite(y_span) || y_span == 0) {
    y_span <- 1
  }
  panel_height <- .islh_panel_height(
    base_size,
    title = !is.null(title),
    subtitle = !is.null(subtitle),
    caption = !is.null(caption),
    x_title = !is.null(x_title)
  )
  gap <- label_pt * 1.3 / panel_height * y_span * 1.06
  # Only labels whose seasons end near each other are moved apart; a season
  # that is still running keeps its label beside its last point.
  ends$.label_y <- .islh_spread_by_x(
    ends$.xpos,
    ends$.y,
    gap,
    tolerance = 0.1 * x_span,
    floor = if (all(df$.y >= 0, na.rm = TRUE)) 0 else NULL
  )
  ends$.label_x <- ends$.xpos + 0.015 * x_span

  df$.width <- ifelse(df$.season == current, 1.5, 0.8)
  # ggplot2 draws groups in level order, so the current season, last, is
  # drawn on top of the earlier ones.
  df$.season <- factor(df$.season, levels = c(past, current))
  ends$.season <- factor(ends$.season, levels = c(past, current))
  plot <- ggplot2::ggplot(
    df,
    ggplot2::aes(
      x = .data$.xpos,
      y = .data$.y,
      group = .data$.season,
      colour = .data$.season
    )
  ) +
    ggplot2::geom_line(
      ggplot2::aes(linewidth = I(.data$.width)),
      na.rm = TRUE
    ) +
    ggplot2::geom_point(
      data = ends[ends$.season == current, , drop = FALSE],
      size = 2.4
    ) +
    ggplot2::geom_text(
      data = ends,
      ggplot2::aes(
        x = .data$.label_x,
        y = .data$.label_y,
        label = .data$.label,
        colour = I(.data$.text_colour)
      ),
      hjust = 0,
      size = label_pt / ggplot2::.pt,
      fontface = "bold",
      family = .islh_font()
    ) +
    .islh_isolated_layer(
      df,
      ".season",
      ggplot2::aes(colour = .data$.season)
    ) +
    ggplot2::scale_colour_manual(values = colours, guide = "none") +
    axis$scale +
    .islh_value_scale(fmt, format, zero = TRUE) +
    ggplot2::expand_limits(y = 0) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      caption = caption,
      x = x_title,
      y = y_title
    ) +
    theme_islh(base_size = base_size) +
    ggplot2::theme(plot.margin = ggplot2::margin(6, label_width + 12, 6, 6))
  .islh_label_height(
    plot,
    ends$.label_y,
    # Labels of seasons that end far apart are never beside each other.
    round(ends$.xpos / (0.1 * x_span)),
    gap = gap,
    panels_height = panel_height,
    base_size = base_size,
    title = !is.null(title)
  )
}

#' Draw 100% stacked bars of shares
#'
#' Shows how a whole splits into parts, such as cases by type in each year.
#' Values are turned into shares of each bar's total, so counts and
#' percentages both work, and each share of at least `min_label` is written
#' inside its segment in white or Grey 10, whichever reads better. To show
#' counts and their totals, use [islh_stack_bars()].
#'
#' A bar with a missing value, such as a suppressed count, is left out, because
#' its whole is unknown and the other shares would be too high. Its place on
#' the axis stays and a message names it.
#'
#' @param data A data frame with one row per bar and category.
#' @param x Bar column, such as a year or an area.
#' @param value Value column: counts, or anything that adds up to the whole.
#'   A category with no row for a bar counts as zero.
#' @param fill Category column. At most 5 categories.
#' @param ordered Colour categories as an ordered scale, light to dark in one
#'   family, rather than as distinct colours. Use it for ordered categories,
#'   such as age groups or severity.
#' @param min_label Smallest share written in its segment, from 0 to 1.
#' @inheritParams islh_bar_compare
#' @param x_title Title for the bar axis. Left out by default.
#'
#' @return A ggplot object.
#'
#' @examples
#' \dontshow{.islh_example_font <- get0("font", getFromNamespace(".islh_state", "islandbrand"), inherits = FALSE)
#' assign("font", "", envir = getFromNamespace(".islh_state", "islandbrand"))}
#' # Simulated cases by status.
#' cases <- data.frame(
#'   year = rep(2022:2025, each = 3),
#'   status = rep(c("Confirmed", "Probable", "Suspected"), times = 4),
#'   count = c(120, 30, 12, 140, 25, 20, 160, 22, 9, 175, 15, 6)
#' )
#'
#' islh_share_bars(cases, x = year, value = count, fill = status)
#' \dontshow{if (is.null(.islh_example_font)) rm("font", envir = getFromNamespace(".islh_state", "islandbrand")) else assign("font", .islh_example_font, envir = getFromNamespace(".islh_state", "islandbrand")); rm(.islh_example_font)}
#'
#' @export
islh_share_bars <- function(
  data,
  x = period,
  value = value,
  fill = category,
  ordered = FALSE,
  horizontal = FALSE,
  min_label = 0.05,
  title = NULL,
  subtitle = NULL,
  caption = NULL,
  x_title = NULL,
  base_size = 13
) {
  data <- .islh_check_data(data)
  ordered <- .islh_check_flag(ordered, "ordered")
  horizontal <- .islh_check_flag(horizontal, "horizontal")
  base_size <- .islh_check_size(base_size)
  min_label <- .islh_check_share(min_label, "min_label")
  for (arg in c("title", "subtitle", "caption", "x_title")) {
    .islh_check_label(get(arg), arg)
  }

  x_name <- .islh_plot_column(data, rlang::enquo(x), "x")
  value_name <- .islh_plot_column(data, rlang::enquo(value), "value")
  fill_name <- .islh_plot_column(data, rlang::enquo(fill), "fill")

  df <- data.frame(
    .x = data[[x_name]],
    .fill = data[[fill_name]],
    .value = .islh_check_numeric_column(data[[value_name]], value_name),
    stringsAsFactors = FALSE
  )
  .islh_check_some_values(df$.value, value_name)
  if (any(df$.value < 0, na.rm = TRUE)) {
    .islh_abort("Column {.field {value_name}} must not be negative.")
  }
  if (anyNA(df$.x) || anyNA(df$.fill)) {
    .islh_abort(
      "Columns {.field {x_name}} and {.field {fill_name}} must not have
       missing values."
    )
  }
  .islh_check_unique_rows(df, c(".x", ".fill"))

  fill_levels <- if (is.factor(df$.fill)) {
    levels(droplevels(df$.fill))
  } else {
    unique(as.character(df$.fill))
  }
  if (length(fill_levels) > 5L) {
    .islh_abort(c(
      "{.arg fill} has {length(fill_levels)} categories; shares can show at
       most 5.",
      i = "Combine the smallest into {.val Other} first."
    ))
  }
  df$.fill <- factor(as.character(df$.fill), levels = fill_levels)
  df$.x <- .islh_as_ordered(
    if (is.numeric(df$.x)) {
      factor(df$.x, levels = sort(unique(df$.x)))
    } else {
      df$.x
    }
  )
  if (horizontal) {
    df$.x <- factor(df$.x, levels = rev(levels(df$.x)))
  }

  # With a count missing, the whole is unknown and so is every share of it.
  # The sum is then NA, which leaves the bar out.
  ids <- .islh_group_ids(df, ".x")
  total <- .islh_group_sums(df$.value, ids)[ids]
  df$.share <- ifelse(total > 0, df$.value / total, NA_real_)
  if (anyNA(df$.value)) {
    if (all(is.na(df$.share))) {
      .islh_abort(c(
        "No bar has all of its counts, so there are no shares to draw.",
        i = "Fill in the missing values in {.field {value_name}}, or combine
             categories before you suppress small counts."
      ))
    }
    gaps <- unique(as.character(sort(df$.x[is.na(df$.value)])))
    .islh_inform(c(
      "i" = "No bar is drawn for {.val {gaps}}, because a value is missing in
             column {.field {value_name}} and its shares cannot be known.",
      " " = "If a category had no cases, use 0 instead of {.code NA}."
    ))
  }

  colours <- if (ordered) {
    # The ordinal palette runs dark to light; reversed, the first category
    # is the lightest, as documented.
    .islh_pal_ordinal(length(fill_levels), family = "blue", reverse = TRUE)
  } else {
    .islh_pal_lines()[seq_along(fill_levels)]
  }
  colours <- stats::setNames(colours, fill_levels)
  df$.text_colour <- unname(.islh_text_on(colours)[as.character(df$.fill)])
  df$.label <- ifelse(
    !is.na(df$.share) & df$.share >= min_label,
    islh_label_pct(df$.share),
    NA_character_
  )

  stack <- ggplot2::position_stack(vjust = 0.5, reverse = horizontal)
  plot <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = .data$.x, y = .data$.share, fill = .data$.fill)
  ) +
    ggplot2::geom_col(
      width = 0.72,
      colour = "white",
      linewidth = 0.3,
      position = ggplot2::position_stack(reverse = horizontal),
      na.rm = TRUE
    ) +
    ggplot2::geom_text(
      # The group is set so the text colour does not change the stacking
      # order.
      ggplot2::aes(
        label = .data$.label,
        colour = I(.data$.text_colour),
        group = .data$.fill
      ),
      position = stack,
      size = base_size * 0.8 / ggplot2::.pt,
      family = .islh_font(),
      na.rm = TRUE
    ) +
    ggplot2::scale_x_discrete(drop = FALSE) +
    ggplot2::scale_fill_manual(values = colours, name = NULL) +
    ggplot2::scale_y_continuous(
      labels = function(b) islh_label_pct(b, digits = 0),
      breaks = seq(0, 1, by = 0.25),
      expand = ggplot2::expansion(mult = c(0, 0.02))
    ) +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      caption = caption,
      x = x_title,
      y = NULL
    ) +
    theme_islh(base_size = base_size, grid = "none") +
    ggplot2::theme(
      legend.position = "top",
      legend.justification = "left",
      legend.location = "plot"
    )
  if (horizontal) {
    plot <- plot + ggplot2::coord_flip()
  }
  plot
}

#' Draw stacked bars of counts with their totals
#'
#' Shows how many there were and how each total splits, such as visits by type
#' in each year. Each count is written inside its segment and the total sits
#' in bold at the end of the bar. To compare shares rather than counts, use
#' [islh_share_bars()].
#'
#' Readers can compare the totals and the segments at the base, because each
#' starts from the same line. The segments between are hard to compare, so put
#' the category that matters most first, and keep to four or fewer.
#'
#' If you suppress a small count, set it to `NA`. That bar then has no total,
#' because the sum of the other segments would be too low, and a message names
#' it. The rest of the bar is still drawn. Check that readers cannot work out
#' the suppressed count from a total given elsewhere.
#'
#' @param data A data frame with one row for each category in each bar. With
#'   `facet`, that is one row for each category in each bar of each panel.
#' @param x Bar column, such as a year or an area. Bars are drawn in sorted
#'   order. For another order, make the column a factor with its `levels` in
#'   the order you want.
#' @param value Count column. A category with no row for a bar counts as zero.
#' @param fill Category column. At most 4 categories. The first one in the data
#'   sits at the base. If the column is a factor, the first level does.
#' @param totals Write the total at the end of each bar.
#' @param labels Write the count inside each segment, in white or Grey 10,
#'   whichever reads better.
#' @param min_label Smallest segment that gets a number, as a share of the
#'   longest bar. With 0.08, the default for upright bars, a segment under 8% of
#'   the longest bar is left without one, because it would not fit. The default
#'   is 0.12 when `horizontal = TRUE`. Use 0 to write every number.
#' @param colours Colours for the categories, one for each, from [islh_hex()].
#'   Name them, as in
#'   `c("In person" = islh_hex("blue", 35), "Virtual" = islh_hex("fern", 40))`,
#'   so that a category keeps its colour in every figure. The default is Blue
#'   35, Thistle 60, Fern 40 and Cedar 60, in that order.
#' @param horizontal Use `TRUE` to draw the bars from left to right, which
#'   leaves room for long area names.
#' @param facet Optional column that splits the figure into panels, such as a
#'   year.
#' @inheritParams islh_bar_compare
#' @param x_title Title for the axis that names the bars. Left out by default.
#' @param value_title Title for the axis of counts. Left out by default.
#'
#' @return A ggplot object. You can add to it with `+`.
#'
#' @seealso [islh_share_bars()] for shares, and [islh_bar_compare()] for one
#'   value per bar.
#'
#' @examples
#' \dontshow{.islh_example_font <- get0("font", getFromNamespace(".islh_state", "islandbrand"), inherits = FALSE)
#' assign("font", "", envir = getFromNamespace(".islh_state", "islandbrand"))}
#' # Simulated clinic visits.
#' visits <- data.frame(
#'   year = rep(2022:2025, each = 2),
#'   type = rep(c("In person", "Virtual"), times = 4),
#'   count = c(412, 58, 398, 96, 405, 171, 420, 248)
#' )
#'
#' islh_stack_bars(
#'   visits,
#'   x = year,
#'   value = count,
#'   fill = type,
#'   title = "Virtual visits drove most of the growth"
#' )
#' \dontshow{if (is.null(.islh_example_font)) rm("font", envir = getFromNamespace(".islh_state", "islandbrand")) else assign("font", .islh_example_font, envir = getFromNamespace(".islh_state", "islandbrand")); rm(.islh_example_font)}
#'
#' @export
islh_stack_bars <- function(
  data,
  x = period,
  value = value,
  fill = category,
  facet = NULL,
  totals = TRUE,
  labels = TRUE,
  min_label = if (horizontal) 0.12 else 0.08,
  colours = NULL,
  horizontal = FALSE,
  title = NULL,
  subtitle = NULL,
  caption = NULL,
  x_title = NULL,
  value_title = NULL,
  base_size = 13
) {
  data <- .islh_check_data(data)
  totals <- .islh_check_flag(totals, "totals")
  labels <- .islh_check_flag(labels, "labels")
  horizontal <- .islh_check_flag(horizontal, "horizontal")
  min_label <- .islh_check_share(min_label, "min_label")
  base_size <- .islh_check_size(base_size)
  for (arg in c("title", "subtitle", "caption", "x_title", "value_title")) {
    .islh_check_label(get(arg), arg)
  }

  x_name <- .islh_plot_column(data, rlang::enquo(x), "x")
  value_name <- .islh_plot_column(data, rlang::enquo(value), "value")
  fill_name <- .islh_plot_column(data, rlang::enquo(fill), "fill")
  facet_name <- .islh_plot_column(data, rlang::enquo(facet), "facet", TRUE)

  df <- data.frame(
    .x = data[[x_name]],
    .fill = data[[fill_name]],
    .value = .islh_check_numeric_column(data[[value_name]], value_name),
    stringsAsFactors = FALSE
  )
  df$.facet <- if (is.null(facet_name)) "all" else data[[facet_name]]
  .islh_check_some_values(df$.value, value_name)
  if (any(df$.value < 0, na.rm = TRUE)) {
    .islh_abort("Column {.field {value_name}} must not be negative.")
  }
  known <- df$.value[!is.na(df$.value)]
  if (all(known <= 1) && any(known %% 1 != 0)) {
    .islh_abort(c(
      "Column {.field {value_name}} looks like proportions, not counts.",
      i = "Use {.fn islh_share_bars} to stack shares."
    ))
  }
  for (name in c(x_name, fill_name, facet_name)) {
    if (anyNA(data[[name]])) {
      .islh_abort("Column {.field {name}} must not have missing values.")
    }
  }
  .islh_check_unique_rows(df, c(".x", ".fill", ".facet"))

  fill_levels <- if (is.factor(df$.fill)) {
    levels(droplevels(df$.fill))
  } else {
    unique(as.character(df$.fill))
  }
  if (length(fill_levels) > 4L) {
    .islh_abort(c(
      "{.arg fill} has {length(fill_levels)} categories; stacked counts can
       show at most 4.",
      i = "Combine the smallest into {.val Other} first, or give each category
           its own panel with {.fn islh_bar_compare} and {.arg facet}."
    ))
  }
  fills <- .islh_stack_colours(fill_levels, colours)
  df$.fill <- factor(as.character(df$.fill), levels = fill_levels)
  df$.x <- .islh_as_ordered(df$.x)
  if (horizontal) {
    # Across, the first bar sits at the top.
    df$.x <- factor(df$.x, levels = rev(levels(df$.x)))
  }

  # One row per bar. A bar with a missing count keeps the length of what is
  # known but gets no total.
  ids <- .islh_group_ids(df, c(".x", ".facet"))
  first <- !duplicated(ids)
  bars <- df[first, c(".x", ".facet"), drop = FALSE]
  drawn <- .islh_group_sums(ifelse(is.na(df$.value), 0, df$.value), ids)
  missing <- .islh_group_sums(as.numeric(is.na(df$.value)), ids) > 0
  bars$.total <- drawn[ids[first]]
  bars$.missing <- missing[ids[first]]
  if (totals && any(bars$.missing)) {
    gaps <- unique(as.character(sort(bars$.x[bars$.missing])))
    .islh_inform(c(
      "i" = "No total is written for {.val {gaps}}, because a count is
             missing in column {.field {value_name}}.",
      " " = "If a category had no cases, use 0 instead of {.code NA}."
    ))
  }
  bars$.label <- ifelse(
    bars$.missing,
    NA_character_,
    islh_label_rate(bars$.total, digits = 0)
  )

  df$.text_colour <- unname(.islh_text_on(fills)[as.character(df$.fill)])
  df$.label <- ifelse(
    !is.na(df$.value) &
      df$.value > 0 &
      df$.value >= min_label * max(bars$.total),
    islh_label_rate(df$.value, digits = 0),
    NA_character_
  )

  # Room past the longest bar for its total. Across, a total needs its width
  # rather than its height, and facets make the panels narrower.
  room <- if (!totals) {
    0.05
  } else if (!horizontal) {
    0.12
  } else if (is.null(facet_name)) {
    0.15
  } else {
    0.28
  }

  # Reversed, so the first category sits at the base.
  plot <- ggplot2::ggplot(df, ggplot2::aes(x = .data$.x, y = .data$.value)) +
    ggplot2::geom_col(
      ggplot2::aes(fill = .data$.fill),
      width = 0.72,
      colour = "white",
      linewidth = 0.3,
      position = ggplot2::position_stack(reverse = TRUE),
      na.rm = TRUE
    )
  if (labels) {
    plot <- plot +
      ggplot2::geom_text(
        # The group is set so the text colour does not change the stacking
        # order.
        ggplot2::aes(
          label = .data$.label,
          colour = I(.data$.text_colour),
          group = .data$.fill
        ),
        position = ggplot2::position_stack(vjust = 0.5, reverse = TRUE),
        size = base_size * 0.8 / ggplot2::.pt,
        family = .islh_font(),
        na.rm = TRUE
      )
  }
  if (totals) {
    plot <- plot +
      ggplot2::geom_text(
        data = bars,
        ggplot2::aes(y = .data$.total, label = .data$.label),
        hjust = if (horizontal) -0.15 else 0.5,
        vjust = if (horizontal) 0.5 else -0.5,
        size = base_size * 0.92 / ggplot2::.pt,
        fontface = "bold",
        colour = islh_hex("grey", 15),
        family = .islh_font(),
        na.rm = TRUE
      )
  }
  plot <- plot +
    ggplot2::scale_x_discrete(drop = FALSE) +
    ggplot2::scale_fill_manual(values = fills, name = NULL) +
    scale_y_islh_count(
      expand = ggplot2::expansion(mult = c(0, room))
    ) +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      caption = caption,
      x = x_title,
      y = value_title
    ) +
    theme_islh(base_size = base_size, grid = if (horizontal) "x" else "y") +
    ggplot2::theme(
      legend.position = "top",
      legend.justification = "left",
      legend.location = "plot"
    )
  if (horizontal) {
    plot <- plot + ggplot2::coord_flip(clip = "off")
  } else {
    plot <- plot + ggplot2::coord_cartesian(clip = "off")
  }
  if (!is.null(facet_name)) {
    plot <- plot + ggplot2::facet_wrap(ggplot2::vars(.data$.facet))
  }
  plot
}

# The colour of each category, named by category: the ones given, matched by
# name when they have names, or the line palette.
.islh_stack_colours <- function(
  levels,
  colours = NULL,
  call = rlang::caller_env()
) {
  if (is.null(colours)) {
    return(stats::setNames(.islh_pal_lines()[seq_along(levels)], levels))
  }
  valid <- is.character(colours) &&
    !anyNA(colours) &&
    !inherits(try(grDevices::col2rgb(colours), silent = TRUE), "try-error")
  if (!valid) {
    .islh_abort(
      c(
        "{.arg colours} must be colours, such as {.val #00558C}.",
        i = "Pick them with {.fn islh_hex}, as in
             {.code islh_hex(\"blue\", 35)}."
      ),
      call = call
    )
  }
  if (!is.null(names(colours))) {
    absent <- setdiff(levels, names(colours))
    if (length(absent) > 0L) {
      .islh_abort(
        c(
          "{.arg colours} has no colour named {.val {absent}}.",
          i = "The names must match the categories in the data exactly."
        ),
        call = call
      )
    }
    return(colours[levels])
  }
  if (length(colours) < length(levels)) {
    .islh_abort(
      "{.arg colours} has {length(colours)} colour{?s} for {length(levels)}
       categories.",
      call = call
    )
  }
  stats::setNames(colours[seq_along(levels)], levels)
}
