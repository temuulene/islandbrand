#' Draw a trend line figure with comparators and end labels
#'
#' The standard trend figure for slides and reports: one line per area or
#' group over time, with Island Health and British Columbia drawn the same
#' way on every figure. Each line is named at its end with its latest value,
#' so there is no legend to decode.
#'
#' * Island Health is Blue 20 and British Columbia a dashed Grey 45, whatever
#'   else is in the figure. Island Health areas keep their colours from
#'   [islh_areas()]. Other groups, such as age groups, take brand colours in
#'   order.
#' * Each line ends with a label such as `"Island Health: 73.2"`, in the
#'   line's colour, darkened where needed to reach 4.5:1 on white. Labels that
#'   would overlap are moved apart, with a short leader to their line.
#' * Values are written with [islh_label_rate()] or [islh_label_pct()], so the
#'   figure rounds the same way as every other slide.
#' * More than `max_lines` lines, not counting comparators, are split into
#'   panels, with the comparators in each, and a message says so. Local
#'   health areas are split by HSDA; other groups in order.
#'
#' @section Data shape:
#'
#' The slide figures share one long table: one row per area and period, with
#' the comparison rows included.
#'
#' | Column | Holds |
#' |---|---|
#' | `area` | Area or group, such as `"Island Health"`, `"British Columbia"` or `"Comox Valley"` |
#' | `period` | Year, date, or period label such as `"2019-2021"` |
#' | `value` | The rate, proportion or count |
#' | `lower`, `upper` | Optional confidence limits |
#'
#' Other column names work too: name them in `x`, `y`, `group`, `lower` and
#' `upper`. `islandepi::islh_add_totals()` adds HSDA, Island Health and BC
#' rows to a table of local health areas.
#'
#' @param data A data frame with one row per group and period.
#' @param x Period column: numbers such as years, dates, or labels such as
#'   `"2023/24"`. Labels are placed in factor-level order, or sorted.
#' @param y Value column.
#' @param group Area or group column.
#' @param comparators Groups drawn in every panel and left out of the
#'   `max_lines` count. Names are matched as [islh_area_name()] matches them,
#'   so `"BC"` finds `"British Columbia"`. Comparators not in the data are
#'   ignored. Use `character()` for none.
#' @param lower,upper Optional confidence-limit columns, drawn as a light
#'   band around each line. Give both or neither.
#' @param facet Optional column that sets the panels. Comparator rows with a
#'   missing value in it are drawn in every panel.
#' @param format `"rate"` for one decimal place, `"percent"` for proportions
#'   from 0 to 1 written as percentages, or `"count"` for whole numbers.
#' @param max_lines Most lines in one panel, besides the comparators, from 1
#'   to 5.
#' @param zero Start the value axis at zero.
#' @param title,subtitle,caption Plot labels. On a slide, make the title the
#'   takeaway.
#' @param x_title,y_title Axis titles. Both are left out by default.
#' @param base_size Base font size in points, as for [theme_islh()].
#'
#' @return A ggplot object. Add layers and scales in the usual way.
#'
#' @seealso [islh_save_plot()] with `preset = "phs_wide"` to save it for the
#'   PHS update deck, and [islh_example_trends()] for practice data.
#'
#' @examples
#' \dontshow{.islh_example_font <- get0("font", getFromNamespace(".islh_state", "islandbrand"), inherits = FALSE)
#' assign("font", "", envir = getFromNamespace(".islh_state", "islandbrand"))}
#' trends <- islh_example_trends()
#'
#' # Island Health against British Columbia.
#' islh_trend_plot(
#'   trends[trends$area %in% c("Island Health", "British Columbia"), ],
#'   title = "Island Health stays above the provincial rate",
#'   y_title = "Rate per 100,000"
#' )
#'
#' # The three HSDAs, with both comparators.
#' islh_trend_plot(
#'   trends[trends$level != "LHA", ],
#'   lower = lower,
#'   upper = upper
#' )
#'
#' # All 14 local health areas: split into one panel per HSDA.
#' islh_trend_plot(trends[trends$level %in% c("LHA", "Island Health"), ])
#' \dontshow{if (is.null(.islh_example_font)) rm("font", envir = getFromNamespace(".islh_state", "islandbrand")) else assign("font", .islh_example_font, envir = getFromNamespace(".islh_state", "islandbrand")); rm(.islh_example_font)}
#'
#' @export
islh_trend_plot <- function(
  data,
  x = period,
  y = value,
  group = area,
  comparators = c("Island Health", "British Columbia"),
  lower = NULL,
  upper = NULL,
  facet = NULL,
  format = c("rate", "percent", "count"),
  max_lines = 5,
  zero = TRUE,
  title = NULL,
  subtitle = NULL,
  caption = NULL,
  x_title = NULL,
  y_title = NULL,
  base_size = 13
) {
  data <- .islh_check_data(data)
  format <- match.arg(format)
  fmt <- .islh_value_format(format)
  zero <- .islh_check_flag(zero, "zero")
  base_size <- .islh_check_size(base_size)
  max_lines <- .islh_check_count(max_lines, "max_lines")
  if (max_lines > 5L) {
    .islh_abort(c(
      "{.arg max_lines} must be 5 or fewer.",
      i = "More lines than that cannot be told apart in one panel."
    ))
  }
  comparators <- .islh_check_comparators(comparators)
  for (arg in c("title", "subtitle", "caption", "x_title", "y_title")) {
    .islh_check_label(get(arg), arg)
  }

  x_name <- .islh_plot_column(data, rlang::enquo(x), "x")
  y_name <- .islh_plot_column(data, rlang::enquo(y), "y")
  group_name <- .islh_plot_column(data, rlang::enquo(group), "group")
  lower_name <- .islh_plot_column(
    data,
    rlang::enquo(lower),
    "lower",
    optional = TRUE
  )
  upper_name <- .islh_plot_column(
    data,
    rlang::enquo(upper),
    "upper",
    optional = TRUE
  )
  if (is.null(lower_name) != is.null(upper_name)) {
    .islh_abort("Give both {.arg lower} and {.arg upper}, or neither.")
  }
  facet_name <- .islh_plot_column(
    data,
    rlang::enquo(facet),
    "facet",
    optional = TRUE
  )

  # Work on standard names from here on.
  df <- data.frame(
    .x = data[[x_name]],
    .y = .islh_check_numeric_column(data[[y_name]], y_name),
    .group = data[[group_name]],
    stringsAsFactors = FALSE
  )
  fmt$check(df$.y, "y")
  if (!is.null(lower_name)) {
    df$.lower <- .islh_check_numeric_column(data[[lower_name]], lower_name)
    df$.upper <- .islh_check_numeric_column(data[[upper_name]], upper_name)
    fmt$check(c(df$.lower, df$.upper), "lower")
  }
  if (anyNA(df$.group)) {
    .islh_abort("Column {.field {group_name}} must not have missing values.")
  }
  if (anyNA(df$.x)) {
    .islh_abort("Column {.field {x_name}} must not have missing values.")
  }
  df$.facet <- if (is.null(facet_name)) NA else data[[facet_name]]
  .islh_check_unique_rows(df, c(".x", ".group", ".facet"))

  group_levels <- if (is.factor(df$.group)) {
    levels(droplevels(df$.group))
  } else {
    unique(as.character(df$.group))
  }
  df$.group <- as.character(df$.group)
  styles <- .islh_group_styles(group_levels, comparators)

  # Panels ---------------------------------------------------------------
  panels <- .islh_trend_panels(
    df,
    styles,
    facet_name = facet_name,
    max_lines = max_lines
  )
  df <- panels$data
  styles <- .islh_group_styles(
    group_levels,
    comparators,
    panel = panels$group_panel[group_levels]
  )
  n_panels <- nlevels(df$.panel)

  # Position on the x axis ---------------------------------------------------
  axis <- .islh_trend_x(df$.x)
  df$.xpos <- axis$position
  x_span <- diff(range(df$.xpos))
  if (x_span == 0) {
    x_span <- 1
  }

  # End labels ---------------------------------------------------------------
  df <- df[order(match(df$.group, group_levels), df$.xpos), , drop = FALSE]
  ends <- df[!is.na(df$.y), , drop = FALSE]
  ends <- ends[
    !duplicated(.islh_group_ids(ends, c(".panel", ".group")), fromLast = TRUE),
    ,
    drop = FALSE
  ]
  ends$.label <- paste0(ends$.group, ": ", fmt$label(ends$.y))
  ends$.text_colour <- styles$text_colour[match(ends$.group, styles$level)]

  # Layout. Every preset gives a plot about 300 points tall once text is
  # scaled, and 450 to 620 points wide. Each panel needs its labels' width
  # beside it, so long labels, such as local health area names, put fewer
  # panels in a row. Labels in a split figure are a little smaller.
  label_pt <- base_size * if (n_panels > 1L) 0.85 else 0.92
  label_width <- .islh_text_width_pt(ends$.label, label_pt)
  n_cols <- max(
    1L,
    min(n_panels, 3L, floor(620 / (label_width + 18 + 110 * base_size / 13)))
  )
  n_rows <- ceiling(n_panels / n_cols)
  panel_height <- .islh_panel_height(
    base_size,
    n_rows = n_rows,
    strips = n_panels > 1L,
    title = !is.null(title),
    subtitle = !is.null(subtitle),
    caption = !is.null(caption),
    x_title = !is.null(x_title)
  )

  y_values <- c(df$.y, df$.lower, df$.upper, if (zero) 0)
  y_span <- diff(range(y_values, na.rm = TRUE))
  if (!is.finite(y_span) || y_span == 0) {
    y_span <- max(abs(y_values), 1, na.rm = TRUE)
  }
  # One label's height, with a little air, as a share of the panel, in data
  # units. The panel shows the data plus 6% expansion.
  gap <- label_pt * 1.3 / panel_height * y_span * 1.06
  ends$.label_y <- ends$.y
  for (p in unique(ends$.panel)) {
    at <- ends$.panel == p
    ends$.label_y[at] <- .islh_spread_labels(ends$.y[at], gap)
  }
  offset <- 0.02 * x_span
  ends$.label_x <- ends$.xpos + offset
  moved <- abs(ends$.label_y - ends$.y) > gap * 0.15
  leaders <- ends[moved, , drop = FALSE]

  # Drawing ----------------------------------------------------------------
  colours <- stats::setNames(styles$colour, styles$level)
  linetypes <- stats::setNames(styles$linetype, styles$level)
  df$.linetype <- linetypes[df$.group]
  # Comparators first, so the areas being reported sit on top.
  comparator_levels <- styles$level[styles$role == "comparator"]
  df <- df[order(!df$.group %in% comparator_levels), , drop = FALSE]

  plot <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = .data$.xpos, y = .data$.y, group = .data$.group)
  )
  if (!is.null(lower_name)) {
    plot <- plot +
      ggplot2::geom_ribbon(
        ggplot2::aes(
          ymin = .data$.lower,
          ymax = .data$.upper,
          fill = .data$.group
        ),
        alpha = 0.15,
        colour = NA
      )
  }
  plot <- plot +
    ggplot2::geom_line(
      ggplot2::aes(colour = .data$.group, linetype = .data$.linetype),
      linewidth = 1
    ) +
    ggplot2::geom_point(
      data = ends,
      ggplot2::aes(colour = .data$.group),
      size = 2
    ) +
    ggplot2::geom_segment(
      data = leaders,
      ggplot2::aes(
        x = .data$.xpos,
        y = .data$.y,
        xend = .data$.label_x,
        yend = .data$.label_y,
        colour = .data$.group
      ),
      linewidth = 0.3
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
    ggplot2::scale_colour_manual(values = colours, guide = "none") +
    ggplot2::scale_fill_manual(values = colours, guide = "none") +
    ggplot2::scale_linetype_identity(guide = "none") +
    .islh_trend_x(df$.x, n_breaks = if (n_cols > 1L) 3L else 5L)$scale +
    .islh_value_scale(fmt, format, zero) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      caption = caption,
      x = x_title,
      y = y_title
    ) +
    theme_islh(base_size = base_size) +
    ggplot2::theme(
      legend.position = "none",
      plot.margin = ggplot2::margin(6, label_width + 12, 6, 6),
      panel.spacing.x = grid::unit(label_width + 18, "pt"),
      panel.spacing.y = grid::unit(10, "pt"),
      strip.clip = "off"
    )

  if (zero) {
    plot <- plot + ggplot2::expand_limits(y = 0)
  }
  if (n_panels > 1L) {
    plot <- plot +
      ggplot2::facet_wrap(ggplot2::vars(.data$.panel), ncol = n_cols)
  }
  plot
}

# Which panel each row goes in. Comparators are copied into every panel.
.islh_trend_panels <- function(df, styles, facet_name, max_lines) {
  comparator_levels <- styles$level[styles$role == "comparator"]
  subjects <- styles$level[styles$role != "comparator"]
  is_comparator <- df$.group %in% comparator_levels

  if (!is.null(facet_name)) {
    facet <- .islh_as_ordered(df$.facet)
    panel_levels <- levels(facet)
    df$.panel <- as.character(facet)
  } else if (length(subjects) > max_lines) {
    lha <- islh_areas("lha")
    official <- styles$official[match(subjects, styles$level)]
    if (all(!is.na(official) & official %in% lha$name)) {
      # Short names, such as "South Island", fit above a narrow panel.
      hsda <- islh_area_name(lha$hsda[match(official, lha$name)], "short")
      panel_levels <- intersect(islh_area_name(unique(lha$hsda), "short"), hsda)
      subject_panel <- hsda
      how <- "health service delivery area"
    } else {
      k <- ceiling(length(subjects) / max_lines)
      size <- ceiling(length(subjects) / k)
      index <- (seq_along(subjects) - 1L) %/% size + 1L
      firsts <- subjects[!duplicated(index)]
      lasts <- subjects[!duplicated(index, fromLast = TRUE)]
      panel_levels <- ifelse(
        firsts == lasts,
        firsts,
        paste(firsts, "to", lasts)
      )
      subject_panel <- panel_levels[index]
      how <- "their order in the data"
    }
    .islh_inform(c(
      "i" = "{length(subjects)} lines are too many for one panel, so they are
             split into {length(panel_levels)} panels by {how}.",
      " " = "Comparators are drawn in every panel. Set {.arg facet} or
             {.arg max_lines} to choose the panels yourself."
    ))
    df$.panel <- ifelse(
      is_comparator,
      NA_character_,
      subject_panel[match(df$.group, subjects)]
    )
  } else {
    df$.panel <- "all"
    panel_levels <- "all"
  }

  # Comparator rows without a panel of their own go in every panel.
  everywhere <- is_comparator & is.na(df$.panel)
  if (any(everywhere)) {
    copies <- lapply(panel_levels, function(p) {
      rows <- df[everywhere, , drop = FALSE]
      rows$.panel <- rep(p, nrow(rows))
      rows
    })
    df <- rbind(df[!everywhere, , drop = FALSE], do.call(rbind, copies))
  }
  if (anyNA(df$.panel)) {
    .islh_abort(
      "Column {.field {facet_name}} must not have missing values, except in
       comparator rows."
    )
  }
  df$.panel <- factor(df$.panel, levels = panel_levels)

  group_panel <- stats::setNames(
    as.integer(df$.panel)[match(styles$level, df$.group)],
    styles$level
  )
  group_panel[styles$role == "comparator"] <- 0L
  list(data = df, group_panel = group_panel)
}

# Numeric positions for the x axis and the scale that labels them. Labels
# such as "2023/24" sit at 1, 2, 3; years and dates stay as they are.
.islh_trend_x <- function(x, n_breaks = 5L, call = rlang::caller_env()) {
  if (inherits(x, "POSIXt")) {
    zone <- attr(x, "tzone")
    x <- as.Date(x, tz = if (is.null(zone)) "" else zone[[1]])
  }
  if (inherits(x, "Date")) {
    return(list(
      position = as.numeric(x),
      scale = ggplot2::scale_x_continuous(
        labels = function(b) format(as.Date(b, origin = "1970-01-01"), "%b %Y"),
        breaks = function(limits) {
          as.numeric(scales::breaks_pretty(n = n_breaks)(
            as.Date(limits, origin = "1970-01-01")
          ))
        },
        expand = ggplot2::expansion(mult = c(0.02, 0.02))
      )
    ))
  }
  if (is.numeric(x)) {
    whole <- all(abs(x - round(x)) < 1e-8)
    return(list(
      position = as.numeric(x),
      scale = ggplot2::scale_x_continuous(
        breaks = if (whole) {
          .islh_count_breaks(n = n_breaks)
        } else {
          scales::breaks_extended(n = n_breaks)
        },
        # Years print without a thousands separator.
        labels = function(b) format(b, big.mark = "", trim = TRUE),
        expand = ggplot2::expansion(mult = c(0.02, 0.02))
      )
    ))
  }
  if (is.character(x) || is.factor(x)) {
    ordered <- .islh_as_ordered(x)
    return(list(
      position = as.numeric(ordered),
      scale = ggplot2::scale_x_continuous(
        breaks = seq_along(levels(ordered)),
        labels = levels(ordered),
        minor_breaks = NULL,
        expand = ggplot2::expansion(add = c(0.3, 0.3))
      )
    ))
  }
  .islh_abort(
    "{.arg x} must be numbers, dates or period labels, not
     {.cls {class(x)[1]}}.",
    call = call
  )
}

# Estimated height of one panel in points, from a plot about 300 points tall:
# what is left after the title, axis, strips and spacing.
.islh_panel_height <- function(
  base_size,
  n_rows = 1L,
  strips = FALSE,
  title = FALSE,
  subtitle = FALSE,
  caption = FALSE,
  x_title = FALSE
) {
  used <- 12 +
    base_size * 0.92 * 1.6 +
    title * base_size * 1.3 * 1.5 +
    subtitle * base_size * 1.5 +
    caption * (base_size * 0.85 * 1.5 + 10) +
    x_title * base_size * 1.4 +
    strips * n_rows * base_size * 1.6 +
    (n_rows - 1L) * 10
  max((300 - used) / n_rows, 40)
}

.islh_value_scale <- function(fmt, format, zero) {
  ggplot2::scale_y_continuous(
    labels = fmt$axis,
    breaks = if (format == "count") .islh_count_breaks() else ggplot2::waiver(),
    expand = if (zero) {
      ggplot2::expansion(mult = c(0, 0.06))
    } else {
      ggplot2::expansion(mult = 0.06)
    }
  )
}

.islh_check_comparators <- function(x, call = rlang::caller_env()) {
  if (is.null(x)) {
    return(character())
  }
  if (!is.character(x) || anyNA(x)) {
    .islh_abort(
      "{.arg comparators} must be a character vector of group names.",
      call = call
    )
  }
  x
}
