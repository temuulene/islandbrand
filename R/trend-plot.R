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
#' * More than `max_lines` lines, not counting comparators, cannot be told
#'   apart in one panel. With `layout = "auto"` the figure then becomes small
#'   multiples, and a message says so. See the layouts section.
#'
#' @section Layouts:
#'
#' `"lines"` draws every group in one panel, named at the line ends. It suits
#' up to five groups besides the comparators, such as the three HSDAs with
#' Island Health and BC.
#'
#' `"small_multiples"` gives each group its own small panel, such as one for
#' each of the 14 local health areas. The group is drawn in its colour, the
#' comparators as they are everywhere else, and every other group as a thin
#' grey line for context. Each panel shows the group's latest value at its
#' line end, panels share one value axis so they compare at a glance, and
#' the caption explains the grey lines. With `sort = TRUE` the panels run
#' from the highest latest value to the lowest.
#'
#' `"auto"`, the default, uses `"lines"` up to `max_lines` groups and
#' `"small_multiples"` beyond.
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
#' @param facet Optional column that sets the panels of a `"lines"` figure,
#'   such as HSDA. Comparator rows with a missing value in it are drawn in
#'   every panel.
#' @param format `"rate"` for one decimal place, `"percent"` for proportions
#'   from 0 to 1 written as percentages, or `"count"` for whole numbers.
#' @param layout `"auto"`, `"lines"` or `"small_multiples"`. See the layouts
#'   section.
#' @param max_lines Most lines in one panel, besides the comparators, from 1
#'   to 5. With `layout = "auto"`, more groups than this give small
#'   multiples.
#' @param sort In small multiples, order the panels from the highest latest
#'   value to the lowest. With `FALSE`, panels keep factor-level order or the
#'   order of the data.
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
#' # All 14 local health areas: one small panel each, with Island Health.
#' islh_trend_plot(
#'   trends[trends$level %in% c("LHA", "Island Health"), ],
#'   title = "Rates rose in every local health area"
#' )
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
  layout = c("auto", "lines", "small_multiples"),
  max_lines = 5,
  sort = TRUE,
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
  layout <- match.arg(layout)
  zero <- .islh_check_flag(zero, "zero")
  sort <- .islh_check_flag(sort, "sort")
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

  subjects <- styles$level[styles$role != "comparator"]
  if (layout == "auto") {
    many <- length(subjects) > max_lines && is.null(facet_name)
    layout <- if (many) "small_multiples" else "lines"
    if (many) {
      .islh_inform(c(
        "i" = "{length(subjects)} lines are too many for one panel, so each
               has its own small panel, with the others in grey.",
        " " = "Use {.code layout = \"lines\"} with {.arg facet} to choose
               panels yourself."
      ))
    }
  }
  if (layout == "small_multiples") {
    if (!is.null(facet_name)) {
      .islh_abort(
        "{.arg facet} sets the panels of {.code layout = \"lines\"}; small
         multiples have one panel per group."
      )
    }
    if (length(subjects) == 0L) {
      .islh_abort(
        "Small multiples need at least one group besides the comparators."
      )
    }
    return(.islh_trend_small_multiples(
      df,
      styles,
      fmt = fmt,
      format = format,
      band = !is.null(lower_name),
      sort = sort,
      zero = zero,
      labels = list(
        title = title,
        subtitle = subtitle,
        caption = caption,
        x = x_title,
        y = y_title
      ),
      base_size = base_size
    ))
  }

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
.islh_trend_panels <- function(
  df,
  styles,
  facet_name,
  max_lines,
  call = rlang::caller_env()
) {
  comparator_levels <- styles$level[styles$role == "comparator"]
  subjects <- styles$level[styles$role != "comparator"]
  is_comparator <- df$.group %in% comparator_levels

  if (!is.null(facet_name)) {
    facet <- .islh_as_ordered(df$.facet)
    panel_levels <- levels(facet)
    df$.panel <- as.character(facet)
  } else if (length(subjects) > max_lines) {
    .islh_abort(
      c(
        "{length(subjects)} lines are too many for one panel.",
        i = "Use {.code layout = \"small_multiples\"} for one panel per group,
             or set {.arg facet} to split them."
      ),
      call = call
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

# One small panel per group. Each panel draws its group in colour, the
# comparators as they appear everywhere else, and every other group as a thin
# Grey 85 line, so the reader sees where the group sits among the rest. The
# panels share one value axis.
.islh_trend_small_multiples <- function(
  df,
  styles,
  fmt,
  format,
  band,
  sort,
  zero,
  labels,
  base_size
) {
  subjects <- styles$level[styles$role != "comparator"]
  comparator_levels <- styles$level[styles$role == "comparator"]

  axis <- .islh_trend_x(df$.x, n_breaks = 3L)
  df$.xpos <- axis$position
  df <- df[order(df$.xpos), , drop = FALSE]
  latest <- df[!is.na(df$.y), , drop = FALSE]
  latest <- latest[!duplicated(latest$.group, fromLast = TRUE), , drop = FALSE]
  if (sort) {
    value <- latest$.y[match(subjects, latest$.group)]
    subjects <- subjects[order(-value, na.last = TRUE)]
  }

  copy_into_panels <- function(rows, panels) {
    if (nrow(rows) == 0L || length(panels) == 0L) {
      out <- rows[0, , drop = FALSE]
      out$.panel <- character()
      return(out)
    }
    do.call(
      rbind,
      lapply(panels, function(p) {
        rows$.panel <- rep(p, nrow(rows))
        rows
      })
    )
  }
  focus <- df[df$.group %in% subjects, , drop = FALSE]
  focus$.panel <- focus$.group
  context <- copy_into_panels(
    df[df$.group %in% subjects, , drop = FALSE],
    subjects
  )
  context <- context[context$.group != context$.panel, , drop = FALSE]
  comps <- copy_into_panels(
    df[df$.group %in% comparator_levels, , drop = FALSE],
    subjects
  )
  ends <- latest[latest$.group %in% subjects, , drop = FALSE]
  ends$.panel <- ends$.group
  ends$.label <- fmt$label(ends$.y)
  for (name in c("focus", "context", "comps", "ends")) {
    part <- get(name)
    part$.panel <- factor(part$.panel, levels = subjects)
    assign(name, part)
  }
  comps$.linetype <- styles$linetype[match(comps$.group, styles$level)]

  # About twice as many columns as rows suits a wide slide frame: 14 areas
  # give 5 columns and 3 rows.
  n <- length(subjects)
  n_rows <- if (n <= 3L) 1L else ceiling(sqrt(n / 2))
  n_cols <- ceiling(n / n_rows)
  label_pt <- base_size * 0.85
  label_width <- .islh_text_width_pt(ends$.label, label_pt)
  # Each column, a panel and the gap beside it, is about 560 points over the
  # number of columns once the axis is drawn, and a panel title may run into
  # the gap. Titles shrink, to no less than 0.7 of the base size, until the
  # longest fits; only a name that still does not fit wraps onto a second
  # line.
  column_pt <- 560 / n_cols
  strip_rel <- 0.85
  while (
    strip_rel > 0.7 &&
      .islh_text_width_pt(subjects, base_size * strip_rel) > column_pt
  ) {
    strip_rel <- strip_rel - 0.05
  }
  strip_pt <- base_size * strip_rel
  widest <- .islh_text_width_pt(subjects, strip_pt)
  longest <- max(nchar(subjects))
  wrap_at <- if (widest > column_pt) {
    max(8L, floor(longest * column_pt / widest))
  } else {
    longest
  }
  x_span <- diff(range(df$.xpos))
  if (x_span == 0) {
    x_span <- 1
  }

  colours <- stats::setNames(styles$colour, styles$level)
  key <- .islh_small_multiples_key(styles, comparator_levels, df$.group)
  caption <- if (is.null(labels$caption)) {
    key
  } else {
    paste(key, labels$caption, sep = "\n")
  }

  plot <- ggplot2::ggplot(
    mapping = ggplot2::aes(x = .data$.xpos, y = .data$.y, group = .data$.group)
  ) +
    ggplot2::geom_line(
      data = context,
      colour = islh_hex("grey", 85),
      linewidth = 0.4
    )
  if (band) {
    plot <- plot +
      ggplot2::geom_ribbon(
        data = focus,
        ggplot2::aes(
          ymin = .data$.lower,
          ymax = .data$.upper,
          fill = .data$.group
        ),
        alpha = 0.18,
        colour = NA
      )
  }
  plot +
    ggplot2::geom_line(
      data = comps,
      ggplot2::aes(colour = .data$.group, linetype = .data$.linetype),
      linewidth = 0.6
    ) +
    ggplot2::geom_line(
      data = focus,
      ggplot2::aes(colour = .data$.group),
      linewidth = 1.2
    ) +
    ggplot2::geom_point(
      data = ends,
      ggplot2::aes(colour = .data$.group),
      size = 2
    ) +
    ggplot2::geom_text(
      data = ends,
      ggplot2::aes(x = .data$.xpos + 0.03 * x_span, label = .data$.label),
      hjust = 0,
      size = label_pt / ggplot2::.pt,
      fontface = "bold",
      colour = islh_hex("grey", 15),
      family = .islh_font()
    ) +
    ggplot2::facet_wrap(
      ggplot2::vars(.data$.panel),
      ncol = n_cols,
      labeller = ggplot2::label_wrap_gen(width = wrap_at)
    ) +
    ggplot2::scale_colour_manual(values = colours, guide = "none") +
    ggplot2::scale_fill_manual(values = colours, guide = "none") +
    ggplot2::scale_linetype_identity(guide = "none") +
    axis$scale +
    .islh_value_scale(fmt, format, zero, n_breaks = 3L) +
    (if (zero) ggplot2::expand_limits(y = 0)) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(
      title = labels$title,
      subtitle = labels$subtitle,
      caption = caption,
      x = labels$x,
      y = labels$y
    ) +
    theme_islh(base_size = base_size) +
    ggplot2::theme(
      legend.position = "none",
      strip.text = ggplot2::element_text(size = ggplot2::rel(strip_rel)),
      strip.clip = "off",
      panel.spacing.x = grid::unit(label_width + 10, "pt"),
      panel.spacing.y = grid::unit(8, "pt"),
      plot.margin = ggplot2::margin(6, label_width + 10, 6, 6)
    )
}

# The caption that says what the grey and comparator lines are.
.islh_small_multiples_key <- function(styles, comparator_levels, present) {
  subjects <- styles$role != "comparator"
  areas <- all(styles$role[subjects] == "area")
  parts <- paste0(
    "Grey lines: the other ",
    if (areas) "areas" else "groups",
    "."
  )
  shown <- intersect(comparator_levels, unique(present))
  official <- styles$official[match(shown, styles$level)]
  if ("Island Health" %in% official) {
    parts <- c(parts, "Dark blue line: Island Health.")
  }
  if ("British Columbia" %in% official) {
    parts <- c(parts, "Dashed grey line: British Columbia.")
  }
  other <- shown[!official %in% c("Island Health", "British Columbia")]
  if (length(other) > 0L) {
    parts <- c(
      parts,
      paste0("Also shown: ", paste(other, collapse = ", "), ".")
    )
  }
  paste(parts, collapse = " ")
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

.islh_value_scale <- function(fmt, format, zero, n_breaks = 5L) {
  ggplot2::scale_y_continuous(
    labels = fmt$axis,
    breaks = if (format == "count") {
      .islh_count_breaks(n = n_breaks)
    } else {
      scales::breaks_extended(n = n_breaks)
    },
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
