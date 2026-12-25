#' Draw a trend line figure with comparators and end labels
#'
#' The standard trend figure for slides and reports: one line per area or
#' group over time, with Island Health and British Columbia drawn the same
#' way on every figure. Each line is named at its end with its latest value,
#' so there is no legend to decode.
#'
#' * Island Health is Blue 20 and British Columbia a dashed Grey 45, whatever
#'   else is in the figure. When every other group is an Island Health area,
#'   they keep their colours from [islh_areas()] (South in Blue, Central in
#'   Fern, North in Thistle). Otherwise, all of them take brand colours in
#'   order (Blue, Thistle, Fern, Cedar). Regional districts share some names
#'   with local health areas, so a few matching names do not make a figure one
#'   of Island Health areas; a message says when this happens.
#' * Each line ends with a label such as `"Island Health: 534.4"`, in the
#'   line's colour, darkened where needed to reach 4.5:1 on white. By default,
#'   short names (`"Central Island"`, `"BC"`) keep the right margin compact.
#' * Values are written with [islh_label_rate()] or [islh_label_pct()], so the
#'   figure rounds the same way as every other slide.
#' * With `zero = "auto"`, the y axis anchors at zero when values sit near
#'   zero, and frames the data cleanly when values sit well above zero, so
#'   trends are not squashed into the top of the slide.
#' * A line breaks at a missing value, such as a suppressed year. A value with
#'   no neighbour to join is drawn as a dot. Where a layout writes latest values
#'   away from their line, one from an earlier period than the rest says so, as
#'   in `"456.1 (2023)"`.
#' * More than `max_lines` lines, not counting comparators, cannot be told
#'   apart in one panel. With `layout = "auto"` the figure switches to an HSDA
#'   spotlight plot (`"hsda_spotlight"`) for local health area data, or a
#'   connected dot plot (`"dumbbell"`) for other groups, and a message lists
#'   the other layouts you can choose.
#'
#' @section Layouts:
#'
#' `"lines"` draws every group in one panel, named at the line ends. It suits
#' up to five groups besides the comparators, such as the three HSDAs with
#' Island Health and BC.
#'
#' `"hsda_spotlight"` draws one panel per HSDA with every local health area in
#' grey, the comparators as usual, and the highest and lowest areas in each
#' HSDA (or the areas named in `highlight`) highlighted and labelled. It
#' preserves the full time series while keeping every panel readable.
#'
#' `"dumbbell"` draws one horizontal row per group, with an open dot for its
#' earliest period, a filled dot for its latest period, a segment joining them,
#' the latest value and change on the right, and vertical lines for the
#' comparators. Island Health is marked with a dark blue diamond, at the head of
#' its line or as a row of its own when it is not a comparator. Local health areas group by HSDA by default (`group_by =
#' "auto"`). It returns a single ggplot.
#'
#' `"sparkbar"` puts a 10-year sparkline beside each group's latest value (with
#' optional confidence whiskers) and vertical comparator lines, aligned row by
#' row. Needs the patchwork package.
#'
#' `"small_multiples"` gives each group its own small panel in an aligned grid,
#' with the group name and latest value on two lines in each panel header, one
#' shared value axis, a light range band across all groups (`context =
#' "range"`), and the comparators.
#'
#' `"hsda"` arranges small multiples of local health areas in one tinted row
#' per HSDA, with a key above the rows. Needs the patchwork package.
#'
#' `"auto"`, the default, uses `"lines"` up to `max_lines` groups. Beyond
#' that it uses `"hsda_spotlight"` when every group is a local health area,
#' and `"dumbbell"` otherwise.
#'
#' @section Targets:
#'
#' A range is drawn as a light green band behind the data, and a single value as
#' a dotted green line. Green means on target, so set the range to the values
#' that meet it.
#'
#' A figure with one panel names the target inside the band, or beside the line,
#' where the words are clear of the data. When there is no such place, and in
#' every figure with more than one panel or one row per area, the target is named
#' in the notes above or below the figure.
#'
#' The value axis stretches to include the limits of the target. If that
#' flattens the lines too much, leave `target` out and state the target in the
#' subtitle.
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
#' @param lower,upper Optional confidence-limit columns. Give both or neither.
#' @param facet Optional column that sets the panels of a `"lines"` figure,
#'   such as HSDA. Comparator rows with a missing value in it are drawn in
#'   every panel.
#' @param format `"rate"` for one decimal place, `"percent"` for proportions
#'   from 0 to 1 written as percentages, or `"count"` for whole numbers.
#' @param layout `"auto"`, `"lines"`, `"hsda_spotlight"`, `"dumbbell"`,
#'   `"sparkbar"`, `"small_multiples"` or `"hsda"`. See the layouts section.
#' @param group_by How multi-group layouts (`"dumbbell"`, `"sparkbar"`,
#'   `"small_multiples"`) organise rows or panels: `"auto"` groups local health
#'   areas by HSDA when two or more HSDAs are present, `"hsda"` always groups
#'   local health areas by HSDA, and `"none"` keeps one flat sorted list.
#' @param area_names How area names are written in labels: `"short"`
#'   (`"Central Island"`, `"BC"`), `"official"` (`"Central Vancouver Island"`,
#'   `"British Columbia"`), or `"as_is"` (exact strings from `data`).
#' @param ci How confidence limits are drawn in `"lines"` when `lower` and
#'   `upper` are given: `"auto"` draws ribbons for up to two lines and clean
#'   end-period whiskers for three or more, `"ribbon"` always draws ribbons,
#'   `"end"` always draws end-period whiskers, and `"none"` hides them.
#' @param context Background context in `"small_multiples"` and `"hsda"`:
#'   `"range"` for one light shaded min-max band across all groups, `"lines"`
#'   for thin grey lines for every other group, or `"none"`.
#' @param highlight Areas highlighted in `"hsda_spotlight"`: `"extremes"` for
#'   the highest and lowest area in each HSDA, `"none"`, or a character vector
#'   of area names to spotlight.
#' @param max_lines Most lines in one panel, besides the comparators, from 1
#'   to 5. With `layout = "auto"`, more groups than this switch to
#'   `"hsda_spotlight"` for local health areas and `"dumbbell"` otherwise.
#' @param sort Order rows or panels from the highest latest value to the
#'   lowest. With `FALSE`, keep factor-level order or the order of the data.
#' @param zero `"auto"` (the default) starts the value axis at zero when values
#'   sit near zero and frames the data cleanly otherwise; `TRUE` always starts
#'   at zero; `FALSE` always frames the data.
#' @param target Optional target to mark: two numbers for a range, or one for a
#'   single value. Use `Inf` for a side with no limit, so `c(-Inf, 450)` is 450
#'   or lower. With `format = "percent"`, give proportions: `c(0.9, Inf)` is 90%
#'   or higher. See the targets section.
#' @param target_label Name for the target, such as `"Meets target"`. By
#'   default, it is written out, as in `"Target: 450 or lower"`.
#' @param title,subtitle,caption Plot labels. On a slide, make the title the
#'   takeaway.
#' @param x_title,y_title Axis titles. Both are left out by default.
#' @param base_size Base font size in points, as for [theme_islh()].
#'
#' @return A ggplot object; add layers and scales in the usual way. With
#'   `layout = "sparkbar"` or `"hsda"`, a patchwork: change its theme with `&`,
#'   as in `plot & theme(...)`.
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
#' # The same, with a target of 450 or lower.
#' islh_trend_plot(
#'   trends[trends$area %in% c("Island Health", "British Columbia"), ],
#'   target = c(-Inf, 450),
#'   title = "Island Health has missed the target since 2022",
#'   y_title = "Rate per 100,000"
#' )
#'
#' # The three HSDAs, with end-year confidence whiskers.
#' islh_trend_plot(
#'   trends[trends$area_level != "LHA", ],
#'   lower = lower,
#'   upper = upper
#' )
#'
#' # All 14 local health areas: HSDA spotlight (default), or choose another
#' # layout such as "dumbbell", "small_multiples" or "sparkbar".
#' lha <- trends[trends$area_level != "HSDA", ]
#' islh_trend_plot(
#'   lha,
#'   title = "Rates rose in every local health area",
#'   y_title = "Rate per 100,000"
#' )
#' islh_trend_plot(lha, layout = "dumbbell")
#' islh_trend_plot(lha, layout = "small_multiples")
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
  layout = c(
    "auto",
    "lines",
    "dumbbell",
    "sparkbar",
    "small_multiples",
    "hsda_spotlight",
    "hsda"
  ),
  group_by = c("auto", "hsda", "none"),
  area_names = c("short", "official", "as_is"),
  ci = c("auto", "ribbon", "end", "none"),
  context = c("range", "lines", "none"),
  highlight = "extremes",
  max_lines = 5,
  sort = TRUE,
  zero = "auto",
  target = NULL,
  target_label = NULL,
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
  group_by <- match.arg(group_by)
  area_names <- match.arg(area_names)
  ci <- match.arg(ci)
  context <- match.arg(context)
  highlight <- .islh_check_highlight(highlight)
  .islh_check_zero(zero)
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

  target <- .islh_check_target(target, target_label, fmt, format)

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
  fmt$check(df$.y, y_name)
  .islh_check_some_values(df$.y, y_name)
  if (!is.null(lower_name)) {
    limits <- .islh_limit_columns(data, lower_name, upper_name, fmt)
    df$.lower <- limits$lower
    df$.upper <- limits$upper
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
  .islh_warn_mixed_area_levels(
    df$.group,
    styles,
    facets = if (is.null(facet_name)) NULL else df$.facet
  )
  .islh_inform_partial_areas(styles)

  subjects <- styles$level[styles$role != "comparator"]
  lha_names <- islh_areas("lha")$name
  all_lha <- length(subjects) > 0L &&
    all(styles$official[styles$role != "comparator"] %in% lha_names)

  if (layout == "auto") {
    many <- length(subjects) > max_lines && is.null(facet_name)
    layout <- if (!many) {
      "lines"
    } else if (all_lha) {
      "hsda_spotlight"
    } else {
      "dumbbell"
    }
    if (many) {
      if (all_lha) {
        .islh_inform(c(
          "i" = "{length(subjects)} lines are too many for one panel, so an
                 HSDA spotlight plot ({.val hsda_spotlight}) is drawn instead.",
          " " = "Other {.arg layout} choices: {.val dumbbell},
                 {.val sparkbar}, {.val small_multiples} or {.val hsda}."
        ))
      } else {
        .islh_inform(c(
          "i" = "{length(subjects)} lines are too many for one panel, so a
                 connected dot plot ({.val dumbbell}) is drawn instead.",
          " " = "Other {.arg layout} choices: {.val sparkbar} or
                 {.val small_multiples}."
        ))
      }
    }
  }

  multi_layouts <- c(
    "dumbbell",
    "sparkbar",
    "small_multiples",
    "hsda_spotlight",
    "hsda"
  )
  if (layout %in% multi_layouts) {
    if (!is.null(facet_name)) {
      .islh_abort(
        "{.arg facet} sets the panels of {.code layout = \"lines\"};
         {.code layout = \"{layout}\"} arranges the groups itself."
      )
    }
    if (length(subjects) == 0L) {
      .islh_abort(
        "{.code layout = \"{layout}\"} needs at least one group besides the
         comparators."
      )
    }
    if (layout %in% c("hsda", "hsda_spotlight") && !all_lha) {
      .islh_abort(c(
        "{.code layout = \"{layout}\"} needs every group besides the
         comparators to be an Island Health local health area.",
        i = "Use {.code layout = \"dumbbell\"}, {.code \"sparkbar\"} or
             {.code \"small_multiples\"} for other groups."
      ))
    }
    labels <- list(
      title = title,
      subtitle = subtitle,
      caption = caption,
      x = x_title,
      y = y_title
    )
    band <- !is.null(lower_name) && ci != "none"
    if (band && layout %in% c("hsda_spotlight", "dumbbell")) {
      .islh_inform(c(
        "i" = "{.code layout = \"{layout}\"} does not draw confidence limits.",
        " " = "Use {.code layout = \"sparkbar\"} or {.code \"small_multiples\"}
               to show them."
      ))
    }
    plot <- switch(
      layout,
      dumbbell = .islh_trend_dumbbell(
        df,
        styles,
        fmt = fmt,
        format = format,
        group_by = group_by,
        area_names = area_names,
        sort = sort,
        zero = zero,
        target = target,
        labels = labels,
        base_size = base_size
      ),
      sparkbar = .islh_trend_sparkbar(
        df,
        styles,
        fmt = fmt,
        format = format,
        band = band,
        group_by = group_by,
        area_names = area_names,
        sort = sort,
        zero = zero,
        target = target,
        labels = labels,
        base_size = base_size
      ),
      small_multiples = .islh_trend_small_multiples(
        df,
        styles,
        fmt = fmt,
        format = format,
        band = band,
        context = context,
        group_by = group_by,
        area_names = area_names,
        sort = sort,
        zero = zero,
        target = target,
        labels = labels,
        base_size = base_size
      ),
      hsda_spotlight = .islh_trend_hsda_spotlight(
        df,
        styles,
        fmt = fmt,
        format = format,
        highlight = highlight,
        area_names = area_names,
        zero = zero,
        target = target,
        labels = labels,
        base_size = base_size
      ),
      hsda = .islh_trend_hsda_rows(
        df,
        styles,
        fmt = fmt,
        format = format,
        band = band,
        context = context,
        area_names = area_names,
        sort = sort,
        zero = zero,
        target = target,
        labels = labels,
        base_size = base_size
      )
    )
    needed <- switch(
      layout,
      dumbbell = 420 * base_size / 13,
      sparkbar = 520 * base_size / 13,
      hsda_spotlight = 500 * base_size / 13,
      560 * base_size / 13
    )
    n_subjects <- sum(
      styles$role != "comparator" & styles$level %in% df$.group
    )
    height <- switch(
      layout,
      dumbbell = ,
      sparkbar = 115 + 13.2 * n_subjects,
      small_multiples = 60 + 80 * .islh_small_multiples_rows(n_subjects),
      hsda = 60 + 80 * .islh_n_hsda(styles)
    )
    plot <- .islh_layout_width(plot, needed)
    return(.islh_layout_height(plot, height, base_size))
  }

  # Panels -------------------------------------------------------------------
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
  display_names <- .islh_display_name(ends$.group, area_names, styles)
  ends$.label <- paste0(display_names, ": ", fmt$label(ends$.y))
  ends$.text_colour <- styles$text_colour[match(ends$.group, styles$level)]

  # Resolve confidence interval style.
  has_ci <- !is.null(lower_name) && ci != "none"
  ci_mode <- if (!has_ci) {
    "none"
  } else if (ci == "auto") {
    # Full ribbons read cleanly for 1-2 lines; with 3+ lines they overlap into
    # a smudge, so switch to end-period whiskers.
    if (length(unique(df$.group)) <= 2L) "ribbon" else "end"
  } else {
    ci
  }

  # Layout -------------------------------------------------------------------
  label_pt <- base_size * if (n_panels > 1L) 0.85 else 0.92
  label_width <- .islh_text_width_pt(ends$.label, label_pt)
  n_cols <- max(
    1L,
    min(n_panels, 3L, floor(620 / (label_width + 18 + 110 * base_size / 13)))
  )
  n_rows <- ceiling(n_panels / n_cols)
  if (n_panels > 1L && !is.null(target)) {
    caption <- paste(c(target$note, caption), collapse = "\n")
  }
  panel_height <- .islh_panel_height(
    base_size,
    n_rows = n_rows,
    strips = n_panels > 1L,
    title = !is.null(title),
    subtitle = !is.null(subtitle),
    caption = !is.null(caption),
    x_title = !is.null(x_title)
  )

  ci_vals <- if (ci_mode == "ribbon") {
    c(df$.lower, df$.upper)
  } else if (ci_mode == "end") {
    c(ends$.lower, ends$.upper)
  }
  raw_y <- c(df$.y, ci_vals, target$finite)
  use_zero <- .islh_resolve_zero(zero, raw_y)
  y_values <- c(raw_y, if (use_zero) 0)
  y_span <- diff(range(y_values, na.rm = TRUE))
  if (!is.finite(y_span) || y_span == 0) {
    y_span <- max(abs(y_values), 1, na.rm = TRUE)
  }
  gap <- label_pt * 1.3 / panel_height * y_span * 1.06
  floor <- if (use_zero && all(y_values >= 0, na.rm = TRUE)) 0 else NULL
  ends$.label_y <- ends$.y
  for (p in unique(ends$.panel)) {
    at <- ends$.panel == p
    ends$.label_y[at] <- .islh_spread_by_x(
      ends$.xpos[at],
      ends$.y[at],
      gap,
      tolerance = 0.1 * x_span,
      floor = floor
    )
  }
  ends$.ci_x <- ends$.xpos
  if (ci_mode == "end") {
    step <- 0.026 * x_span
    for (p in unique(ends$.panel)) {
      at <- which(ends$.panel == p)
      ends$.ci_x[at] <- .islh_dodge_ci(
        ends$.xpos[at],
        ends$.y[at],
        ends$.lower[at],
        ends$.upper[at],
        step = step,
        x_tol = 0.01 * x_span,
        y_pad = 0.012 * y_span
      )
    }
    for (p in unique(ends$.panel)) {
      at <- which(ends$.panel == p)
      for (i in at) {
        same <- at[abs(ends$.xpos[at] - ends$.xpos[i]) <= 0.01 * x_span]
        ends$.label_x[i] <- max(ends$.ci_x[same]) + 0.028 * x_span
      }
    }
  } else {
    ends$.label_x <- ends$.xpos + 0.02 * x_span
  }
  moved <- abs(ends$.label_y - ends$.y) > gap * 0.15
  leaders <- ends[moved, , drop = FALSE]
  ci_dodged <- ends[
    ci_mode == "end" &
      !is.na(ends$.lower) &
      !is.na(ends$.upper) &
      abs(ends$.ci_x - ends$.xpos) > 1e-9,
    ,
    drop = FALSE
  ]

  # Target label: beside the band where there is room, or in the caption.
  target_text <- NULL
  if (!is.null(target) && n_panels == 1L) {
    panel_y <- range(y_values, na.rm = TRUE) +
      c(if (use_zero) 0 else -0.06, 0.06) * y_span
    spot <- .islh_target_spot(
      target,
      df[c(
        ".xpos",
        ".y",
        ".group",
        if (ci_mode == "ribbon") {
          c(".lower", ".upper")
        }
      )],
      panel = panel_y,
      width = .islh_text_width_pt(target$label, label_pt) /
        max(380 * base_size / 13 - label_width, 150) *
        x_span,
      height = label_pt * 1.2 / panel_height * y_span * 1.06
    )
    if (is.null(spot)) {
      caption <- paste(c(target$note, caption), collapse = "\n")
    } else {
      target_text <- ggplot2::annotate(
        "text",
        x = spot$x,
        y = spot$y,
        label = target$label,
        hjust = spot$hjust,
        vjust = 0,
        size = label_pt / ggplot2::.pt,
        fontface = "bold",
        family = .islh_font(),
        colour = islh_hex("green", 30)
      )
    }
  }

  # Drawing ------------------------------------------------------------------
  colours <- stats::setNames(styles$colour, styles$level)
  linetypes <- stats::setNames(styles$linetype, styles$level)
  df$.linetype <- linetypes[df$.group]
  # ggplot2 draws groups in level order, not row order, so the levels put the
  # comparators first and the areas being reported on top of them.
  comparator_levels <- styles$level[styles$role == "comparator"]
  draw_order <- c(comparator_levels, setdiff(styles$level, comparator_levels))
  df$.group <- factor(df$.group, levels = draw_order)
  ends$.group <- factor(ends$.group, levels = draw_order)
  leaders$.group <- factor(leaders$.group, levels = draw_order)
  ci_dodged$.group <- factor(ci_dodged$.group, levels = draw_order)

  plot <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = .data$.xpos, y = .data$.y, group = .data$.group)
  ) +
    .islh_target_layers(target)
  if (ci_mode == "ribbon") {
    plot <- plot +
      ggplot2::geom_ribbon(
        ggplot2::aes(
          ymin = .data$.lower,
          ymax = .data$.upper,
          fill = .data$.group
        ),
        alpha = 0.14,
        colour = NA
      )
  }
  plot <- plot +
    ggplot2::geom_line(
      ggplot2::aes(colour = .data$.group, linetype = .data$.linetype),
      linewidth = 1.05,
      na.rm = TRUE
    )
  if (ci_mode == "end") {
    if (nrow(ci_dodged) > 0L) {
      plot <- plot +
        ggplot2::geom_segment(
          data = ci_dodged,
          ggplot2::aes(
            x = .data$.xpos,
            y = .data$.y,
            xend = .data$.ci_x,
            yend = .data$.y,
            colour = .data$.group
          ),
          linewidth = 0.35,
          alpha = 0.55
        )
    }
    plot <- plot +
      ggplot2::geom_errorbar(
        data = ends,
        ggplot2::aes(
          x = .data$.ci_x,
          ymin = .data$.lower,
          ymax = .data$.upper,
          colour = .data$.group
        ),
        width = 0.015 * x_span,
        linewidth = 0.55,
        alpha = 0.85,
        na.rm = TRUE
      )
    if (nrow(ci_dodged) > 0L) {
      plot <- plot +
        ggplot2::geom_point(
          data = ci_dodged,
          ggplot2::aes(
            x = .data$.ci_x,
            y = .data$.y,
            colour = .data$.group
          ),
          size = 1.7
        )
    }
  }
  plot <- plot +
    ggplot2::geom_point(
      data = ends,
      ggplot2::aes(colour = .data$.group),
      size = 2.2
    ) +
    ggplot2::geom_segment(
      data = leaders,
      ggplot2::aes(
        x = .data$.ci_x,
        y = .data$.y,
        xend = .data$.label_x,
        yend = .data$.label_y,
        colour = .data$.group
      ),
      linewidth = 0.3
    ) +
    # The space keeps a label off its point at any figure width.
    ggplot2::geom_text(
      data = ends,
      ggplot2::aes(
        x = .data$.label_x,
        y = .data$.label_y,
        label = paste0(" ", .data$.label),
        colour = I(.data$.text_colour)
      ),
      hjust = 0,
      size = label_pt / ggplot2::.pt,
      fontface = "bold",
      family = .islh_font()
    ) +
    .islh_isolated_layer(
      df,
      c(".panel", ".group"),
      ggplot2::aes(colour = .data$.group),
      size = 1.8
    ) +
    target_text +
    ggplot2::scale_colour_manual(values = colours, guide = "none") +
    ggplot2::scale_fill_manual(values = colours, guide = "none") +
    ggplot2::scale_linetype_identity(guide = "none") +
    .islh_trend_x(df$.x, n_breaks = if (n_cols > 1L) 3L else 5L)$scale +
    .islh_value_scale(fmt, format, use_zero) +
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
      plot.margin = ggplot2::margin(6, label_width + 14, 6, 6),
      panel.spacing.x = grid::unit(label_width + 18, "pt"),
      panel.spacing.y = grid::unit(10, "pt"),
      strip.clip = "off"
    )

  if (use_zero) {
    plot <- plot + ggplot2::expand_limits(y = 0)
  }
  if (n_panels > 1L) {
    plot <- plot +
      ggplot2::facet_wrap(ggplot2::vars(.data$.panel), ncol = n_cols)
  }
  needed <- n_cols * (label_width + 18 + 110 * base_size / 13) + 50
  plot <- .islh_layout_width(plot, needed)
  .islh_label_height(
    plot,
    ends$.label_y,
    ends$.panel,
    gap = gap,
    panels_height = panel_height * n_rows,
    base_size = base_size,
    title = !is.null(title)
  )
}

# Names as end labels, rows and panel titles write them. A group that shares a
# local health area's name but is not treated as one (see
# .islh_group_styles()) keeps its own spelling.
.islh_display_name <- function(name, area_names = "short", styles = NULL) {
  name <- as.character(name)
  if (area_names == "as_is") {
    return(name)
  }
  official <- unname(.islh_area_lookup()[tolower(trimws(name))])
  if (!is.null(styles)) {
    namesake <- styles$role == "other" &
      styles$official %in% islh_areas("lha")$name
    official[name %in% styles$level[namesake]] <- NA_character_
  }
  .islh_write_area_names(name, official, area_names)
}

# Validate and resolve `zero` ("auto", TRUE or FALSE).
.islh_check_zero <- function(zero, call = rlang::caller_env()) {
  ok <- (is.logical(zero) && length(zero) == 1L && !is.na(zero)) ||
    (is.character(zero) && length(zero) == 1L && identical(zero, "auto"))
  if (!ok) {
    .islh_abort(
      "{.arg zero} must be {.val auto}, TRUE or FALSE.",
      call = call
    )
  }
  invisible(zero)
}

.islh_resolve_zero <- function(zero, values, call = rlang::caller_env()) {
  .islh_check_zero(zero, call = call)
  if (is.logical(zero)) {
    return(zero)
  }
  lo <- min(values, na.rm = TRUE)
  hi <- max(values, na.rm = TRUE)
  if (!is.finite(lo) || !is.finite(hi) || hi <= 0) {
    return(FALSE)
  }
  lo <= 0 || lo < 0.35 * hi
}

.islh_check_highlight <- function(x, call = rlang::caller_env()) {
  if (!is.character(x) || length(x) == 0L || anyNA(x)) {
    .islh_abort(
      "{.arg highlight} must be {.val extremes}, {.val none}, or area names.",
      call = call
    )
  }
  x
}

# Records the width, in points before text scaling, that a figure was laid
# out for. islh_save_plot() reads it to warn about a preset too narrow to
# hold it. An attribute survives `+` and `&`.
.islh_layout_width <- function(plot, points) {
  attr(plot, "islh_layout_width") <- points
  plot
}

# Records the height, in points before text scaling, that a crowded figure
# needs below its title: rows of areas or panels, whose labels run into each
# other in less. `points` is for 13-point text. Figures that suit any height
# record nothing. The title's own height is kept beside it, because a slide
# deck moves the title off the figure.
.islh_layout_height <- function(plot, points, base_size) {
  if (!is.null(points)) {
    attr(plot, "islh_layout_height") <- c(
      body = points * base_size / 13,
      title = .islh_title_height(base_size)
    )
  }
  plot
}

.islh_title_height <- function(base_size) {
  base_size * 1.3 * 1.5
}

# The same for end labels that had to be moved apart. They were spaced for a
# plot about 300 points tall (see .islh_panel_height()), with a little room to
# spare: they still clear each other when the panels are a tenth shorter.
.islh_label_height <- function(
  plot,
  y,
  panel,
  gap,
  panels_height,
  base_size,
  title
) {
  closest <- vapply(
    split(y, as.character(panel)),
    function(at) if (length(at) > 1L) min(diff(sort(at))) else Inf,
    numeric(1)
  )
  if (length(closest) > 0L && min(closest) <= gap * 1.05) {
    attr(plot, "islh_layout_height") <- c(
      body = 300 - 0.1 * panels_height - title * .islh_title_height(base_size),
      title = .islh_title_height(base_size)
    )
  }
  plot
}

# How many HSDAs the local health areas among the groups belong to.
.islh_n_hsda <- function(styles) {
  lha <- islh_areas("lha")
  official <- styles$official[styles$role != "comparator"]
  length(unique(stats::na.omit(lha$hsda[match(official, lha$name)])))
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
        i = "Use {.code layout = \"dumbbell\"}, {.code \"sparkbar\"},
             {.code \"small_multiples\"} or {.code \"hsda_spotlight\"}, or set
             {.arg facet} to split them."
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
       comparator rows.",
      call = call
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

# Whole-number breaks for integer periods (such as years 2015:2024). The first
# and last period are always labelled, so the span is clear at a glance, and
# the steps between are even. When no even step ends on the last period, only
# the final gap is shorter, and by no more than half, so its two labels do not
# run together. A full-width panel labels every one of up to seven periods.
.islh_year_breaks <- function(x, n_breaks = 5L) {
  lo <- min(x, na.rm = TRUE)
  hi <- max(x, na.rm = TRUE)
  span <- hi - lo
  if (!is.finite(span) || span <= 0) {
    return(lo)
  }
  if (n_breaks <= 2L || span == 1) {
    return(unique(c(lo, hi)))
  }
  if (span + 1 <= if (n_breaks >= 5L) max(n_breaks, 7L) else n_breaks) {
    return(seq(lo, hi, by = 1))
  }
  # Prefer an exact divisor of `span` that yields <= n_breaks ticks.
  min_step <- ceiling(span / (n_breaks - 1))
  candidates <- seq(min_step, span)
  divisors <- candidates[span %% candidates == 0]
  if (length(divisors) > 0L && span / divisors[1] >= 2) {
    return(seq(lo, hi, by = divisors[1]))
  }
  left_over <- span %% candidates
  step <- candidates[left_over == 0 | left_over >= candidates / 2][1]
  unique(c(seq(lo, hi, by = step), hi))
}

# Numeric positions for the x axis and the scale that labels them. Labels
# such as "2023/24" sit at 1, 2, 3; years and dates stay as they are.
.islh_trend_x <- function(x, n_breaks = 5L, call = rlang::caller_env()) {
  if (inherits(x, "POSIXt")) {
    zone <- attr(x, "tzone")
    x <- as.Date(x, tz = if (is.null(zone)) "" else zone[[1]])
  }
  if (inherits(x, "Date")) {
    short <- scales::label_date_short()
    return(list(
      position = as.numeric(x),
      scale = ggplot2::scale_x_continuous(
        labels = function(b) short(as.Date(b, origin = "1970-01-01")),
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
    year_ticks <- if (whole) .islh_year_breaks(x, n_breaks) else NULL
    return(list(
      position = as.numeric(x),
      scale = ggplot2::scale_x_continuous(
        breaks = if (whole) {
          year_ticks
        } else {
          scales::breaks_extended(n = n_breaks)
        },
        labels = function(b) format(b, big.mark = "", trim = TRUE),
        # A narrow panel drops labels rather than printing them over each
        # other.
        guide = ggplot2::guide_axis(check.overlap = TRUE),
        expand = ggplot2::expansion(mult = c(0.02, 0.02))
      )
    ))
  }
  if (is.character(x) || is.factor(x)) {
    ordered <- .islh_as_ordered(x)
    k <- nlevels(ordered)
    if (n_breaks <= 2L && k >= 2L) {
      at <- c(1L, k)
    } else {
      room <- if (n_breaks >= 5L) 8L else n_breaks
      step <- if (k > room) ceiling(k / room) else 1L
      at <- rev(seq(k, 1L, by = -step))
    }
    return(list(
      position = as.numeric(ordered),
      scale = ggplot2::scale_x_continuous(
        breaks = at,
        labels = levels(ordered)[at],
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

.islh_value_scale <- function(
  fmt,
  format,
  zero,
  n_breaks = 5L,
  limits = NULL
) {
  ggplot2::scale_y_continuous(
    limits = limits,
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

# Spread overlapping end-period confidence whiskers into adjacent x columns
# using greedy interval packing so whiskers never sit on top of one another.
.islh_dodge_ci <- function(xpos, y, lower, upper, step, x_tol, y_pad) {
  out <- xpos
  has <- which(!is.na(lower) & !is.na(upper))
  if (length(has) <= 1L) {
    return(out)
  }
  remaining <- has
  while (length(remaining) > 0L) {
    anchor <- xpos[remaining[1]]
    cluster <- remaining[abs(xpos[remaining] - anchor) <= x_tol]
    remaining <- setdiff(remaining, cluster)
    if (length(cluster) <= 1L) {
      next
    }
    cluster <- cluster[order(-y[cluster], na.last = TRUE)]
    cols <- list()
    for (idx in cluster) {
      lo <- lower[idx] - y_pad
      hi <- upper[idx] + y_pad
      placed <- FALSE
      for (c_i in seq_along(cols)) {
        taken <- cols[[c_i]]
        overlaps <- any(lo <= taken$hi & hi >= taken$lo)
        if (!overlaps) {
          cols[[c_i]] <- list(
            lo = c(taken$lo, lo),
            hi = c(taken$hi, hi)
          )
          out[idx] <- xpos[idx] + (c_i - 1L) * step
          placed <- TRUE
          break
        }
      }
      if (!placed) {
        c_i <- length(cols) + 1L
        cols[[c_i]] <- list(lo = lo, hi = hi)
        out[idx] <- xpos[idx] + (c_i - 1L) * step
      }
    }
  }
  out
}
