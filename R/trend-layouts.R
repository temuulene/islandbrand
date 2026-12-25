# Multi-group layouts for islh_trend_plot():
#
# * "hsda_spotlight" — one panel per HSDA highlighting the highest and lowest
#                      (or caller-selected) local health areas (default for >5
#                      local health areas).
# * "dumbbell"       — connected start-to-end dot plot, grouped by HSDA or
#                      ranked, with vertical comparator lines (default for >5
#                      non-LHA groups).
# * "sparkbar"       — side-by-side 14-row sparklines and latest-value dots
#                      (with optional CI whiskers) and comparator lines.
# * "small_multiples"— aligned grid of clean panels with a min-max range band
#                      (or peer lines / none), uniform HSDA colours and
#                      two-line panel headers (name + latest value).
# * "hsda"           — one tinted row per HSDA (patchwork).

# Borderless geom_label() with a subtle white knockout fill that works cleanly
# on both ggplot2 3.5.x (label.size = 0) and ggplot2 >= 4.0.0 (linewidth = 0).
.islh_geom_label_halo <- function(
  mapping = NULL,
  data = NULL,
  ...,
  alpha = 0.9,
  padding = 0.1
) {
  args <- list(
    mapping = mapping,
    data = data,
    fill = grDevices::adjustcolor("white", alpha.f = alpha),
    label.padding = grid::unit(padding, "lines"),
    ...
  )
  if (utils::packageVersion("ggplot2") >= "4.0.0") {
    args$linewidth <- 0
  } else {
    args$label.size <- 0
  }
  do.call(ggplot2::geom_label, args)
}

# Balanced, vibrant mid-tone colours (~5:1 on white) for each HSDA so every
# local health area stands out clearly from dark-blue Island Health (Blue 20)
# and never drops to near-black.
.islh_hsda_focus_colours <- function() {
  c(
    "South Vancouver Island" = islh_hex("blue", 45),
    "Central Vancouver Island" = islh_hex("fern", 45),
    "North Vancouver Island" = islh_hex("thistle", 50)
  )
}

# One focal colour per subject: its HSDA's balanced colour when the subjects
# are Island Health areas, or Blue 45 for general groups. Island Health and
# British Columbia keep their fixed colours when they are drawn as subjects, so
# Island Health is never the same blue as South Vancouver Island.
.islh_subject_focus_colours <- function(styles) {
  subjects <- styles[styles$role != "comparator", , drop = FALSE]
  lha <- islh_areas("lha")
  hsda_cols <- .islh_hsda_focus_colours()

  out <- rep(islh_hex("blue", 45), nrow(subjects))
  names(out) <- subjects$level
  is_area <- subjects$role == "area"
  is_lha <- is_area & subjects$official %in% lha$name
  if (any(is_lha)) {
    parent <- lha$hsda[match(subjects$official[is_lha], lha$name)]
    out[is_lha] <- unname(hsda_cols[parent])
  }
  is_hsda <- is_area & subjects$official %in% names(hsda_cols)
  if (any(is_hsda)) {
    out[is_hsda] <- unname(hsda_cols[subjects$official[is_hsda]])
  }
  is_fixed <- subjects$official %in% .islh_comparator_definition$name
  out[is_fixed] <- subjects$colour[is_fixed]
  out
}

# Human-readable period string for subtitles and legends.
.islh_period_text <- function(x) {
  if (inherits(x, "POSIXt")) {
    zone <- attr(x, "tzone")
    x <- as.Date(x, tz = if (is.null(zone)) "" else zone[[1]])
  }
  if (inherits(x, "Date")) {
    return(format(x, "%b %Y"))
  }
  if (is.numeric(x)) {
    return(format(x, big.mark = "", trim = TRUE))
  }
  as.character(x)
}

# The latest position any subject has a value for: the period a figure's
# "latest" values are read as.
.islh_end_position <- function(latest, styles) {
  at <- latest$.group %in% styles$level[styles$role != "comparator"]
  # With no subject values at all, the comparators' last period.
  max(latest$.xpos[if (any(at)) at else TRUE])
}

# "2023" for each row whose latest value is not from the figure's last period,
# as when the last year is suppressed, and "" for the rest. Without it, an older
# value would read as the last period's.
.islh_stale_period <- function(latest, end_position) {
  ifelse(
    latest$.xpos == end_position,
    "",
    .islh_period_text(latest$.x)
  )
}

# Short summary of comparator latest values for a subtitle or caption. A value
# from another period than the subjects' last one names its period.
.islh_comparator_note <- function(
  latest,
  styles,
  comparator_levels,
  fmt,
  area_names,
  island_health_cue = "Dark blue"
) {
  end_position <- .islh_end_position(latest, styles)
  items <- character()
  for (level in comparator_levels) {
    at <- which(latest$.group == level)
    if (length(at) == 0L || is.na(latest$.y[at[1]])) {
      next
    }
    row <- latest[at[1], , drop = FALSE]
    period <- .islh_stale_period(row, end_position)
    value <- paste0(fmt$label(row$.y), if (nzchar(period)) ", ", period)
    official <- styles$official[styles$level == level]
    nm <- .islh_display_name(level, area_names)
    cue <- if (identical(official, "Island Health")) {
      island_health_cue
    } else if (identical(official, "British Columbia")) {
      "Dashed grey"
    } else {
      "Long-dashed"
    }
    items <- c(items, paste0(cue, ": ", nm, " (", value, ")"))
  }
  paste(items, collapse = " \u00b7 ")
}

.islh_wrap_note <- function(text, width = 82L) {
  if (is.null(text) || !nzchar(text) || nchar(text) <= width) {
    return(text)
  }
  sep <- " \u00b7 "
  parts <- strsplit(text, sep, fixed = TRUE)[[1]]
  if (length(parts) <= 1L) {
    return(paste(strwrap(text, width = width), collapse = "\n"))
  }
  lines <- character()
  current <- ""
  for (part in parts) {
    if (!nzchar(current)) {
      current <- part
    } else if (nchar(current) + nchar(sep) + nchar(part) <= width) {
      current <- paste0(current, sep, part)
    } else {
      lines <- c(lines, current)
      current <- part
    }
  }
  if (nzchar(current)) {
    lines <- c(lines, current)
  }
  wrapped <- unlist(
    lapply(lines, function(line) {
      if (nchar(line) > width) strwrap(line, width = width) else line
    }),
    use.names = FALSE
  )
  paste(wrapped, collapse = "\n")
}

# Resolve whether to group rows by HSDA.
.islh_use_hsda_groups <- function(group_by, styles, all_lha) {
  if (group_by == "none") {
    return(FALSE)
  }
  if (group_by == "hsda") {
    return(all_lha)
  }
  all_lha && .islh_n_hsda(styles) >= 2L
}

# Order subjects, optionally grouped by HSDA and/or sorted by latest value.
.islh_order_subjects <- function(
  subjects,
  latest,
  styles,
  sort,
  by_hsda
) {
  val <- latest$.y[match(subjects, latest$.group)]
  if (!by_hsda) {
    if (sort) {
      subjects <- subjects[order(-val, na.last = TRUE)]
    }
    return(list(subjects = subjects, hsda = NULL))
  }
  lha <- islh_areas("lha")
  hsda_levels <- islh_areas("hsda")$name
  official <- styles$official[match(subjects, styles$level)]
  parent <- lha$hsda[match(official, lha$name)]
  hsda_rank <- match(parent, hsda_levels)
  if (sort) {
    ord <- order(hsda_rank, -val, na.last = TRUE)
  } else {
    ord <- order(hsda_rank, seq_along(subjects))
  }
  subjects <- subjects[ord]
  parent <- parent[ord]
  present_hsda <- hsda_levels[hsda_levels %in% parent]
  short_levels <- unname(suppressWarnings(
    islh_area_name(present_hsda, "short")
  ))
  hsda_short <- unname(suppressWarnings(islh_area_name(parent, "short")))
  list(
    subjects = subjects,
    hsda = stats::setNames(
      factor(hsda_short, levels = short_levels),
      subjects
    )
  )
}

# 1. Dumbbell (start -> latest connected dot plot) ----------------------------

.islh_trend_dumbbell <- function(
  df,
  styles,
  fmt,
  format,
  group_by,
  area_names,
  sort,
  zero,
  target = NULL,
  labels,
  base_size,
  call = rlang::caller_env()
) {
  subjects <- styles$level[styles$role != "comparator"]
  comparator_levels <- styles$level[styles$role == "comparator"]
  lha_names <- islh_areas("lha")$name
  all_lha <- length(subjects) > 0L &&
    all(styles$official[styles$role != "comparator"] %in% lha_names)

  axis <- .islh_trend_x(df$.x, call = call)
  df$.xpos <- axis$position
  df <- df[order(df$.xpos), , drop = FALSE]
  valid <- df[!is.na(df$.y), , drop = FALSE]
  first <- valid[!duplicated(valid$.group), , drop = FALSE]
  last <- valid[!duplicated(valid$.group, fromLast = TRUE), , drop = FALSE]

  by_hsda <- .islh_use_hsda_groups(group_by, styles, all_lha)
  ordered <- .islh_order_subjects(subjects, last, styles, sort, by_hsda)
  subjects <- ordered$subjects

  sub_first <- first[match(subjects, first$.group), , drop = FALSE]
  sub_last <- last[match(subjects, last$.group), , drop = FALSE]
  focus_cols <- .islh_subject_focus_colours(styles)

  rows <- data.frame(
    .group = subjects,
    .name = .islh_display_name(subjects, area_names, styles),
    .first = sub_first$.y,
    .last = sub_last$.y,
    .first_x = sub_first$.xpos,
    .last_x = sub_last$.xpos,
    .first_period = .islh_period_text(sub_first$.x),
    .last_period = .islh_period_text(sub_last$.x),
    .colour = unname(focus_cols[subjects]),
    .diamond = styles$official[match(subjects, styles$level)] %in%
      "Island Health",
    stringsAsFactors = FALSE
  )
  rows <- rows[!is.na(rows$.last), , drop = FALSE]
  if (nrow(rows) == 0L) {
    .islh_abort("No subject group has a non-missing value to draw.", call = call)
  }

  # Highest at top.
  rows$.name <- factor(rows$.name, levels = rev(rows$.name))
  if (by_hsda) {
    rows$.hsda <- ordered$hsda[rows$.group]
  }

  # Label with latest value and change since the first period when meaningful.
  rows$.label <- fmt$label(rows$.last)
  has_span <- rows$.first_x != rows$.last_x
  change <- rep(NA_character_, nrow(rows))
  if (any(has_span)) {
    if (format == "percent") {
      diff_pp <- (rows$.last[has_span] - rows$.first[has_span]) * 100
      change[has_span] <- paste0(
        sub("%$", "", islh_label_pct(diff_pp, scale = 1, sign = TRUE)),
        " pp"
      )
    } else {
      pos <- has_span & rows$.first > 0
      if (any(pos)) {
        pct <- (rows$.last[pos] - rows$.first[pos]) / rows$.first[pos]
        change[pos] <- islh_label_pct(pct, sign = TRUE)
      }
    }
  }

  # The legend names one first and one last period. A row that covers others,
  # as when its last year is suppressed, carries its own.
  end_position <- max(rows$.last_x)
  end_lbl <- rows$.last_period[match(end_position, rows$.last_x)]
  start_lbl <- NULL
  own_period <- ifelse(rows$.last_x == end_position, "", rows$.last_period)
  if (any(has_span)) {
    starts <- sort(rows$.first_x[has_span])
    counts <- tabulate(match(starts, unique(starts)))
    start_position <- unique(starts)[which.max(counts)]
    start_lbl <- rows$.first_period[has_span][
      match(start_position, rows$.first_x[has_span])
    ]
    differs <- has_span &
      (rows$.first_x != start_position | rows$.last_x != end_position)
    own_period[differs] <- paste0(
      rows$.first_period[differs],
      "\u2013",
      rows$.last_period[differs]
    )
  }
  note <- ifelse(is.na(change), "", change)
  note <- paste0(
    note,
    ifelse(nzchar(note) & nzchar(own_period), ", ", ""),
    own_period
  )
  rows$.label <- paste0(
    rows$.label,
    ifelse(nzchar(note), paste0(" (", note, ")"), "")
  )
  rows$.label_x <- pmax(rows$.first, rows$.last, na.rm = TRUE)

  comp_rows <- last[last$.group %in% comparator_levels, , drop = FALSE]
  comp_rows$.colour <- styles$colour[match(comp_rows$.group, styles$level)]
  comp_rows$.linetype <- styles$linetype[match(comp_rows$.group, styles$level)]

  all_vals <- c(rows$.first, rows$.last, comp_rows$.y, target$finite)
  use_zero <- .islh_resolve_zero(zero, all_vals, call = call)
  if (use_zero) {
    all_vals <- c(all_vals, 0)
  }
  span <- diff(range(all_vals, na.rm = TRUE))
  if (!is.finite(span) || span == 0) {
    span <- max(abs(all_vals), 1, na.rm = TRUE)
  }
  rows$.label_at <- rows$.label_x + 0.025 * span

  comp_note <- .islh_comparator_note(
    last,
    styles,
    comparator_levels,
    fmt,
    area_names,
    island_health_cue = "Diamond"
  )
  legend_line <- .islh_wrap_note(paste(
    c(
      if (!is.null(start_lbl)) {
        paste0("Open: ", start_lbl, " \u00b7 Filled: ", end_lbl)
      } else {
        paste0("Dot: ", end_lbl)
      },
      if (nzchar(comp_note)) comp_note,
      target$note
    ),
    collapse = " \u00b7 "
  ))
  subtitle <- labels$subtitle
  if (is.null(subtitle)) {
    subtitle <- legend_line
  }
  caption <- labels$caption
  if (!is.null(labels$subtitle)) {
    caption <- if (is.null(caption)) {
      legend_line
    } else {
      paste(legend_line, caption, sep = "\n")
    }
  }

  label_pt <- base_size * 0.76
  label_width <- .islh_text_width_pt(rows$.label, label_pt)

  # Island Health is a diamond, as a row or at the head of its line, so it does
  # not rest on telling two blues apart from South Vancouver Island.
  rows$.shape_first <- ifelse(rows$.diamond, 23, 21)
  rows$.shape_last <- ifelse(rows$.diamond, 18, 19)
  rows$.size_last <- ifelse(rows$.diamond, 4.4, 3.0)
  ih_line <- comp_rows[
    styles$official[match(comp_rows$.group, styles$level)] %in% "Island Health",
    ,
    drop = FALSE
  ]
  # The top edge of the first panel: its rows, plus the 0.6 a discrete axis
  # leaves beyond the last one.
  first_rows <- if (by_hsda) {
    sum(rows$.hsda == levels(droplevels(rows$.hsda))[1])
  } else {
    nrow(rows)
  }
  ih_line$.top <- rep(first_rows + 0.6, nrow(ih_line))
  if (by_hsda && nrow(ih_line) > 0L) {
    ih_line$.hsda <- factor(
      rep(levels(droplevels(rows$.hsda))[1], nrow(ih_line)),
      levels = levels(rows$.hsda)
    )
  }

  plot <- ggplot2::ggplot(rows, ggplot2::aes(y = .data$.name)) +
    .islh_target_layers(target, axis = "x")
  if (nrow(comp_rows) > 0L) {
    plot <- plot +
      ggplot2::geom_vline(
        data = comp_rows,
        ggplot2::aes(
          xintercept = .data$.y,
          colour = I(.data$.colour),
          linetype = I(.data$.linetype)
        ),
        linewidth = 0.65
      )
  }
  if (any(has_span)) {
    plot <- plot +
      ggplot2::geom_segment(
        data = rows[has_span, , drop = FALSE],
        ggplot2::aes(
          x = .data$.first,
          xend = .data$.last,
          yend = .data$.name,
          colour = I(.data$.colour)
        ),
        linewidth = 1.15,
        alpha = 0.55
      ) +
      ggplot2::geom_point(
        data = rows[has_span, , drop = FALSE],
        ggplot2::aes(x = .data$.first, shape = I(.data$.shape_first)),
        fill = "white",
        colour = islh_hex("grey", 45),
        stroke = 0.9,
        size = 2.4
      )
  }
  plot <- plot +
    ggplot2::geom_point(
      ggplot2::aes(
        x = .data$.last,
        colour = I(.data$.colour),
        shape = I(.data$.shape_last),
        size = I(.data$.size_last)
      )
    ) +
    .islh_geom_label_halo(
      ggplot2::aes(x = .data$.label_at, label = .data$.label),
      hjust = 0,
      padding = 0.05,
      size = label_pt / ggplot2::.pt,
      fontface = "bold",
      colour = islh_hex("grey", 15),
      family = .islh_font()
    ) +
    (if (nrow(ih_line) > 0L) {
      ggplot2::geom_point(
        data = ih_line,
        ggplot2::aes(x = .data$.y, y = .data$.top, colour = I(.data$.colour)),
        shape = 18,
        size = 4.4
      )
    }) +
    ggplot2::scale_x_continuous(
      labels = fmt$axis,
      guide = ggplot2::guide_axis(check.overlap = TRUE),
      breaks = if (format == "count") {
        .islh_count_breaks()
      } else {
        scales::breaks_extended(n = 5L)
      },
      expand = if (use_zero) {
        ggplot2::expansion(mult = c(0, 0.05))
      } else {
        ggplot2::expansion(mult = c(0.05, 0.05))
      }
    ) +
    (if (use_zero) ggplot2::expand_limits(x = 0)) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(
      title = labels$title,
      subtitle = subtitle,
      caption = caption,
      x = labels$y,
      y = NULL
    ) +
    theme_islh(base_size = base_size, grid = "x") +
    ggplot2::theme(
      legend.position = "none",
      axis.text.y = ggplot2::element_text(size = ggplot2::rel(0.84)),
      axis.line.y = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(6, label_width + 18, 6, 6)
    )

  if (by_hsda) {
    plot <- plot +
      ggplot2::facet_grid(
        rows = ggplot2::vars(.data$.hsda),
        scales = "free_y",
        space = "free_y",
        switch = "y"
      ) +
      ggplot2::theme(
        strip.placement = "outside",
        strip.text.y.left = ggplot2::element_text(
          angle = 0,
          hjust = 0,
          vjust = 0.5,
          face = "bold",
          size = ggplot2::rel(0.86),
          colour = islh_hex("blue", 20),
          margin = ggplot2::margin(r = 8)
        ),
        panel.spacing.y = grid::unit(6, "pt")
      )
  }
  plot
}

# 2. Sparkline + Ranked Bar / Dot scorecard -----------------------------------

.islh_trend_sparkbar <- function(
  df,
  styles,
  fmt,
  format,
  band,
  group_by,
  area_names,
  sort,
  zero,
  target = NULL,
  labels,
  base_size,
  call = rlang::caller_env()
) {
  .islh_require("patchwork", "the sparkbar layout of islh_trend_plot()", call)
  subjects <- styles$level[styles$role != "comparator"]
  comparator_levels <- styles$level[styles$role == "comparator"]
  lha_names <- islh_areas("lha")$name
  all_lha <- length(subjects) > 0L &&
    all(styles$official[styles$role != "comparator"] %in% lha_names)

  axis <- .islh_trend_x(df$.x, n_breaks = 2L, call = call)
  df$.xpos <- axis$position
  df <- df[order(df$.xpos), , drop = FALSE]
  valid <- df[!is.na(df$.y), , drop = FALSE]
  last <- valid[!duplicated(valid$.group, fromLast = TRUE), , drop = FALSE]

  by_hsda <- .islh_use_hsda_groups(group_by, styles, all_lha)
  ordered <- .islh_order_subjects(subjects, last, styles, sort, by_hsda)
  subjects <- ordered$subjects
  focus_cols <- .islh_subject_focus_colours(styles)

  display <- .islh_display_name(subjects, area_names, styles)
  name_map <- stats::setNames(display, subjects)

  # Build latest-value rows.
  sub_last <- last[match(subjects, last$.group), , drop = FALSE]
  sub_last <- sub_last[!is.na(sub_last$.y), , drop = FALSE]
  subjects <- sub_last$.group
  row_levels <- rev(unname(name_map[subjects]))
  sub_last$.name <- factor(unname(name_map[subjects]), levels = row_levels)
  sub_last$.colour <- unname(focus_cols[subjects])
  end_position <- .islh_end_position(last, styles)
  stale <- .islh_stale_period(sub_last, end_position)
  sub_last$.label <- paste0(
    fmt$label(sub_last$.y),
    ifelse(nzchar(stale), paste0(" (", stale, ")"), "")
  )
  if (by_hsda) {
    sub_last$.hsda <- ordered$hsda[subjects]
  }

  # Sparkline panel: scale each series into [row - 0.34, row + 0.34] on one
  # shared value range so slopes are comparable across rows. Missing values
  # stay in, so a line breaks at a suppressed period instead of crossing it.
  sub_df <- df[df$.group %in% subjects, , drop = FALSE]
  sub_df$.name <- factor(unname(name_map[sub_df$.group]), levels = row_levels)
  sub_df$.colour <- unname(focus_cols[sub_df$.group])
  if (by_hsda) {
    sub_df$.hsda <- ordered$hsda[sub_df$.group]
    sub_df$.row_in_facet <- stats::ave(
      as.numeric(sub_df$.name),
      sub_df$.hsda,
      FUN = function(v) match(v, sort(unique(v)))
    )
  } else {
    sub_df$.row_in_facet <- as.numeric(sub_df$.name)
  }

  # Center each sparkline vertically in its row using a shared slope scale
  # (the largest within-group range across all groups), so every trajectory
  # shows its shape clearly while slopes stay directly comparable across rows.
  row_spans <- tapply(
    sub_df$.y,
    sub_df$.group,
    function(v) diff(range(v, na.rm = TRUE))
  )
  max_span <- max(c(row_spans, 0), na.rm = TRUE)
  if (!is.finite(max_span) || max_span == 0) {
    max_span <- 1
  }
  row_mids <- tapply(
    sub_df$.y,
    sub_df$.group,
    function(v) mean(range(v, na.rm = TRUE))
  )
  sub_df$.spark_y <- sub_df$.row_in_facet +
    0.72 * (sub_df$.y - unname(row_mids[sub_df$.group])) / max_span
  sub_ends <- sub_df[!is.na(sub_df$.y), , drop = FALSE]
  sub_ends <- sub_ends[
    !duplicated(sub_ends$.group, fromLast = TRUE),
    ,
    drop = FALSE
  ]

  # Subtle Island Health shape reference centered in each row on the same scale.
  ih_level <- styles$level[
    !is.na(styles$official) & styles$official == "Island Health"
  ]
  ih_ref <- df[df$.group %in% ih_level, , drop = FALSE]
  ih_spark <- NULL
  if (any(!is.na(ih_ref$.y))) {
    ih_mid <- mean(range(ih_ref$.y, na.rm = TRUE))
    row_info <- unique(sub_df[
      c(".group", ".name", ".row_in_facet", if (by_hsda) ".hsda")
    ])
    ih_spark <- do.call(
      rbind,
      lapply(seq_len(nrow(row_info)), function(i) {
        out <- ih_ref[c(".xpos", ".y")]
        out$.group <- row_info$.group[i]
        out$.name <- row_info$.name[i]
        out$.spark_y <- row_info$.row_in_facet[i] +
          0.72 * (out$.y - ih_mid) / max_span
        if (by_hsda) {
          out$.hsda <- row_info$.hsda[i]
        }
        out
      })
    )
  }

  # Titles name the periods drawn below them.
  drawn <- valid[valid$.group %in% c(subjects, ih_level), , drop = FALSE]
  start_lbl <- .islh_period_text(drawn$.x[1])
  last_drawn_lbl <- .islh_period_text(drawn$.x[nrow(drawn)])
  end_lbl <- .islh_period_text(
    last$.x[match(end_position, last$.xpos)]
  )

  # Left panel: centered sparklines aligned with each row's discrete name.
  if (by_hsda) {
    left_plot <- ggplot2::ggplot(
      sub_df,
      ggplot2::aes(x = .data$.xpos, y = .data$.name)
    ) +
      ggplot2::geom_blank()
  } else {
    left_plot <- ggplot2::ggplot(
      sub_df,
      ggplot2::aes(x = .data$.xpos, y = .data$.spark_y, group = .data$.group)
    )
  }
  if (!is.null(ih_spark)) {
    left_plot <- left_plot +
      ggplot2::geom_line(
        data = ih_spark,
        ggplot2::aes(
          x = .data$.xpos,
          y = .data$.spark_y,
          group = .data$.group
        ),
        colour = islh_hex("grey", 80),
        linewidth = 0.5,
        na.rm = TRUE
      )
  }
  left_plot <- left_plot +
    ggplot2::geom_line(
      ggplot2::aes(
        x = .data$.xpos,
        y = .data$.spark_y,
        group = .data$.group,
        colour = I(.data$.colour)
      ),
      linewidth = 1.0,
      na.rm = TRUE
    ) +
    ggplot2::geom_point(
      data = sub_ends,
      ggplot2::aes(
        x = .data$.xpos,
        y = .data$.spark_y,
        colour = I(.data$.colour)
      ),
      size = 1.8
    ) +
    .islh_isolated_layer(
      sub_df,
      ".group",
      ggplot2::aes(
        x = .data$.xpos,
        y = .data$.spark_y,
        colour = I(.data$.colour)
      ),
      size = 1.2
    ) +
    axis$scale +
    (if (!by_hsda) {
      ggplot2::scale_y_continuous(
        breaks = seq_along(row_levels),
        labels = row_levels,
        expand = ggplot2::expansion(add = c(0.6, 0.6))
      )
    }) +
    (if (by_hsda) {
      ggplot2::facet_grid(
        rows = ggplot2::vars(.data$.hsda),
        scales = "free_y",
        space = "free_y",
        switch = "y"
      )
    }) +
    ggplot2::labs(
      title = paste0(start_lbl, "\u2013", last_drawn_lbl, " trend"),
      x = NULL,
      y = NULL
    ) +
    theme_islh(base_size = base_size, grid = "none") +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        size = ggplot2::rel(0.92),
        face = "bold",
        colour = islh_hex("grey", 25),
        margin = ggplot2::margin(b = 4)
      ),
      axis.line.y = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(margin = ggplot2::margin(t = 4)),
      plot.margin = ggplot2::margin(4, 14, 4, 6)
    )
  if (by_hsda) {
    left_plot <- left_plot +
      ggplot2::theme(
        strip.placement = "outside",
        strip.text.y.left = ggplot2::element_text(
          angle = 0,
          hjust = 0,
          vjust = 0.5,
          face = "bold",
          size = ggplot2::rel(0.88),
          colour = islh_hex("blue", 20),
          margin = ggplot2::margin(r = 6)
        ),
        panel.spacing.y = grid::unit(8, "pt")
      )
  }

  # Right panel: latest value dot (+ optional 95% CI whisker) & comparators.
  comp_rows <- last[last$.group %in% comparator_levels, , drop = FALSE]
  comp_rows$.colour <- styles$colour[match(comp_rows$.group, styles$level)]
  comp_rows$.linetype <- styles$linetype[match(comp_rows$.group, styles$level)]

  right_vals <- c(
    sub_last$.y,
    if (band) c(sub_last$.lower, sub_last$.upper),
    comp_rows$.y,
    target$finite
  )
  use_zero <- .islh_resolve_zero(zero, right_vals, call = call)
  if (use_zero) {
    right_vals <- c(right_vals, 0)
  }
  r_span <- diff(range(right_vals, na.rm = TRUE))
  if (!is.finite(r_span) || r_span == 0) {
    r_span <- max(abs(right_vals), 1, na.rm = TRUE)
  }
  reach <- if (band) {
    pmax(sub_last$.y, sub_last$.upper, na.rm = TRUE)
  } else {
    sub_last$.y
  }
  sub_last$.label_at <- reach + 0.025 * r_span
  label_pt <- base_size * 0.85
  label_width <- .islh_text_width_pt(sub_last$.label, label_pt)

  right_plot <- ggplot2::ggplot(sub_last, ggplot2::aes(y = .data$.name)) +
    .islh_target_layers(target, axis = "x")
  if (nrow(comp_rows) > 0L) {
    right_plot <- right_plot +
      ggplot2::geom_vline(
        data = comp_rows,
        ggplot2::aes(
          xintercept = .data$.y,
          colour = I(.data$.colour),
          linetype = I(.data$.linetype)
        ),
        linewidth = 0.65
      )
  }
  if (band) {
    right_plot <- right_plot +
      ggplot2::geom_segment(
        ggplot2::aes(
          x = .data$.lower,
          xend = .data$.upper,
          yend = .data$.name,
          colour = I(.data$.colour)
        ),
        linewidth = 1.0,
        alpha = 0.5,
        na.rm = TRUE
      )
  }
  right_plot <- right_plot +
    ggplot2::geom_point(
      ggplot2::aes(x = .data$.y, colour = I(.data$.colour)),
      size = 3.2
    ) +
    .islh_geom_label_halo(
      ggplot2::aes(x = .data$.label_at, label = .data$.label),
      hjust = 0,
      size = label_pt / ggplot2::.pt,
      fontface = "bold",
      colour = islh_hex("grey", 15),
      family = .islh_font()
    ) +
    ggplot2::scale_x_continuous(
      labels = fmt$axis,
      guide = ggplot2::guide_axis(check.overlap = TRUE),
      breaks = if (format == "count") {
        .islh_count_breaks(n = 4L)
      } else {
        scales::breaks_extended(n = 4L)
      },
      expand = if (use_zero) {
        ggplot2::expansion(mult = c(0, 0.06))
      } else {
        ggplot2::expansion(mult = c(0.06, 0.06))
      }
    ) +
    (if (use_zero) ggplot2::expand_limits(x = 0)) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(
      title = paste0(
        end_lbl,
        if (!is.null(labels$y)) paste0(" (", labels$y, ")") else ""
      ),
      x = NULL,
      y = NULL
    ) +
    theme_islh(base_size = base_size, grid = "x") +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        size = ggplot2::rel(0.92),
        face = "bold",
        colour = islh_hex("grey", 25),
        margin = ggplot2::margin(b = 4)
      ),
      axis.line.x = ggplot2::element_line(
        colour = islh_hex("grey", 50),
        linewidth = 0.4
      ),
      axis.ticks.x = ggplot2::element_line(
        colour = islh_hex("grey", 50),
        linewidth = 0.4
      ),
      axis.text.x = ggplot2::element_text(margin = ggplot2::margin(t = 4)),
      axis.text.y = ggplot2::element_blank(),
      axis.line.y = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(4, label_width + 14, 4, 8)
    )
  if (by_hsda) {
    right_plot <- right_plot +
      ggplot2::facet_grid(
        rows = ggplot2::vars(.data$.hsda),
        scales = "free_y",
        space = "free_y",
        switch = "y"
      ) +
      ggplot2::theme(
        strip.placement = "outside",
        strip.text.y.left = ggplot2::element_blank(),
        panel.spacing.y = grid::unit(8, "pt")
      )
  }

  comp_note <- .islh_comparator_note(
    last,
    styles,
    comparator_levels,
    fmt,
    area_names
  )
  comp_note <- .islh_wrap_note(.islh_add_target_note(comp_note, target))
  subtitle <- labels$subtitle
  if (is.null(subtitle) && nzchar(comp_note)) {
    subtitle <- comp_note
  }
  caption <- labels$caption
  if (!is.null(labels$subtitle) && nzchar(comp_note)) {
    caption <- if (is.null(caption)) {
      comp_note
    } else {
      paste(comp_note, caption, sep = "\n")
    }
  }

  patchwork::wrap_plots(left_plot, right_plot, widths = c(0.42, 0.58)) +
    patchwork::plot_annotation(
      title = labels$title,
      subtitle = subtitle,
      caption = caption,
      theme = theme_islh(base_size = base_size)
    )
}

# Rows of the small multiples grid, about twice as many columns as rows.
.islh_small_multiples_rows <- function(n) {
  if (n <= 3L) 1L else ceiling(sqrt(n / 2))
}

# 3. Clean Small Multiples (redesigned, two-line strip headers) ---------------

.islh_trend_small_multiples <- function(
  df,
  styles,
  fmt,
  format,
  band,
  context,
  group_by,
  area_names,
  sort,
  zero,
  target = NULL,
  labels,
  base_size,
  call = rlang::caller_env()
) {
  parts <- .islh_small_multiples_parts(
    df,
    styles,
    fmt,
    sort = sort,
    group_by = group_by,
    area_names = area_names,
    call = call
  )
  subjects <- parts$subjects

  n <- length(subjects)
  n_cols <- ceiling(n / .islh_small_multiples_rows(n))

  y_vals <- c(df$.y, if (band) c(df$.lower, df$.upper), target$finite)
  use_zero <- .islh_resolve_zero(zero, y_vals, call = call)

  key <- .islh_small_multiples_key(
    styles,
    parts$comparator_levels,
    df$.group,
    parts$latest,
    fmt,
    context = context,
    area_names = area_names
  )
  if (!is.null(target)) {
    key <- .islh_add_target_note(key, target, sep = " ")
    key <- paste0(key, ".")
  }
  key <- .islh_wrap_note(key, width = 76L)
  caption <- if (is.null(labels$caption)) {
    key
  } else {
    paste(key, labels$caption, sep = "\n")
  }

  .islh_small_multiples_plot(
    parts,
    panels = subjects,
    n_cols = n_cols,
    styles = styles,
    fmt = fmt,
    format = format,
    band = band,
    context = context,
    zero = use_zero,
    target = target,
    base_size = base_size,
    width = 460
  ) +
    ggplot2::labs(
      title = labels$title,
      subtitle = labels$subtitle,
      caption = caption,
      x = labels$x,
      y = labels$y
    )
}

# 4. 3-Panel HSDA Spotlight ---------------------------------------------------

.islh_trend_hsda_spotlight <- function(
  df,
  styles,
  fmt,
  format,
  highlight,
  area_names,
  zero,
  target = NULL,
  labels,
  base_size,
  call = rlang::caller_env()
) {
  subjects <- styles$level[styles$role != "comparator"]
  comparator_levels <- styles$level[styles$role == "comparator"]
  lha <- islh_areas("lha")
  hsda_levels <- islh_areas("hsda")$name
  official <- styles$official[match(subjects, styles$level)]
  subject_hsda <- lha$hsda[match(official, lha$name)]
  present_hsda <- hsda_levels[hsda_levels %in% subject_hsda]
  hsda_short_levels <- unname(suppressWarnings(
    islh_area_name(present_hsda, "short")
  ))
  hsda_map <- stats::setNames(
    unname(suppressWarnings(islh_area_name(subject_hsda, "short"))),
    subjects
  )
  hsda_cols <- .islh_hsda_focus_colours()

  axis <- .islh_trend_x(df$.x, n_breaks = 3L, call = call)
  df$.xpos <- axis$position
  df <- df[order(df$.xpos), , drop = FALSE]
  valid <- df[!is.na(df$.y), , drop = FALSE]
  latest <- valid[!duplicated(valid$.group, fromLast = TRUE), , drop = FALSE]

  sub_df <- df[df$.group %in% subjects, , drop = FALSE]
  sub_df$.panel <- factor(hsda_map[sub_df$.group], levels = hsda_short_levels)

  # Choose which areas to spotlight in each HSDA panel.
  hi_groups <- character()
  hi_colours <- character()
  if (length(highlight) == 1L && identical(highlight, "extremes")) {
    for (h in present_hsda) {
      h_short <- unname(suppressWarnings(islh_area_name(h, "short")))
      in_h <- subjects[subject_hsda == h]
      vals <- latest$.y[match(in_h, latest$.group)]
      ok <- !is.na(vals)
      if (!any(ok)) {
        next
      }
      in_h <- in_h[ok]
      vals <- vals[ok]
      top_g <- in_h[which.max(vals)]
      bot_g <- in_h[which.min(vals)]
      hi_groups <- c(hi_groups, top_g)
      hi_colours <- c(hi_colours, stats::setNames(unname(hsda_cols[h]), top_g))
      if (!identical(bot_g, top_g)) {
        hi_groups <- c(hi_groups, bot_g)
        hi_colours <- c(
          hi_colours,
          stats::setNames(unname(hsda_cols[h]), bot_g)
        )
      }
    }
  } else if (!(length(highlight) == 1L && identical(highlight, "none"))) {
    lookup <- .islh_area_lookup()
    key <- function(x) tolower(trimws(as.character(x)))
    hi_keys <- key(highlight)
    hi_official <- unname(lookup[hi_keys])
    sub_keys <- key(subjects)
    hit <- (!is.na(hi_official) & hi_official %in% official) |
      hi_keys %in% sub_keys
    if (any(!hit)) {
      unmatched <- highlight[!hit]
      .islh_warn(c(
        "Some {.arg highlight} names did not match any area in {.arg data}:
         {.val {unmatched}}.",
        i = "Check spelling or use {.code highlight = \"extremes\"}."
      ))
    }
    matched <- subjects[
      (!is.na(official) & official %in% hi_official[!is.na(hi_official)]) |
        sub_keys %in% hi_keys
    ]
    focus_cols <- .islh_subject_focus_colours(styles)
    hi_groups <- matched
    hi_colours <- focus_cols[matched]
  }

  peers <- sub_df[!sub_df$.group %in% hi_groups, , drop = FALSE]
  spot <- sub_df[sub_df$.group %in% hi_groups, , drop = FALSE]
  spot$.colour <- unname(hi_colours[spot$.group])

  comps <- df[df$.group %in% comparator_levels, , drop = FALSE]
  if (nrow(comps) > 0L) {
    comps <- do.call(
      rbind,
      lapply(hsda_short_levels, function(p) {
        out <- comps
        out$.panel <- factor(p, levels = hsda_short_levels)
        out
      })
    )
    comps$.colour <- styles$colour[match(comps$.group, styles$level)]
    comps$.linetype <- styles$linetype[match(comps$.group, styles$level)]
  }

  ends <- latest[latest$.group %in% hi_groups, , drop = FALSE]
  if (nrow(ends) > 0L) {
    ends$.panel <- factor(hsda_map[ends$.group], levels = hsda_short_levels)
    ends$.colour <- unname(hi_colours[ends$.group])
    disp <- .islh_display_name(ends$.group, area_names, styles)
    ends$.label <- paste0(disp, ": ", fmt$label(ends$.y))
  }

  y_values <- c(df$.y, target$finite)
  use_zero <- .islh_resolve_zero(zero, y_values, call = call)
  y_values <- c(y_values, if (use_zero) 0)
  y_span <- diff(range(y_values, na.rm = TRUE))
  if (!is.finite(y_span) || y_span == 0) {
    y_span <- max(abs(y_values), 1, na.rm = TRUE)
  }
  label_pt <- base_size * 0.72
  if (nrow(ends) > 0L) {
    # Place each spotlight label directly above the top line or below the
    # bottom line inside the panel right-aligned at the last x, so panels stay
    # wide and labels never clip into neighbouring panels.
    ends$.label_y <- ends$.y
    ends$.vjust <- 0.5
    for (p in unique(ends$.panel)) {
      at <- which(ends$.panel == p)
      if (length(at) == 2L) {
        hi_i <- at[which.max(ends$.y[at])]
        lo_i <- at[which.min(ends$.y[at])]
        ends$.label_y[hi_i] <- ends$.y[hi_i] + 0.04 * y_span
        ends$.vjust[hi_i] <- 0
        ends$.label_y[lo_i] <- ends$.y[lo_i] - 0.04 * y_span
        ends$.vjust[lo_i] <- 1
      } else if (length(at) == 1L) {
        ends$.label_y[at] <- ends$.y[at] + 0.04 * y_span
        ends$.vjust[at] <- 0
      } else {
        gap <- label_pt * 1.4 / 190 * y_span * 1.1
        ends$.label_y[at] <- .islh_spread_labels(ends$.y[at], gap)
      }
    }
  }

  comp_note <- .islh_comparator_note(
    latest,
    styles,
    comparator_levels,
    fmt,
    area_names
  )
  note <- .islh_wrap_note(paste(
    c(
      "Light grey: other areas in each HSDA",
      if (nzchar(comp_note)) comp_note,
      target$note
    ),
    collapse = " \u00b7 "
  ))
  caption <- if (is.null(labels$caption)) {
    note
  } else {
    paste(note, labels$caption, sep = "\n")
  }

  plot <- ggplot2::ggplot(
    mapping = ggplot2::aes(x = .data$.xpos, y = .data$.y, group = .data$.group)
  ) +
    .islh_target_layers(target) +
    ggplot2::geom_line(
      data = peers,
      colour = islh_hex("grey", 85),
      linewidth = 0.55,
      na.rm = TRUE
    )
  if (nrow(comps) > 0L) {
    plot <- plot +
      ggplot2::geom_line(
        data = comps,
        ggplot2::aes(colour = I(.data$.colour), linetype = I(.data$.linetype)),
        linewidth = 0.65,
        na.rm = TRUE
      )
  }
  if (nrow(spot) > 0L) {
    plot <- plot +
      ggplot2::geom_line(
        data = spot,
        ggplot2::aes(colour = I(.data$.colour)),
        linewidth = 1.25,
        na.rm = TRUE
      )
  }
  if (nrow(ends) > 0L) {
    plot <- plot +
      ggplot2::geom_point(
        data = ends,
        ggplot2::aes(colour = I(.data$.colour)),
        size = 2.4
      ) +
      .islh_geom_label_halo(
        data = ends,
        ggplot2::aes(
          x = .data$.xpos,
          y = .data$.label_y,
          label = .data$.label,
          vjust = .data$.vjust,
          colour = I(.data$.colour)
        ),
        hjust = 1,
        alpha = 0.85,
        padding = 0.12,
        lineheight = 0.92,
        size = label_pt / ggplot2::.pt,
        fontface = "bold",
        family = .islh_font()
      )
  }
  peers$.colour <- rep(islh_hex("grey", 85), nrow(peers))
  isolated <- lapply(list(peers, comps, spot), function(part) {
    .islh_isolated_layer(
      part,
      c(".panel", ".group"),
      ggplot2::aes(colour = I(.data$.colour))
    )
  })
  plot +
    isolated +
    ggplot2::facet_wrap(
      ggplot2::vars(.data$.panel),
      ncol = length(hsda_short_levels)
    ) +
    axis$scale +
    .islh_value_scale(fmt, format, use_zero, n_breaks = 4L) +
    (if (use_zero) ggplot2::expand_limits(y = 0)) +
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
      axis.text.x = ggplot2::element_text(size = ggplot2::rel(0.82)),
      panel.spacing.x = grid::unit(max(24, round(base_size * 1.9)), "pt"),
      plot.margin = ggplot2::margin(
        t = 8,
        r = max(14, round(base_size * 0.9)),
        b = 8,
        l = 8
      ),
      strip.text = ggplot2::element_text(
        size = ggplot2::rel(1.0),
        face = "bold",
        colour = islh_hex("blue", 20),
        margin = ggplot2::margin(b = 8)
      )
    )
}

# 5. Tinted HSDA rows (patchwork, explicit layout = "hsda") ------------------

.islh_trend_hsda_rows <- function(
  df,
  styles,
  fmt,
  format,
  band,
  context,
  area_names,
  sort,
  zero,
  target = NULL,
  labels,
  base_size,
  call = rlang::caller_env()
) {
  .islh_require("patchwork", "the HSDA layout of islh_trend_plot()", call)
  parts <- .islh_small_multiples_parts(
    df,
    styles,
    fmt,
    sort = sort,
    group_by = "hsda",
    area_names = area_names,
    call = call
  )
  lha <- islh_areas("lha")
  hsda <- islh_areas("hsda")
  official <- styles$official[match(parts$subjects, styles$level)]
  subject_hsda <- lha$hsda[match(official, lha$name)]
  rows <- hsda$name[hsda$name %in% subject_hsda]

  y_values <- c(df$.y, if (band) c(df$.lower, df$.upper), target$finite)
  use_zero <- .islh_resolve_zero(zero, y_values, call = call)
  if (use_zero) {
    y_values <- c(y_values, 0)
  }
  limits <- range(y_values, na.rm = TRUE)

  families <- c(
    "South Vancouver Island" = "blue",
    "Central Vancouver Island" = "fern",
    "North Vancouver Island" = "thistle"
  )
  row_panels <- lapply(rows, function(row) parts$subjects[subject_hsda == row])
  width <- 460
  strip_rel <- min(vapply(
    row_panels,
    function(panels) {
      .islh_strip_size(
        parts$display[panels],
        length(panels),
        base_size,
        width,
        0.58
      )
    },
    numeric(1)
  ))
  row_plots <- lapply(seq_along(rows), function(i) {
    row <- rows[i]
    panels <- row_panels[[i]]
    family <- families[[row]]
    last_row <- i == length(rows)
    plot <- .islh_small_multiples_plot(
      parts,
      panels = panels,
      n_cols = length(panels),
      styles = styles,
      fmt = fmt,
      format = format,
      band = band,
      context = context,
      zero = use_zero,
      target = target,
      base_size = base_size,
      limits = limits,
      strip_rel = strip_rel,
      width = width,
      value_in_strip = FALSE
    ) +
      ggplot2::labs(
        x = if (last_row) labels$x else NULL,
        y = sub(" ", "\n", islh_area_name(row, "short"))
      ) +
      ggplot2::theme(
        axis.title.y = ggplot2::element_text(
          size = ggplot2::rel(0.92),
          face = "bold",
          colour = islh_hex(family, 30),
          angle = 0,
          vjust = 0.5,
          hjust = 0,
          lineheight = 0.95,
          margin = ggplot2::margin(r = 6)
        ),
        plot.background = ggplot2::element_rect(
          fill = islh_hex(family, 96),
          colour = NA
        ),
        plot.margin = ggplot2::margin(3, 36, 3, 4)
      )
    if (!last_row) {
      plot <- plot +
        ggplot2::theme(
          axis.text.x = ggplot2::element_blank(),
          axis.title.x = ggplot2::element_blank()
        )
    }
    plot
  })

  key <- .islh_trend_key(
    parts,
    styles,
    fmt,
    base_size,
    context = context,
    rows = rows
  )
  key_height <- grid::unit(base_size * 1.4, "pt")
  layout <- patchwork::wrap_plots(
    c(list(patchwork::wrap_elements(full = key)), row_plots),
    ncol = 1,
    heights = grid::unit.c(
      key_height,
      grid::unit(rep(1, length(row_plots)), "null")
    )
  )
  subtitle <- c(labels$subtitle, labels$y)
  if (length(subtitle) == 2L) {
    subtitle <- paste0(sub("[.]\\s*$", "", subtitle[1]), ". ", subtitle[2])
  }
  layout +
    patchwork::plot_annotation(
      title = labels$title,
      subtitle = if (length(subtitle) > 0L) subtitle,
      caption = if (is.null(target)) {
        labels$caption
      } else {
        paste(c(target$note, labels$caption), collapse = "\n")
      },
      theme = theme_islh(base_size = base_size) +
        ggplot2::theme(
          plot.subtitle = ggplot2::element_text(margin = ggplot2::margin(b = 4))
        )
    )
}

# Shared small-multiples builders ---------------------------------------------

.islh_small_multiples_parts <- function(
  df,
  styles,
  fmt,
  sort,
  group_by = "none",
  area_names = "short",
  call = rlang::caller_env()
) {
  subjects <- styles$level[styles$role != "comparator"]
  comparator_levels <- styles$level[styles$role == "comparator"]
  lha_names <- islh_areas("lha")$name
  all_lha <- length(subjects) > 0L &&
    all(styles$official[styles$role != "comparator"] %in% lha_names)

  axis <- .islh_trend_x(df$.x, n_breaks = 2L, call = call)
  df$.xpos <- axis$position
  df <- df[order(df$.xpos), , drop = FALSE]
  latest <- df[!is.na(df$.y), , drop = FALSE]
  latest <- latest[!duplicated(latest$.group, fromLast = TRUE), , drop = FALSE]

  by_hsda <- .islh_use_hsda_groups(group_by, styles, all_lha)
  ordered <- .islh_order_subjects(subjects, latest, styles, sort, by_hsda)
  subjects <- ordered$subjects

  copy_into_panels <- function(rows, panels) {
    n <- nrow(rows)
    out <- rows[rep(seq_len(n), times = length(panels)), , drop = FALSE]
    out$.panel <- rep(as.character(panels), each = n)
    rownames(out) <- NULL
    out
  }

  focus <- df[df$.group %in% subjects, , drop = FALSE]
  focus$.panel <- focus$.group
  focus_cols <- .islh_subject_focus_colours(styles)
  focus$.focus_colour <- unname(focus_cols[focus$.group])

  context_lines <- copy_into_panels(
    df[df$.group %in% subjects, , drop = FALSE],
    subjects
  )
  context_lines <- context_lines[
    context_lines$.group != context_lines$.panel,
    ,
    drop = FALSE
  ]

  # Single min-max envelope across all subject groups at each x.
  sub_valid <- df[df$.group %in% subjects & !is.na(df$.y), , drop = FALSE]
  xs <- sort(unique(sub_valid$.xpos))
  env_base <- data.frame(
    .xpos = xs,
    .ymin = vapply(
      xs,
      function(x0) min(sub_valid$.y[sub_valid$.xpos == x0]),
      numeric(1)
    ),
    .ymax = vapply(
      xs,
      function(x0) max(sub_valid$.y[sub_valid$.xpos == x0]),
      numeric(1)
    )
  )
  range_band <- copy_into_panels(env_base, subjects)

  comps <- copy_into_panels(
    df[df$.group %in% comparator_levels, , drop = FALSE],
    subjects
  )
  comps$.linetype <- styles$linetype[match(comps$.group, styles$level)]
  ends <- latest[latest$.group %in% subjects, , drop = FALSE]
  ends$.panel <- ends$.group
  ends$.label <- fmt$label(ends$.y)
  ends$.stale <- .islh_stale_period(ends, .islh_end_position(latest, styles))
  ends$.focus_colour <- unname(focus_cols[ends$.group])

  display <- stats::setNames(
    .islh_display_name(subjects, area_names, styles),
    subjects
  )

  x_span <- diff(range(df$.xpos))
  list(
    subjects = subjects,
    display = display,
    comparator_levels = comparator_levels,
    focus = focus,
    context = context_lines,
    range_band = range_band,
    comps = comps,
    ends = ends,
    latest = latest,
    axis = axis,
    x_span = if (x_span == 0) 1 else x_span
  )
}

.islh_small_multiples_plot <- function(
  parts,
  panels,
  n_cols,
  styles,
  fmt,
  format,
  band,
  context,
  zero,
  base_size,
  target = NULL,
  limits = NULL,
  strip_rel = NULL,
  width = 500,
  value_in_strip = TRUE
) {
  keep <- function(part) {
    part <- part[part$.panel %in% panels, , drop = FALSE]
    part$.panel <- factor(part$.panel, levels = panels)
    part
  }
  focus <- keep(parts$focus)
  context_lines <- keep(parts$context)
  range_band <- keep(parts$range_band)
  comps <- keep(parts$comps)
  ends <- keep(parts$ends)

  panel_names <- unname(parts$display[panels])
  if (is.null(strip_rel)) {
    strip_rel <- .islh_strip_size(panel_names, n_cols, base_size, width)
  }
  wrap_at <- .islh_strip_wrap(panel_names, n_cols, base_size, strip_rel, width)

  # In the standalone grid, put name and latest value on two lines in the strip
  # so they never collide horizontally. In the stacked HSDA rows, keep a
  # compact strip and draw the latest value beside each line end to preserve
  # vertical plot height.
  in_strip <- parts$ends[match(panels, parts$ends$.panel), , drop = FALSE]
  val_map <- stats::setNames(
    ifelse(
      is.na(in_strip$.stale) | !nzchar(in_strip$.stale),
      in_strip$.label,
      paste0(in_strip$.label, " (", in_strip$.stale, ")")
    ),
    panels
  )
  strip_labels <- stats::setNames(
    vapply(
      panels,
      function(p) {
        nm <- paste(
          strwrap(parts$display[[p]], width = wrap_at),
          collapse = "\n"
        )
        if (!value_in_strip) {
          return(nm)
        }
        val <- val_map[[p]]
        if (is.na(val)) nm else paste0(nm, "\n", val)
      },
      character(1)
    ),
    panels
  )

  comp_colours <- stats::setNames(styles$colour, styles$level)
  plot <- ggplot2::ggplot(
    mapping = ggplot2::aes(x = .data$.xpos, y = .data$.y, group = .data$.group)
  )
  if (context == "range" && nrow(range_band) > 0L) {
    plot <- plot +
      ggplot2::geom_ribbon(
        data = range_band,
        ggplot2::aes(
          x = .data$.xpos,
          ymin = .data$.ymin,
          ymax = .data$.ymax
        ),
        fill = islh_hex("grey", 93),
        colour = NA,
        inherit.aes = FALSE
      )
  } else if (context == "lines" && nrow(context_lines) > 0L) {
    plot <- plot +
      ggplot2::geom_line(
        data = context_lines,
        colour = islh_hex("grey", 85),
        linewidth = 0.4,
        na.rm = TRUE
      )
  }
  # Over the grey range band, which would hide it, and under the lines.
  plot <- plot + .islh_target_layers(target)
  if (band) {
    plot <- plot +
      ggplot2::geom_ribbon(
        data = focus,
        ggplot2::aes(
          ymin = .data$.lower,
          ymax = .data$.upper,
          fill = I(.data$.focus_colour)
        ),
        alpha = 0.16,
        colour = NA
      )
  }
  if (nrow(comps) > 0L) {
    plot <- plot +
      ggplot2::geom_line(
        data = comps,
        ggplot2::aes(colour = .data$.group, linetype = .data$.linetype),
        linewidth = 0.55,
        na.rm = TRUE
      )
  }
  plot <- plot +
    ggplot2::geom_line(
      data = focus,
      ggplot2::aes(colour = I(.data$.focus_colour)),
      linewidth = 1.25,
      na.rm = TRUE
    ) +
    ggplot2::geom_point(
      data = ends,
      ggplot2::aes(colour = I(.data$.focus_colour)),
      size = 2.0
    )
  if (!value_in_strip && nrow(ends) > 0L) {
    ends$.label_x <- ends$.xpos + 0.04 * parts$x_span
    plot <- plot +
      ggplot2::geom_text(
        data = ends,
        ggplot2::aes(
          x = .data$.label_x,
          y = .data$.y,
          label = .data$.label,
          colour = I(.data$.focus_colour)
        ),
        hjust = 0,
        size = base_size * 0.72 / ggplot2::.pt,
        fontface = "bold",
        family = .islh_font()
      )
  }
  plot +
    .islh_isolated_layer(
      comps,
      c(".panel", ".group"),
      ggplot2::aes(colour = .data$.group),
      size = 1.1
    ) +
    .islh_isolated_layer(
      focus,
      c(".panel", ".group"),
      ggplot2::aes(colour = I(.data$.focus_colour))
    ) +
    ggplot2::facet_wrap(
      ggplot2::vars(.data$.panel),
      ncol = n_cols,
      labeller = ggplot2::as_labeller(strip_labels)
    ) +
    ggplot2::scale_colour_manual(values = comp_colours, guide = "none") +
    ggplot2::scale_linetype_identity(guide = "none") +
    parts$axis$scale +
    .islh_value_scale(fmt, format, zero, n_breaks = 3L, limits = limits) +
    (if (zero) ggplot2::expand_limits(y = 0)) +
    ggplot2::coord_cartesian(clip = "off") +
    theme_islh(base_size = base_size) +
    ggplot2::theme(
      legend.position = "none",
      plot.subtitle = ggplot2::element_text(margin = ggplot2::margin(b = 10)),
      axis.text.x = ggplot2::element_text(size = ggplot2::rel(0.74)),
      axis.text.y = ggplot2::element_text(size = ggplot2::rel(0.76)),
      strip.text = ggplot2::element_text(
        size = ggplot2::rel(strip_rel),
        lineheight = 1.0,
        colour = islh_hex("grey", 15),
        margin = ggplot2::margin(t = 1, b = if (value_in_strip) 3 else 2)
      ),
      strip.clip = "off",
      panel.spacing.x = grid::unit(if (value_in_strip) 24 else 32, "pt"),
      panel.spacing.y = grid::unit(10, "pt"),
      plot.margin = ggplot2::margin(6, 22, 6, 6)
    )
}

.islh_strip_size <- function(
  panels,
  n_cols,
  base_size,
  width = 500,
  smallest = 0.64
) {
  column_pt <- width / n_cols
  rel <- 0.80
  while (
    rel > smallest + 1e-9 &&
      .islh_text_width_pt(panels, base_size * rel) > column_pt
  ) {
    rel <- rel - 0.05
  }
  rel
}

.islh_strip_wrap <- function(panels, n_cols, base_size, rel, width = 500) {
  column_pt <- width / n_cols
  widest <- .islh_text_width_pt(panels, base_size * rel)
  longest <- max(nchar(panels))
  if (widest > column_pt) {
    max(10L, floor(longest * column_pt / widest))
  } else {
    longest
  }
}

.islh_trend_key <- function(
  parts,
  styles,
  fmt,
  base_size,
  context = "range",
  rows = NULL
) {
  areas <- all(styles$role[styles$role != "comparator"] == "area")
  hsda_cols <- .islh_hsda_focus_colours()
  if (!is.null(rows) && length(rows) >= 2L && all(rows %in% names(hsda_cols))) {
    short_rows <- sub(" Island$", "", unname(suppressWarnings(
      islh_area_name(rows, "short")
    )))
    entries <- data.frame(
      key = short_rows,
      colour = unname(hsda_cols[rows]),
      linetype = rep("solid", length(rows)),
      linewidth = rep(1.25, length(rows)),
      stringsAsFactors = FALSE
    )
  } else {
    one_col <- if (!is.null(rows) && length(rows) == 1L &&
        rows %in% names(hsda_cols)) {
      unname(hsda_cols[rows])
    } else {
      islh_hex("blue", 45)
    }
    entries <- data.frame(
      key = if (areas) "This area" else "This group",
      colour = one_col,
      linetype = "solid",
      linewidth = 1.25,
      stringsAsFactors = FALSE
    )
  }
  end_position <- .islh_end_position(parts$latest, styles)
  for (level in parts$comparator_levels) {
    row <- parts$latest[parts$latest$.group == level, , drop = FALSE]
    if (nrow(row) == 0L) {
      next
    }
    period <- .islh_stale_period(row, end_position)
    entries <- rbind(
      entries,
      data.frame(
        key = paste0(
          suppressWarnings(islh_area_name(level, "short")),
          " (",
          fmt$label(row$.y),
          if (nzchar(period)) ", ",
          period,
          ")"
        ),
        colour = styles$colour[styles$level == level],
        linetype = styles$linetype[styles$level == level],
        linewidth = 0.6,
        stringsAsFactors = FALSE
      )
    )
  }
  if (context == "lines") {
    entries <- rbind(
      entries,
      data.frame(
        key = if (areas) "Other areas" else "Other groups",
        colour = islh_hex("grey", 85),
        linetype = "solid",
        linewidth = 0.6,
        stringsAsFactors = FALSE
      )
    )
  } else if (context == "range") {
    entries <- rbind(
      entries,
      data.frame(
        key = if (areas) "All-area range" else "All-group range",
        colour = islh_hex("grey", 85),
        linetype = "solid",
        linewidth = 3.0,
        stringsAsFactors = FALSE
      )
    )
  }
  entries$key <- factor(entries$key, levels = entries$key)
  lines <- data.frame(
    key = rep(entries$key, each = 2),
    x = rep(c(0, 1), nrow(entries)),
    y = 0
  )
  values <- function(col) stats::setNames(entries[[col]], entries$key)
  ggplot2::ggplot(
    lines,
    ggplot2::aes(
      x = .data$x,
      y = .data$y,
      colour = .data$key,
      linetype = .data$key,
      linewidth = .data$key
    )
  ) +
    ggplot2::geom_line() +
    ggplot2::scale_colour_manual(values = values("colour"), name = NULL) +
    ggplot2::scale_linetype_manual(values = values("linetype"), name = NULL) +
    ggplot2::scale_linewidth_manual(values = values("linewidth"), name = NULL) +
    ggplot2::guides(
      colour = ggplot2::guide_legend(nrow = 1),
      linetype = ggplot2::guide_legend(nrow = 1),
      linewidth = ggplot2::guide_legend(nrow = 1)
    ) +
    ggplot2::coord_cartesian(xlim = c(10, 11), ylim = c(10, 11)) +
    ggplot2::theme_void(base_size = base_size, base_family = .islh_font()) +
    ggplot2::theme(
      legend.position = "inside",
      legend.position.inside = c(0, 0.5),
      legend.justification = c(0, 0.5),
      legend.direction = "horizontal",
      legend.text = ggplot2::element_text(
        size = ggplot2::rel(0.84),
        colour = islh_hex("grey", 15)
      ),
      legend.key.width = grid::unit(1.2, "lines"),
      legend.key.spacing.x = grid::unit(base_size * 0.45, "pt"),
      legend.margin = ggplot2::margin(0, 0, 2, 0),
      plot.margin = ggplot2::margin(0, 0, 2, 0)
    )
}

.islh_small_multiples_key <- function(
  styles,
  comparator_levels,
  present,
  latest,
  fmt,
  context = "range",
  area_names = "short"
) {
  subjects <- styles$role != "comparator"
  areas <- all(styles$role[subjects] == "area")
  parts <- character()
  if (context == "range") {
    parts <- c(
      parts,
      paste0(
        "Shaded band: range across all ",
        if (areas) "areas" else "groups",
        "."
      )
    )
  } else if (context == "lines") {
    parts <- c(
      parts,
      paste0(
        "Grey lines: the other ",
        if (areas) "areas" else "groups",
        "."
      )
    )
  }
  shown <- intersect(comparator_levels, unique(present))
  comp_note <- .islh_comparator_note(latest, styles, shown, fmt, area_names)
  if (nzchar(comp_note)) {
    parts <- c(parts, paste0(comp_note, "."))
  }
  paste(parts, collapse = " ")
}
