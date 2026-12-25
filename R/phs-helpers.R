# Shared parts of the slide figures: islh_trend_plot(), islh_bar_compare(),
# islh_age_sex_bars(), islh_season_plot(), islh_share_bars() and
# islh_stack_bars().
#
# Each takes one long table and returns an ordinary ggplot, so people can add
# layers. What they share lives here: how values are formatted, which colour
# each group gets, and where end-of-line labels go.

# Colours for groups that are neither areas nor comparators, such as age
# groups or programmes. Blue 20 and Grey 45 are left out because Island
# Health and British Columbia own them. Lightness steps between Blue 35,
# Thistle 60, Fern 40 and Cedar 60 keep every pair distinct in normal and
# colour-blind vision; each reaches 3:1 against white and 4.5:1 with either
# white or Grey 10 text (end-of-line labels are darkened to 4.5:1 by
# .islh_text_colour()).
.islh_pal_lines <- function() {
  if (is.null(.islh_state$pal_lines)) {
    .islh_state$pal_lines <- c(
      islh_hex("blue", 35),
      islh_hex("thistle", 60),
      islh_hex("fern", 40),
      islh_hex("cedar", 60),
      islh_hex("thistle", 30)
    )
  }
  .islh_state$pal_lines
}

# How values are written. `label` formats a value drawn on the figure, `axis`
# labels the value axis, and `check` stops data that cannot be in that format.
.islh_value_format <- function(format, call = rlang::caller_env()) {
  switch(
    format,
    rate = list(
      label = islh_label_rate,
      axis = scales::label_comma(),
      check = function(x, arg) invisible(x)
    ),
    percent = list(
      label = islh_label_pct,
      axis = .islh_pct_axis,
      check = function(x, arg) {
        if (any(abs(x) > 1.5, na.rm = TRUE)) {
          .islh_abort(
            c(
              "{.code format = \"percent\"} reads {.arg {arg}} as proportions
               from 0 to 1, and some values are above 1.5.",
              i = "If the values are percentages, such as 73.2, divide them
                   by 100 first."
            ),
            call = call
          )
        }
        invisible(x)
      }
    ),
    count = list(
      label = function(x) islh_label_rate(x, digits = 0),
      axis = scales::label_comma(accuracy = 1),
      check = function(x, arg) invisible(x)
    )
  )
}

# One row per group, in level order: what the group is and how it is drawn.
#
# * Comparators named in `comparators` keep their fixed colours, and British
#   Columbia is dashed. A comparator the package does not know, such as
#   "Canada" or "Total", is matched by its name as written and drawn in a
#   dark colour with long dashes, so it reads as a reference line.
# * Island Health areas keep their fixed line colours from islh_areas(), as
#   long as every group is one. A few matches among other names usually mean
#   other geographies, such as regional districts, which share names with local
#   health areas. Colouring only those by HSDA would show a grouping that is
#   not in the data, so then no group is treated as an area.
# * Anything else takes the next colour from .islh_pal_lines(), counted within
#   its panel, so a split figure reuses colours rather than running out.
.islh_group_styles <- function(levels, comparators, panel = NULL) {
  lookup <- .islh_area_lookup()
  key <- function(x) tolower(trimws(as.character(x)))
  official <- unname(lookup[key(levels)])
  comparator_names <- unname(lookup[key(comparators)])
  comparator_names <- comparator_names[!is.na(comparator_names)]
  is_comparator <- (!is.na(official) & official %in% comparator_names) |
    key(levels) %in% key(comparators)

  known <- rbind(
    islh_areas("lha", comparators = TRUE)[c("name", "line_colour")],
    islh_areas("hsda")[c("name", "line_colour")]
  )
  colour <- known$line_colour[match(official, known$name)]
  role <- ifelse(
    is_comparator,
    "comparator",
    ifelse(is.na(colour), "other", "area")
  )
  if (any(role == "other")) {
    fixed <- official %in% .islh_comparator_definition$name
    role[role == "area" & !fixed] <- "other"
  }
  linetype <- ifelse(
    !is.na(official) & official == "British Columbia",
    "22",
    "solid"
  )

  custom <- which(role == "comparator" & is.na(colour))
  if (length(custom) > 0L) {
    spare <- c(
      islh_hex("grey", 25),
      islh_hex("thistle", 25),
      islh_hex("fern", 25)
    )
    colour[custom] <- spare[(seq_along(custom) - 1L) %% length(spare) + 1L]
    linetype[custom] <- "42"
  }

  other <- which(role == "other")
  if (length(other) > 0L) {
    panel_of <- if (is.null(panel)) rep(1L, length(other)) else panel[other]
    position <- stats::ave(seq_along(other), panel_of, FUN = seq_along)
    palette <- .islh_pal_lines()
    colour[other] <- palette[(position - 1L) %% length(palette) + 1L]
  }

  data.frame(
    level = levels,
    official = official,
    role = role,
    colour = colour,
    text_colour = .islh_text_colour(colour),
    linetype = linetype,
    stringsAsFactors = FALSE
  )
}

# Says why no HSDA colours are used when only some groups match an area.
.islh_inform_partial_areas <- function(styles) {
  matched <- styles$level[
    styles$role == "other" &
      !is.na(styles$official) &
      !styles$official %in% .islh_comparator_definition$name
  ]
  if (length(matched) == 0L) {
    return(invisible(FALSE))
  }
  .islh_inform(c(
    "i" = "Only some groups match an Island Health area ({.val {matched}}), so
           HSDA colours are not used.",
    " " = "Name comparison rows in {.arg comparators} to keep them."
  ))
  invisible(TRUE)
}

# A colour dark enough for text on white: the colour itself when it reaches
# 4.5:1, otherwise the same hue mixed towards Grey 10 until it does.
.islh_text_colour <- function(colour) {
  white <- islh_brand("white")
  dark <- grDevices::col2rgb(islh_hex("grey", 10))
  vapply(
    colour,
    function(one) {
      if (.islh_contrast_ratio(one, white) >= 4.5) {
        return(one)
      }
      rgb <- grDevices::col2rgb(one)
      for (share in seq(0.1, 1, by = 0.1)) {
        mixed <- (1 - share) * rgb + share * dark
        hex <- grDevices::rgb(t(mixed), maxColorValue = 255)
        if (.islh_contrast_ratio(hex, white) >= 4.5) {
          return(hex)
        }
      }
      islh_hex("grey", 10)
    },
    character(1),
    USE.NAMES = FALSE
  )
}

# White or Grey 10, whichever contrasts more with each fill, for text drawn
# inside a bar. Keeps the names of `fills`.
.islh_text_on <- function(fills) {
  white <- islh_brand("white")
  dark <- islh_hex("grey", 10)
  text <- ifelse(
    .islh_contrast_ratio(white, fills) >= .islh_contrast_ratio(dark, fills),
    white,
    dark
  )
  stats::setNames(text, names(fills))
}

# Rows with a value but no neighbour to join it to: a value between two
# suppressed ones, or a group's only value. A line needs two points, so these
# would be missing from the figure with nothing to say so.
.islh_isolated_rows <- function(data, by) {
  if (nrow(data) == 0L) {
    return(data)
  }
  ids <- .islh_group_ids(data, by)
  ord <- order(ids, data$.xpos)
  data <- data[ord, , drop = FALSE]
  ids <- ids[ord]
  n <- length(ids)
  has <- !is.na(data$.y)
  same <- ids[-1L] == ids[-n]
  joined <- has[-1L] & has[-n] & same
  alone <- has & !c(FALSE, joined) & !c(joined, FALSE)
  data[alone, , drop = FALSE]
}

# Draws those rows as small dots, or nothing when there are none.
.islh_isolated_layer <- function(data, by, mapping, size = 1.4) {
  alone <- .islh_isolated_rows(data, by)
  if (nrow(alone) == 0L) {
    return(NULL)
  }
  ggplot2::geom_point(data = alone, mapping = mapping, size = size)
}

# Spreads end labels that could collide: those whose lines end at about the
# same x, within `tolerance` in x units. Labels far apart along x stay beside
# their own line ends. When `floor` is given, a group pushed below it moves up
# as a whole, so labels near zero do not sit on the x axis.
.islh_spread_by_x <- function(x, y, gap, tolerance, floor = NULL) {
  out <- y
  if (length(y) == 0L) {
    return(out)
  }
  ord <- order(x)
  cluster <- cumsum(c(TRUE, diff(x[ord]) > tolerance))
  for (k in unique(cluster)) {
    at <- ord[cluster == k]
    spread <- .islh_spread_labels(y[at], gap)
    if (!is.null(floor) && min(spread) < floor) {
      spread <- spread + (floor - min(spread))
    }
    out[at] <- spread
  }
  out
}

# Moves label positions apart by at least `gap`, as little as possible. The
# least-squares solution is an isotonic regression: with q[i] the new
# positions in sorted order, q[i] - (i - 1) * gap must not decrease.
.islh_spread_labels <- function(y, gap) {
  n <- length(y)
  if (n < 2L || !is.finite(gap) || gap <= 0) {
    return(y)
  }
  ord <- order(y)
  offset <- (seq_len(n) - 1) * gap
  fitted <- stats::isoreg(y[ord] - offset)$yf
  out <- numeric(n)
  out[ord] <- fitted + offset
  out
}

# Width of the widest bold label in points, measured in the brand font by
# systemfonts. If measuring fails, fall back to an estimate: the average
# glyph of BC Sans and Noto Sans is a little over half the font size wide,
# and 0.6 leaves room for bold.
.islh_text_width_pt <- function(text, size_pt) {
  text <- text[!is.na(text)]
  if (length(text) == 0L) {
    return(0)
  }
  # systemfonts 1.3 names the weight; older versions take `bold = TRUE`.
  measure <- function(...) {
    tryCatch(
      systemfonts::string_width(
        text,
        family = .islh_font(),
        size = size_pt,
        res = 72,
        ...
      ),
      error = function(cnd) NULL
    )
  }
  measured <- measure(weight = "bold")
  if (is.null(measured)) {
    measured <- measure(bold = TRUE)
  }
  if (is.null(measured) || anyNA(measured) || !is.numeric(measured)) {
    measured <- nchar(text, type = "width") * size_pt * 0.6
  }
  max(measured)
}

# Optional label arguments: NULL or one string.
.islh_check_label <- function(x, arg, call = rlang::caller_env()) {
  if (!is.null(x) && (!is.character(x) || length(x) != 1L || is.na(x))) {
    .islh_abort("{.arg {arg}} must be one string or NULL.", call = call)
  }
  x
}

# One share from 0 to 1, such as the smallest segment to label.
.islh_check_share <- function(x, arg, call = rlang::caller_env()) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || x < 0 || x > 1) {
    .islh_abort("{.arg {arg}} must be one share from 0 to 1.", call = call)
  }
  x
}

# The values of a column as a factor in reading order: factor levels when
# the column is a factor, sorted values otherwise.
.islh_as_ordered <- function(x) {
  if (is.factor(x)) {
    return(droplevels(x))
  }
  factor(x, levels = sort(unique(x[!is.na(x)])))
}

# Stops rows that would draw twice in the same place, such as two values for
# one area and year.
.islh_check_unique_rows <- function(
  data,
  columns,
  call = rlang::caller_env()
) {
  ids <- .islh_group_ids(data, columns)
  if (anyDuplicated(ids) > 0L) {
    .islh_abort(
      c(
        "{.arg data} has more than one row for some combinations of
         {.field {columns}}.",
        i = "Each combination needs one row. Filter or summarise the data
             first, or check for repeated rows."
      ),
      call = call
    )
  }
  invisible(data)
}

.islh_check_numeric_column <- function(
  x,
  name,
  call = rlang::caller_env()
) {
  if (!is.numeric(x)) {
    .islh_abort(
      "Column {.field {name}} must be numeric, not {.cls {class(x)[1]}}.",
      call = call
    )
  }
  if (any(is.infinite(x))) {
    .islh_abort(
      "Column {.field {name}} must not contain infinite values.",
      call = call
    )
  }
  x
}

# A figure of nothing but missing values has nothing to draw or label.
.islh_check_some_values <- function(x, name, call = rlang::caller_env()) {
  if (all(is.na(x))) {
    .islh_abort(
      "Column {.field {name}} has no values to draw; every one is missing.",
      call = call
    )
  }
  invisible(x)
}

# Optional confidence limits: numeric, finite, and in the same format as the
# values. Each column is named in its own message.
.islh_limit_columns <- function(
  data,
  lower_name,
  upper_name,
  fmt,
  call = rlang::caller_env()
) {
  lower <- .islh_check_numeric_column(data[[lower_name]], lower_name, call)
  upper <- .islh_check_numeric_column(data[[upper_name]], upper_name, call)
  fmt$check(lower, lower_name)
  fmt$check(upper, upper_name)
  list(lower = lower, upper = upper)
}

.islh_check_data <- function(data, call = rlang::caller_env()) {
  if (!is.data.frame(data)) {
    .islh_abort("{.arg data} must be a data frame.", call = call)
  }
  if (nrow(data) == 0L) {
    .islh_abort("{.arg data} must contain at least one row.", call = call)
  }
  as.data.frame(data)
}

# Warns when a figure (or a facet of it) mixes local health areas and HSDAs
# among its non-comparator groups, as happens when an unfiltered table from
# islandepi::islh_add_totals() is plotted directly.
.islh_warn_mixed_area_levels <- function(
  groups,
  styles,
  facets = NULL
) {
  subjects <- styles[styles$role != "comparator", , drop = FALSE]
  if (nrow(subjects) < 2L) {
    return(invisible(FALSE))
  }
  lha_names <- islh_areas("lha")$name
  hsda_names <- islh_areas("hsda")$name
  is_lha <- stats::setNames(subjects$official %in% lha_names, subjects$level)
  is_hsda <- stats::setNames(subjects$official %in% hsda_names, subjects$level)

  groups <- as.character(groups)
  keep <- groups %in% subjects$level
  if (!any(keep)) {
    return(invisible(FALSE))
  }
  if (is.null(facets)) {
    mixed <- any(is_lha[groups[keep]]) && any(is_hsda[groups[keep]])
  } else {
    split_groups <- split(groups[keep], as.character(facets[keep]))
    mixed <- any(vapply(
      split_groups,
      function(g) any(is_lha[g]) && any(is_hsda[g]),
      logical(1)
    ))
  }
  if (mixed) {
    .islh_warn(c(
      "{.arg data} mixes local health areas and HSDAs in the same figure.",
      i = "Filter on {.field area_level} to one level plus the comparators
           first, such as {.code area_level != \"LHA\"} for HSDAs or
           {.code area_level != \"HSDA\"} for local health areas."
    ))
  }
  invisible(mixed)
}
