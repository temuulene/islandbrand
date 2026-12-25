#' Draw a big-number callout tile
#'
#' A branded tile for the headline number on a slide: the value in large
#' type, an arrow for its direction, and the comparison underneath, such as
#' "19% higher than BC (449.1)". Made from code, the tile always agrees with
#' the figure beside it, and with every other slide that quotes the number.
#'
#' Give it one row from `islandepi::islh_compare_reference()`, or the numbers
#' themselves. Save it with [islh_save_plot()] and `preset = "phs_callout"`.
#'
#' The arrow shows direction, not judgement. It is Grey 35 unless
#' `higher_is` says which way is better; then a better result is the brand's
#' success green and a worse one its danger red, and the arrow and words
#' still carry the meaning without colour. `"similar"` draws an equals sign.
#'
#' @param value The number to show, or a one-row data frame from
#'   `islandepi::islh_compare_reference()`. From a data frame, `value`,
#'   `reference_value`, `direction`, `reference_name`, `type` and `per` are
#'   read, and arguments left as `NULL` are filled from them. Missing values
#'   in those columns count as absent: a missing `reference_value` draws no
#'   comparison. `type` may be `"rate"`, `"proportion"` or `"count"`.
#' @param reference Optional comparison value, on the same scale.
#' @param direction Optional `"higher"`, `"similar"` or `"lower"`, from a test
#'   of the difference. Without it, no arrow is drawn.
#' @param label Optional label above the number, such as `"Island Health"`.
#' @param reference_label Name of the comparison. Long area names are
#'   shortened with [islh_area_name()], so `"British Columbia"` shows as
#'   `"BC"`.
#' @param format `"rate"`, `"percent"` or `"count"`. For `"percent"`, `value`
#'   is a proportion from 0 to 1, or on the scale of `per`. A proportion
#'   above 1.5 stops with a message, since it is almost always a percentage
#'   given without `per = 100`.
#' @param per Scale of `value` for `"percent"`: 1 for proportions, 100 for
#'   percentages. From a data frame, its `per` column.
#' @param unit Optional unit under the number, such as `"per 100,000"`. For a
#'   rate from a data frame it defaults to the rate's scale.
#' @param highlight What to show in large type: `"value"`, or `"difference"`
#'   for the comparison, such as "19%" over "higher than BC". The difference suits a tile
#'   beside a figure that already shows the values. It needs `reference` and
#'   `direction`.
#' @param higher_is `"neutral"`, `"better"` or `"worse"`. Sets the arrow's
#'   colour.
#' @param base_size Base font size in points.
#' @param width Optional tile width in inches, used to wrap long comparison
#'   notes when saving wider than `"phs_callout"` (4 inches). With `NULL`,
#'   notes wrap to fit a `"phs_callout"` tile.
#'
#' @return A ggplot object.
#'
#' @examples
#' \dontshow{.islh_example_font <- get0("font", getFromNamespace(".islh_state", "islandbrand"), inherits = FALSE)
#' assign("font", "", envir = getFromNamespace(".islh_state", "islandbrand"))}
#' islh_stat_callout(
#'   0.732,
#'   reference = 0.653,
#'   direction = "higher",
#'   label = "Island Health",
#'   reference_label = "British Columbia",
#'   format = "percent",
#'   higher_is = "better"
#' )
#'
#' # From islandepi::islh_compare_reference(), whose columns look like this.
#' comparison <- data.frame(
#'   value = 532.3,
#'   reference_value = 449.1,
#'   direction = "higher",
#'   reference_name = "British Columbia",
#'   type = "rate",
#'   per = 100000
#' )
#' islh_stat_callout(comparison, label = "Island Health")
#' \dontshow{if (is.null(.islh_example_font)) rm("font", envir = getFromNamespace(".islh_state", "islandbrand")) else assign("font", .islh_example_font, envir = getFromNamespace(".islh_state", "islandbrand")); rm(.islh_example_font)}
#'
#' @export
islh_stat_callout <- function(
  value,
  reference = NULL,
  direction = NULL,
  label = NULL,
  reference_label = NULL,
  format = NULL,
  per = NULL,
  unit = NULL,
  highlight = c("value", "difference"),
  higher_is = c("neutral", "better", "worse"),
  base_size = 13,
  width = NULL
) {
  higher_is <- match.arg(higher_is)
  highlight <- match.arg(highlight)
  base_size <- .islh_check_size(base_size)
  if (!is.null(width)) {
    width <- .islh_check_dimension(width, "width")
  }

  if (is.data.frame(value)) {
    row <- value
    if (nrow(row) != 1L || !"value" %in% names(row)) {
      .islh_abort(c(
        "{.arg value} must be a number or a one-row data frame with a
         {.field value} column.",
        i = "Filter the comparison table to one row first."
      ))
    }
    # A column that is absent or missing counts as not given, and factors
    # are read as their labels.
    take <- function(col) {
      if (!col %in% names(row)) {
        return(NULL)
      }
      x <- row[[col]]
      if (is.factor(x)) {
        x <- as.character(x)
      }
      if (length(x) == 1L && is.na(x)) NULL else x
    }
    value <- take("value")
    reference <- reference %||% take("reference_value")
    direction <- direction %||% take("direction")
    reference_label <- reference_label %||% take("reference_name")
    per <- per %||% take("per")
    type <- take("type")
    if (is.null(format) && !is.null(type)) {
      format <- switch(
        type,
        proportion = "percent",
        count = "count",
        "rate"
      )
    }
    if (
      is.null(unit) &&
        identical(format, "rate") &&
        is.numeric(per) &&
        length(per) == 1L &&
        is.finite(per)
    ) {
      unit <- paste("per", formatC(per, format = "d", big.mark = ","))
    }
  }
  format <- match.arg(format %||% "rate", c("rate", "percent", "count"))
  if (is.factor(direction)) {
    direction <- as.character(direction)
  }
  if (is.factor(reference_label)) {
    reference_label <- as.character(reference_label)
  }

  value <- .islh_callout_number(value, "value")
  if (!is.null(reference)) {
    reference <- .islh_callout_number(reference, "reference")
  }
  if (!is.null(direction)) {
    if (
      !is.character(direction) ||
        length(direction) != 1L ||
        (!is.na(direction) && !direction %in% c("higher", "similar", "lower"))
    ) {
      .islh_abort(
        "{.arg direction} must be {.val higher}, {.val similar} or
         {.val lower}."
      )
    }
    if (is.na(direction)) {
      direction <- NULL
    }
  }
  for (arg in c("label", "reference_label", "unit")) {
    .islh_check_label(get(arg), arg)
  }
  if (!is.null(reference_label)) {
    reference_label <- suppressWarnings(
      islh_area_name(reference_label, "short")
    )
  }

  # Write every number with the same rules as the figures.
  if (format == "percent") {
    per <- if (is.null(per)) 1 else per
    if (!is.numeric(per) || length(per) != 1L || is.na(per) || per <= 0) {
      .islh_abort("{.arg per} must be one positive number, such as 1 or 100.")
    }
    if (per == 1 && any(abs(c(value, reference)) > 1.5)) {
      .islh_abort(c(
        "{.code format = \"percent\"} reads {.arg value} as a proportion
         from 0 to 1, and it is above 1.5.",
        i = "If it is a percentage, such as 73.2, add {.code per = 100}."
      ))
    }
    write <- function(x) islh_label_pct(x, scale = 100 / per)
  } else if (format == "count") {
    write <- function(x) islh_label_rate(x, digits = 0)
  } else {
    write <- islh_label_rate
  }

  if (highlight == "difference" && (is.null(reference) || is.null(direction))) {
    .islh_abort(c(
      "{.code highlight = \"difference\"} needs {.arg reference} and
       {.arg direction}.",
      i = "Give the value to compare with, and whether this one is
           {.val higher}, {.val similar} or {.val lower}."
    ))
  }

  number <- write(value)
  note <- NULL
  n_note_lines <- 0L
  if (!is.null(reference)) {
    who <- if (is.null(reference_label)) "the comparison" else reference_label
    ref_text <- write(reference)
    # What a tile that leads with the difference shows in large type, and the
    # words that finish the sentence under it.
    big <- NULL
    than <- paste("than", who)
    note <- if (is.null(direction)) {
      if (is.null(reference_label)) {
        paste("Compared with", ref_text)
      } else {
        paste(reference_label, ref_text)
      }
    } else if (direction == "similar") {
      big <- "Similar"
      than <- paste("to", who)
      paste0("Similar to ", who, " (", ref_text, ")")
    } else if (format == "percent") {
      points <- abs(value - reference) * 100 / per
      magnitude <- if (points > 0 && .islh_round_half_up(points, 1) == 0) {
        "Less than 0.1"
      } else {
        sub("%$", "", islh_label_pct(points, scale = 1))
      }
      big <- paste(magnitude, "points")
      than <- paste(direction, "than", who)
      paste0(
        magnitude,
        " points ",
        direction,
        " than ",
        who,
        " (",
        ref_text,
        ")"
      )
    } else if (reference > 0) {
      ratio <- value / reference
      pct_diff <- abs(ratio - 1) * 100
      change <- if (direction == "higher" && ratio >= 2) {
        big <- paste(islh_label_rate(ratio), "times")
        than <- paste("the value for", who)
        paste0(islh_label_rate(ratio), " times")
      } else if (pct_diff > 0 && .islh_round_half_up(pct_diff, 1) == 0) {
        paste("Less than 0.1%", direction, "than")
      } else {
        big <- islh_label_pct(abs(ratio - 1))
        than <- paste(direction, "than", who)
        paste(islh_label_pct(abs(ratio - 1)), direction, "than")
      }
      paste0(change, " ", who, " (", ref_text, ")")
    } else {
      paste0(
        toupper(substr(direction, 1, 1)),
        substr(direction, 2, nchar(direction)),
        " than ",
        who,
        " (",
        ref_text,
        ")"
      )
    }
    if (highlight == "difference") {
      number <- big %||%
        paste0(toupper(substr(direction, 1, 1)), substring(direction, 2))
      note <- paste(
        c(write(value), "vs", ref_text, unit),
        collapse = " "
      )
      unit <- than
    }
    # A tile saved at "phs_callout" is about 170 points wide for text. When the
    # caller supplies a larger tile width in inches, wrap to that width instead
    # so wide tiles do not fold notes unnecessarily onto narrow stacked lines.
    wrap_limit <- if (is.null(width)) 170 else width * 72 * 0.84
    note_pt <- base_size * 0.85
    note_width <- .islh_text_width_pt(note, note_pt)
    if (note_width > wrap_limit) {
      chars <- floor(nchar(note) * wrap_limit / note_width)
      note <- paste(strwrap(note, width = max(chars, 12L)), collapse = "\n")
    }
    n_note_lines <- length(strsplit(note, "\n", fixed = TRUE)[[1]])
  }

  # Allocate vertical slots proportionally to each element's font size and
  # wrapped line count so text never collides when base_size grows or notes
  # wrap onto multiple lines.
  slots <- .islh_callout_layout(
    has_label = !is.null(label),
    has_unit = !is.null(unit),
    n_note_lines = n_note_lines
  )

  ink <- islh_hex("blue", 20)
  arrow_colour <- .islh_callout_arrow_colour(direction, higher_is)
  has_arrow <- !is.null(direction)
  number_x <- if (has_arrow) 0.22 else 0.06

  # Windows plot panes find the brand font only once it is registered, as
  # theme_islh() does.
  .islh_register_screen_font(.islh_font())
  # Words in large type are wider than a number, so they shrink to fit.
  number_pt <- base_size * 2.4
  number_room <- (width %||% 4) * 72 / 1.65 * (0.92 - number_x)
  number_pt <- number_pt *
    min(1, number_room / .islh_text_width_pt(number, number_pt))
  plot <- ggplot2::ggplot() +
    ggplot2::annotate(
      "text",
      x = number_x,
      y = slots$num_y,
      label = number,
      hjust = 0,
      vjust = 0.5,
      size = number_pt / ggplot2::.pt,
      fontface = "bold",
      colour = ink,
      family = .islh_font()
    )
  if (!is.null(label)) {
    plot <- plot +
      ggplot2::annotate(
        "text",
        x = 0.06,
        y = slots$label_y,
        label = label,
        hjust = 0,
        vjust = 0.5,
        size = base_size / ggplot2::.pt,
        fontface = "bold",
        colour = islh_hex("grey", 25),
        family = .islh_font()
      )
  }
  if (!is.null(unit)) {
    plot <- plot +
      ggplot2::annotate(
        "text",
        x = number_x,
        y = slots$unit_y,
        label = unit,
        hjust = 0,
        vjust = 0.5,
        size = base_size * 0.82 / ggplot2::.pt,
        colour = islh_hex("grey", 30),
        family = .islh_font()
      )
  }
  if (!is.null(note)) {
    plot <- plot +
      ggplot2::annotate(
        "text",
        x = 0.06,
        y = slots$note_y,
        label = note,
        hjust = 0,
        vjust = 0,
        lineheight = 0.95,
        size = base_size * 0.82 / ggplot2::.pt,
        colour = islh_hex("grey", 25),
        family = .islh_font()
      )
  }
  if (has_arrow) {
    plot <- plot +
      ggplot2::geom_polygon(
        data = .islh_callout_arrow(
          direction,
          middle = slots$num_y,
          half_h = slots$arrow_half_h
        ),
        ggplot2::aes(x = .data$x, y = .data$y, group = .data$part),
        fill = arrow_colour,
        colour = NA
      )
  }
  plot <- plot +
    ggplot2::coord_cartesian(
      xlim = c(0, 1),
      ylim = c(0, 1),
      expand = FALSE,
      clip = "off"
    ) +
    ggplot2::theme_void(base_family = .islh_font()) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(
        fill = islh_hex("blue", 96),
        colour = NA
      ),
      plot.margin = ggplot2::margin(8, 10, 8, 10)
    ) +
    ggplot2::labs(alt = .islh_callout_alt(label, number, unit, note))
  # A slide deck writes the tile as text that can be edited in PowerPoint, so
  # it needs the words behind the picture.
  attr(plot, "islh_callout") <- list(
    label = label,
    arrow = if (has_arrow) {
      switch(direction, higher = "\u25b2", lower = "\u25bc", "=")
    },
    arrow_colour = arrow_colour,
    number = number,
    unit = unit,
    note = if (!is.null(note)) gsub("\n", " ", note, fixed = TRUE)
  )
  plot
}

# What the tile says, as one line for screen readers.
.islh_callout_alt <- function(label, value, unit, note) {
  number <- paste(c(value, unit), collapse = " ")
  text <- paste(c(label, number), collapse = ": ")
  if (!is.null(note)) {
    text <- paste0(text, ". ", gsub("\n", " ", note, fixed = TRUE))
  }
  paste0(text, ".")
}

# Proportional vertical positions in [0.06, 0.94] so callout elements scale
# cleanly across font sizes and multi-line comparison notes without overlap.
.islh_callout_layout <- function(has_label, has_unit, n_note_lines) {
  w_label <- if (has_label) 1.05 else 0
  g_top <- if (has_label) 0.5 else 0
  w_num <- 2.4
  g_mid <- if (has_unit) 0.2 else 0
  w_unit <- if (has_unit) 0.85 else 0
  g_bot <- if (n_note_lines > 0L) 0.75 else 0
  w_note <- if (n_note_lines > 0L) 0.9 * n_note_lines else 0

  total <- w_label + g_top + w_num + g_mid + w_unit + g_bot + w_note
  top <- 0.94
  bot <- 0.06
  scale <- (top - bot) / total

  cursor <- top
  label_y <- cursor - (w_label / 2) * scale
  cursor <- cursor - (w_label + g_top) * scale
  num_y <- cursor - (w_num / 2) * scale
  arrow_half_h <- min(0.095, 0.35 * w_num * scale)
  cursor <- cursor - (w_num + g_mid) * scale
  unit_y <- cursor - (w_unit / 2) * scale

  list(
    label_y = label_y,
    num_y = num_y,
    unit_y = unit_y,
    note_y = bot,
    arrow_half_h = arrow_half_h
  )
}

# An up or down triangle, or an equals sign, in the tile's 0-1 space, left of
# the number.
.islh_callout_arrow <- function(direction, middle = 0.55, half_h = 0.09) {
  left <- 0.06
  right <- 0.17
  if (direction == "higher") {
    return(data.frame(
      x = c(left, right, (left + right) / 2),
      y = c(middle - half_h, middle - half_h, middle + half_h),
      part = 1L
    ))
  }
  if (direction == "lower") {
    return(data.frame(
      x = c(left, right, (left + right) / 2),
      y = c(middle + half_h, middle + half_h, middle - half_h),
      part = 1L
    ))
  }
  bar_h <- half_h * 0.28
  offset <- half_h * 0.65
  bar <- function(y, part) {
    data.frame(
      x = c(left, right, right, left),
      y = c(y - bar_h, y - bar_h, y + bar_h, y + bar_h),
      part = part
    )
  }
  rbind(bar(middle + offset, 1L), bar(middle - offset, 2L))
}

.islh_callout_arrow_colour <- function(direction, higher_is) {
  if (is.null(direction) || direction == "similar" || higher_is == "neutral") {
    return(islh_hex("grey", 35))
  }
  good <- (direction == "higher") == (higher_is == "better")
  if (good) islh_brand("success") else islh_brand("danger")
}

.islh_callout_number <- function(x, arg, call = rlang::caller_env()) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || !is.finite(x)) {
    .islh_abort("{.arg {arg}} must be one finite number.", call = call)
  }
  as.numeric(x)
}
