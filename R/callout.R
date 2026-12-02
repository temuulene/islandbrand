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
#' @param higher_is `"neutral"`, `"better"` or `"worse"`. Sets the arrow's
#'   colour.
#' @param base_size Base font size in points.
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
  higher_is = c("neutral", "better", "worse"),
  base_size = 13
) {
  higher_is <- match.arg(higher_is)
  base_size <- .islh_check_size(base_size)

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

  note <- NULL
  if (!is.null(reference)) {
    who <- if (is.null(reference_label)) "the comparison" else reference_label
    ref_text <- write(reference)
    note <- if (is.null(direction)) {
      if (is.null(reference_label)) {
        paste("Compared with", ref_text)
      } else {
        paste(reference_label, ref_text)
      }
    } else if (direction == "similar") {
      paste0("Similar to ", who, " (", ref_text, ")")
    } else if (format == "percent") {
      points <- abs(value - reference) * 100 / per
      paste0(
        sub("%$", "", islh_label_pct(points, scale = 1)),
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
      change <- if (direction == "higher" && ratio >= 2) {
        paste0(islh_label_rate(ratio), " times")
      } else {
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
    # A tile saved at "phs_callout" is about 190 points wide once text is
    # scaled. A note that would run past its edge wraps onto a second line,
    # which grows upwards from the bottom of the tile.
    # The tile's width does not grow with `base_size`, so the limit is a
    # fixed 170 points whatever the text size.
    note_pt <- base_size * 0.85
    note_width <- .islh_text_width_pt(note, note_pt)
    if (note_width > 170) {
      chars <- floor(nchar(note) * 170 / note_width)
      note <- paste(strwrap(note, width = max(chars, 12L)), collapse = "\n")
    }
  }

  ink <- islh_hex("blue", 20)
  arrow_colour <- .islh_callout_arrow_colour(direction, higher_is)
  has_arrow <- !is.null(direction)
  number_x <- if (has_arrow) 0.23 else 0.06

  # Windows plot panes find the brand font only once it is registered, as
  # theme_islh() does.
  .islh_register_screen_font(.islh_font())
  plot <- ggplot2::ggplot() +
    ggplot2::annotate(
      "text",
      x = number_x,
      y = 0.55,
      label = write(value),
      hjust = 0,
      vjust = 0.5,
      size = base_size * 2.6 / ggplot2::.pt,
      fontface = "bold",
      colour = ink,
      family = .islh_font()
    )
  if (!is.null(label)) {
    plot <- plot +
      ggplot2::annotate(
        "text",
        x = 0.06,
        y = 0.88,
        label = label,
        hjust = 0,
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
        y = 0.3,
        label = unit,
        hjust = 0,
        size = base_size * 0.85 / ggplot2::.pt,
        colour = islh_hex("grey", 30),
        family = .islh_font()
      )
  }
  if (!is.null(note)) {
    plot <- plot +
      ggplot2::annotate(
        "text",
        x = 0.06,
        y = 0.05,
        label = note,
        hjust = 0,
        vjust = 0,
        lineheight = 0.95,
        size = base_size * 0.85 / ggplot2::.pt,
        colour = islh_hex("grey", 25),
        family = .islh_font()
      )
  }
  if (has_arrow) {
    plot <- plot +
      ggplot2::geom_polygon(
        data = .islh_callout_arrow(direction),
        ggplot2::aes(x = .data$x, y = .data$y, group = .data$part),
        fill = arrow_colour,
        colour = NA
      )
  }
  plot +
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
      plot.margin = ggplot2::margin(4, 4, 4, 4)
    )
}

# An up or down triangle, or an equals sign, in the tile's 0-1 space, left of
# the number.
.islh_callout_arrow <- function(direction) {
  # The tile is 1.6 times as wide as it is tall, so a triangle 0.12 wide
  # and 0.18 tall has a base a little wider than its height.
  left <- 0.06
  right <- 0.18
  middle <- 0.55
  if (direction == "higher") {
    return(data.frame(
      x = c(left, right, (left + right) / 2),
      y = c(middle - 0.09, middle - 0.09, middle + 0.09),
      part = 1L
    ))
  }
  if (direction == "lower") {
    return(data.frame(
      x = c(left, right, (left + right) / 2),
      y = c(middle + 0.09, middle + 0.09, middle - 0.09),
      part = 1L
    ))
  }
  bar <- function(y, part) {
    data.frame(
      x = c(left, right, right, left),
      y = c(y - 0.025, y - 0.025, y + 0.025, y + 0.025),
      part = part
    )
  }
  rbind(bar(middle + 0.06, 1L), bar(middle - 0.06, 2L))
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
