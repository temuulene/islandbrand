# Target bands for islh_trend_plot().
#
# A target is a range of values, such as 450 or lower, or a single value. A
# range is drawn as a light green band behind the data with a thin line at each
# limit, and a single value as a dotted line. Green carries its brand meaning
# here, on target, and the target is always named in words as well: beside the
# band where no line crosses the words, and in a note under or over the figure
# otherwise.

# Checks `target` and `target_label`, and returns what the layouts need: the
# limits in order, whether the target is one value, and its wording.
.islh_check_target <- function(
  target,
  label,
  fmt,
  format,
  call = rlang::caller_env()
) {
  .islh_check_label(label, "target_label", call = call)
  if (is.null(target)) {
    if (!is.null(label)) {
      .islh_abort(
        "{.arg target_label} needs {.arg target}, the value or range to draw.",
        call = call
      )
    }
    return(NULL)
  }
  if (!is.numeric(target) || !length(target) %in% 1:2 || anyNA(target)) {
    .islh_abort(
      c(
        "{.arg target} must be one number, or two for a range.",
        i = "Use {.code Inf} for a side with no limit: {.code c(-Inf, 450)} is
             450 or lower, and {.code c(450, Inf)} is 450 or higher."
      ),
      call = call
    )
  }
  target <- sort(as.numeric(target))
  if (!any(is.finite(target)) || (length(target) == 2L && !diff(target) > 0)) {
    .islh_abort(
      c(
        "{.arg target} must have a limit on at least one side, and two limits
         must differ.",
        i = "For a single value, give one number."
      ),
      call = call
    )
  }
  finite <- target[is.finite(target)]
  fmt$check(finite, "target")

  text <- .islh_target_number(finite, format)
  range_text <- if (length(target) == 1L) {
    text
  } else if (target[1] == -Inf) {
    paste(text, "or lower")
  } else if (target[2] == Inf) {
    paste(text, "or higher")
  } else {
    paste(text[1], "to", text[2])
  }
  named <- !is.null(label) && nzchar(trimws(label))
  list(
    limits = target,
    finite = finite,
    line = length(target) == 1L,
    label = if (named) label else paste0("Target: ", range_text),
    note = paste0(
      if (length(target) == 1L) "Dotted green line: " else "Green band: ",
      if (named) {
        paste0(label, " (", range_text, ")")
      } else {
        paste0("target, ", range_text)
      }
    )
  )
}

# A target as people write it: 450 rather than 450.0, and 0.95 as 95%.
.islh_target_number <- function(x, format) {
  percent <- format == "percent"
  text <- vapply(
    signif(if (percent) x * 100 else x, 10),
    base::format,
    character(1),
    big.mark = ",",
    scientific = FALSE,
    trim = TRUE,
    digits = 10
  )
  if (percent) paste0(text, "%") else text
}

# The band or line, to be added before the data so that it sits behind.
# `axis` is the axis that holds the values: "y" for lines over time, "x" for
# the layouts with one row per area.
.islh_target_layers <- function(target, axis = "y") {
  if (is.null(target)) {
    return(NULL)
  }
  green <- islh_hex("green", 45)
  edge <- function(linetype, linewidth) {
    draw <- if (axis == "y") ggplot2::geom_hline else ggplot2::geom_vline
    at <- if (axis == "y") "yintercept" else "xintercept"
    args <- list(target$finite, colour = green, linetype = linetype)
    names(args)[1] <- at
    do.call(draw, c(args, linewidth = linewidth))
  }
  if (target$line) {
    return(list(edge("dotted", 0.8)))
  }
  sides <- if (axis == "y") {
    list(
      xmin = -Inf,
      xmax = Inf,
      ymin = target$limits[1],
      ymax = target$limits[2]
    )
  } else {
    list(
      xmin = target$limits[1],
      xmax = target$limits[2],
      ymin = -Inf,
      ymax = Inf
    )
  }
  band <- do.call(
    ggplot2::annotate,
    c(list("rect"), sides, list(fill = islh_hex("green", 65), alpha = 0.22))
  )
  list(band, edge("solid", 0.3))
}

# Adds the target's note to a line of notes that already describes the figure.
.islh_add_target_note <- function(note, target, sep = " \u00b7 ") {
  if (is.null(target)) {
    return(note)
  }
  paste(
    c(if (!is.null(note) && nzchar(note)) note, target$note),
    collapse = sep
  )
}

# Where the label goes in a figure with one panel: inside the band, or beside
# the line, in the corner with the most room between the words and the data.
# Returns NULL when every place would touch a line, so that the caller can
# write the note instead.
#
# `lines` has .xpos, .y and .group, plus .lower and .upper where confidence
# ribbons are drawn. `panel` is the range of y the panel shows, and `width` and
# `height` are the size of the label in data units.
.islh_target_spot <- function(target, lines, panel, width, height) {
  x_range <- range(lines$.xpos)
  if (width > diff(x_range)) {
    return(NULL)
  }
  low <- if (target$line) target$finite else max(target$limits[1], panel[1])
  high <- if (target$line) target$finite else min(target$limits[2], panel[2])
  pad <- 0.35 * height

  # Bottom and top of the words for each place, best first.
  inside <- rbind(c(low + pad, 0), c(high - pad - height, 1))
  outside <- rbind(c(high + pad, 0), c(low - pad - height, 1))
  rows <- if (target$line) {
    outside
  } else if (high - low >= height + 2 * pad) {
    inside
  } else {
    outside
  }
  rows <- rows[
    rows[, 1] >= panel[1] & rows[, 1] + height <= panel[2],
    ,
    drop = FALSE
  ]
  if (nrow(rows) == 0L) {
    return(NULL)
  }
  places <- expand.grid(hjust = c(1, 0, 0.5), row = seq_len(nrow(rows)))
  places$bottom <- rows[places$row, 1]
  places$x <- x_range[1] + places$hjust * diff(x_range)
  places$left <- places$x - places$hjust * width

  room <- vapply(
    seq_len(nrow(places)),
    function(i) {
      .islh_line_clearance(
        lines,
        left = places$left[i],
        right = places$left[i] + width,
        bottom = places$bottom[i],
        top = places$bottom[i] + height
      )
    },
    numeric(1)
  )
  # Any place with a full line of space is as good as another, so the first
  # one wins and figures with the same target look alike.
  best <- which.max(pmin(room, height))
  if (room[best] < 0.25 * height) {
    return(NULL)
  }
  list(
    x = places$x[best],
    y = places$bottom[best],
    hjust = places$hjust[best]
  )
}

# The smallest gap between a box and any line that passes over or under it, in
# y units: negative when a line runs through the box, Inf when none comes near.
.islh_line_clearance <- function(lines, left, right, bottom, top) {
  at <- seq(left, right, length.out = 25L)
  gap <- function(x, low, high) {
    ok <- !is.na(low) & !is.na(high)
    if (!any(ok)) {
      return(Inf)
    }
    x <- x[ok]
    if (length(x) == 1L) {
      if (x < left || x > right) {
        return(Inf)
      }
      over <- low[ok] - top
      under <- bottom - high[ok]
      return(max(over, under))
    }
    lows <- stats::approx(x, low[ok], xout = at)$y
    highs <- stats::approx(x, high[ok], xout = at)$y
    near <- !is.na(lows)
    if (!any(near)) {
      return(Inf)
    }
    min(pmax(lows[near] - top, bottom - highs[near]))
  }
  has_band <- all(c(".lower", ".upper") %in% names(lines))
  min(vapply(
    split(lines, as.character(lines$.group)),
    function(one) {
      one <- one[order(one$.xpos), , drop = FALSE]
      line <- gap(one$.xpos, one$.y, one$.y)
      if (!has_band) {
        return(line)
      }
      min(line, gap(one$.xpos, one$.lower, one$.upper))
    },
    numeric(1)
  ))
}
