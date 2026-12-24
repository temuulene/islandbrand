#' Format rates and percentages the same way on every slide
#'
#' One rounding rule for every figure label, callout and table in a deck, so
#' a number typed on one slide never disagrees with the same number drawn on
#' another.
#'
#' * `islh_label_rate()` gives one decimal place with a thousands separator:
#'   `422.27` becomes `"422.3"` and `1234.56` becomes `"1,234.6"`.
#' * `islh_label_pct()` gives whole percentages, or one decimal place below
#'   10%: `0.732` becomes `"73%"` and `0.074` becomes `"7.4%"`. The choice is
#'   made on the rounded value, so `0.0996` becomes `"10%"`, not `"10.0%"`.
#'   An exact zero is `"0%"`.
#'
#' Halves round away from zero, as Excel rounds, so a number drawn by R
#' matches the same number typed from an Excel table. R's own `round()` and
#' `format()` can round a half down: `round(0.25, 1)` is `0.2`.
#'
#' Both work on their own, in `dplyr::mutate()` for a label column, and as
#' the `labels` of a ggplot2 scale: `scale_y_continuous(labels =
#' islh_label_rate)`. On a percentage axis, the rule above would write some
#' ticks with a decimal place and others without, so fix the decimal places
#' there instead: `labels = function(x) islh_label_pct(x, digits = 0)`. The
#' slide figures do this for you, adding a decimal place only when the ticks
#' need one.
#'
#' @param x A numeric vector.
#' @param digits Decimal places. For `islh_label_pct()`, `NULL` applies the
#'   rule above.
#' @param big_mark Thousands separator.
#' @param scale Multiplier applied before formatting. The default of 100 reads
#'   `x` as proportions, as [scales::label_percent()] does. Use `scale = 1`
#'   when `x` already holds percentages, such as `73.2`.
#' @param sign Show a plus sign on positive values, for a change such as
#'   `"+41%"`.
#'
#' @return A character vector the length of `x`. Missing values stay missing.
#'
#' @examples
#' islh_label_rate(c(422.27, 1234.56, 0.25, NA))
#'
#' islh_label_pct(c(0.732, 0.653, 0.074, 0.0996))
#' islh_label_pct(c(73.2, 7.4), scale = 1)
#' islh_label_pct(c(0.41, -0.035), sign = TRUE)
#'
#' @name islh_label_rate
NULL

#' @rdname islh_label_rate
#' @export
islh_label_rate <- function(x, digits = 1, big_mark = ",") {
  x <- .islh_check_label_values(x)
  digits <- .islh_check_digits(digits)
  big_mark <- .islh_check_big_mark(big_mark)
  .islh_format_number(x, digits, big_mark)
}

#' @rdname islh_label_rate
#' @export
islh_label_pct <- function(
  x,
  scale = 100,
  digits = NULL,
  big_mark = ",",
  sign = FALSE
) {
  x <- .islh_check_label_values(x)
  if (
    !is.numeric(scale) ||
      length(scale) != 1L ||
      is.na(scale) ||
      !is.finite(scale) ||
      scale <= 0
  ) {
    .islh_abort("{.arg scale} must be one positive number, such as 100 or 1.")
  }
  if (!is.null(digits)) {
    digits <- .islh_check_digits(digits)
  }
  big_mark <- .islh_check_big_mark(big_mark)
  sign <- .islh_check_flag(sign, "sign")

  value <- x * scale
  places <- if (is.null(digits)) {
    ifelse(abs(.islh_round_half_up(value, 1)) < 10, 1L, 0L)
  } else {
    rep(digits, length(value))
  }
  out <- rep(NA_character_, length(value))
  for (d in unique(places[!is.na(value)])) {
    at <- !is.na(value) & places == d
    out[at] <- .islh_format_number(value[at], d, big_mark)
  }
  if (is.null(digits)) {
    zero <- !is.na(value) & value == 0
    out[zero] <- "0"
  }
  if (sign) {
    positive <- !is.na(out) & .islh_round_half_up(value, places) > 0
    out[positive] <- paste0("+", out[positive])
  }
  # Indexing rather than ifelse() keeps a zero-length result character.
  ok <- !is.na(out)
  out[ok] <- paste0(out[ok], "%")
  out
}

# Percentage axis labels: the fewest decimal places, up to 3, that write
# every tick exactly, the same for all ticks. Ticks at 0, 0.5% and 1% read
# "0.0%", "0.5%" and "1.0%" rather than "0%", "1%" and "1%".
.islh_pct_axis <- function(x) {
  value <- x[!is.na(x)] * 100
  digits <- 0L
  while (
    digits < 3L &&
      any(abs(value * 10^digits - round(value * 10^digits)) > 1e-6)
  ) {
    digits <- digits + 1L
  }
  islh_label_pct(x, digits = digits)
}

# Rounds halves away from zero, as Excel does. The small allowance absorbs
# binary representation error, so 1.005 * 100, stored as 100.49999999999999,
# still rounds to 101, and is far too small to move a real value such as
# 0.49999999. islandepi rounds its callout phrases the same way; keep the two
# in step.
.islh_round_half_up <- function(x, digits) {
  m <- 10^digits
  scaled <- abs(x) * m
  allowance <- 1e-12 * pmax(1, scaled)
  out <- sign(x) * floor(scaled + 0.5 + allowance) / m
  # Negative values that round to zero would print as "-0.0".
  out[!is.na(out) & out == 0] <- 0
  out
}

.islh_format_number <- function(x, digits, big_mark) {
  out <- rep(NA_character_, length(x))
  ok <- !is.na(x)
  if (any(ok)) {
    # Adding separators is by far the slowest step, so each distinct value is
    # written once, and only values that need a separator get that treatment.
    value <- .islh_round_half_up(x[ok], digits)
    distinct <- unique(value)
    text <- formatC(distinct, format = "f", digits = digits)
    large <- abs(distinct) >= 1000
    if (nzchar(big_mark) && any(large)) {
      text[large] <- formatC(
        distinct[large],
        format = "f",
        digits = digits,
        big.mark = big_mark
      )
    }
    out[ok] <- text[match(value, distinct)]
  }
  out
}

.islh_check_label_values <- function(x, call = rlang::caller_env()) {
  if (!is.numeric(x) || is.factor(x)) {
    .islh_abort("{.arg x} must be numeric.", call = call)
  }
  if (any(is.infinite(x))) {
    .islh_abort("{.arg x} must not contain infinite values.", call = call)
  }
  as.numeric(x)
}

.islh_check_digits <- function(x, call = rlang::caller_env()) {
  if (
    !is.numeric(x) ||
      length(x) != 1L ||
      is.na(x) ||
      x != round(x) ||
      x < 0 ||
      x > 6
  ) {
    .islh_abort(
      "{.arg digits} must be one whole number from 0 to 6.",
      call = call
    )
  }
  as.integer(x)
}

.islh_check_big_mark <- function(x, call = rlang::caller_env()) {
  if (!is.character(x) || length(x) != 1L || is.na(x)) {
    .islh_abort(
      "{.arg big_mark} must be one string, such as {.val ,} or {.val }.",
      call = call
    )
  }
  x
}
