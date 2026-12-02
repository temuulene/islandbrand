#' @keywords internal
#' @importFrom rlang .data
#' @importFrom utils packageVersion
"_PACKAGE"

# Column names used inside `ggplot2::aes()` in the example and gallery
# helpers, and as default column names in the slide figures, such as
# `islh_trend_plot(x = period)`. They are evaluated in the data, not in the
# package namespace, but R CMD check cannot tell the difference.
utils::globalVariables(c(
  "age_group",
  "area",
  "category",
  "cyl",
  "mpg",
  "period",
  "season",
  "season_week",
  "sex",
  "value",
  "wt",
  "x",
  "y"
))
