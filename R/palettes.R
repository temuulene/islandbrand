.islh_pal_qualitative <- function(n, reverse = FALSE) {
  n <- .islh_check_count(n, "n", call = NULL)

  values <- c(
    islh_hex("blue", 35),
    islh_hex("thistle", 60),
    islh_hex("fern", 40),
    islh_hex("cedar", 60),
    islh_hex("grey", 45)
  )

  if (n > length(values)) {
    .islh_abort(
      c(
        "The Island Health qualitative palette supports at most 5 categories.",
        i = "Collapse categories, use facets, or add a non-colour cue."
      ),
      call = NULL
    )
  }

  colours <- values[seq_len(n)]

  if (isTRUE(reverse)) {
    colours <- rev(colours)
  }

  colours
}

# Ordinal scales stay within one colour family because lightness carries the
# order. Values are kept at 70 or darker for graphic contrast on white.
#
# Fills can also run through two families, for the six or seven classes that
# one hue cannot keep apart. Lines cannot: the light end is too pale on white.
.islh_pal_ordinal <- function(
  n,
  family = "blue",
  reverse = FALSE,
  fill = FALSE
) {
  n <- .islh_check_count(n, "n", call = NULL)

  if (length(family) == 2L) {
    return(.islh_pal_ordinal_pair(n, family = family, reverse = reverse))
  }

  values <- switch(
    as.character(n),
    "1" = 50,
    "2" = c(25, 60),
    "3" = c(20, 45, 70),
    "4" = c(20, 40, 55, 70),
    "5" = c(15, 30, 45, 60, 70),
    .islh_abort(
      if (fill && n <= 7L) {
        c(
          "One colour family supports at most 5 ordered classes, not {n}.",
          i = "Use {.code family = c(\"fern\", \"blue\")} for 6 or 7 classes,
               or combine classes."
        )
      } else {
        c(
          "The Island Health ordinal palette supports at most
           {if (fill) 7 else 5} categories.",
          i = "Combine some of the classes, or give each group its own panel
               with {.fn ggplot2::facet_wrap}."
        )
      },
      call = NULL
    )
  )

  colours <- islh_hex(family, values)

  if (isTRUE(reverse)) {
    colours <- rev(colours)
  }

  colours
}

# Light classes in the first family, dark classes in the second. Neighbouring
# steps are at least 10 points of CIE lightness apart, so the order holds in
# greyscale and for colour-blind readers.
.islh_pal_ordinal_pair <- function(n, family, reverse = FALSE) {
  steps <- switch(
    as.character(n),
    "1" = list(60, NULL),
    "2" = list(75, 35),
    "3" = list(c(90, 60), 30),
    "4" = list(c(90, 65), c(45, 25)),
    "5" = list(c(90, 75, 60), c(40, 25)),
    "6" = list(c(90, 75, 60), c(45, 35, 20)),
    "7" = list(c(90, 75, 60), c(50, 40, 30, 20)),
    .islh_abort(
      c(
        "The Island Health ordinal palette supports at most 7 classes, not
         {n}.",
        i = "Combine classes. Readers cannot match more colours to a legend."
      ),
      call = NULL
    )
  )

  colours <- c(
    islh_hex(family[[1]], steps[[1]]),
    if (length(steps[[2]]) > 0L) islh_hex(family[[2]], steps[[2]])
  )

  if (isTRUE(reverse)) {
    colours <- rev(colours)
  }

  colours
}

# One family for any ordinal scale, or one of the two tested pairs for a fill.
.islh_check_ordinal_family <- function(
  family,
  fill = FALSE,
  call = rlang::caller_env()
) {
  if (!is.character(family) || !length(family) %in% 1:2 || anyNA(family)) {
    .islh_abort(
      "{.arg family} must be {if (fill) 'one or two' else 'one'}
       colour-family name{if (fill) 's'}.",
      call = call
    )
  }
  family <- tolower(family)
  if (length(family) == 1L) {
    return(family)
  }
  if (!fill) {
    .islh_abort(
      c(
        "{.arg family} must be one colour-family name for lines and points.",
        i = "The light end of a colour pair is too pale to see on white. Use a
             pair with
             {.fn scale_fill_islh_ordinal}."
      ),
      call = call
    )
  }
  if (!family[[1]] %in% c("fern", "cedar") || family[[2]] != "blue") {
    .islh_abort(
      c(
        "{.code family = c({.val {family[[1]]}}, {.val {family[[2]]}})} is not
         a colour pair this scale offers.",
        i = "Use {.code c(\"fern\", \"blue\")} or
             {.code c(\"cedar\", \"blue\")}. The light colour comes first."
      ),
      call = call
    )
  }
  family
}


# Colour for unknown, missing, or not-recorded categories.
#
# These three were top-level constants in the script. In a package that makes
# the built value depend on file collation order, so each is a function with a
# session cache instead.
.islh_unknown <- function() {
  if (is.null(.islh_state$unknown)) {
    .islh_state$unknown <- islh_hex("grey", 70)
  }
  .islh_state$unknown
}

# Sequential palette for map bins, ordered from lower to higher values. The
# five steps fall roughly 10 points of CIE lightness apart, so the ramp still
# reads in greyscale and for colour-blind readers.
.islh_pal_map <- function() {
  if (is.null(.islh_state$pal_map)) {
    .islh_state$pal_map <- islh_hex("blue", c(70, 60, 50, 40, 25))
  }
  .islh_state$pal_map
}

# Colour for areas with no data on a map.
#
# `.islh_unknown()` is grey 70, which prints at the same lightness as the
# lightest map bin. On a choropleth that makes an area with no data
# indistinguishable from the lowest band in greyscale, so maps use a much
# lighter grey and leave the darker one to categorical scales.
.islh_map_missing <- function() {
  if (is.null(.islh_state$map_missing)) {
    .islh_state$map_missing <- islh_hex("grey", 90)
  }
  .islh_state$map_missing
}

# Conventional status colours from the brand standard. Keep their meanings
# intact and pair colour with a label, icon, shape, or other non-colour cue.
.islh_pal_signal <- function() {
  if (is.null(.islh_state$pal_signal)) {
    .islh_state$pal_signal <- c(
      success = islh_brand("success"),
      warning = islh_brand("warning"),
      danger = islh_brand("danger")
    )
  }
  .islh_state$pal_signal
}
