# Standard output sizes. The PHS presets match the picture frames of the
# population health status update deck, a 20 by 11.25 inch canvas: one and a
# half times a standard 13.33 by 7.5 inch slide. Scaling text, lines and points
# by 1.75 on the figure frames brings default 13-point base text to about 23
# points (tick labels around 21 points) while leaving room for 14-area layouts
# on `phs_wide`. The compact 4 by 2.5 inch callout tile uses 1.65 so headline
# numbers print around 52 points with generous room for wrapped notes.
.islh_save_presets <- list(
  report = c(width = 6.5, height = 4.2, dpi = 300, text_scale = 1),
  slide = c(width = 10, height = 5.625, dpi = 192, text_scale = 1),
  half_width = c(width = 3.15, height = 3.5, dpi = 300, text_scale = 1),
  phs_wide = c(width = 13, height = 6, dpi = 200, text_scale = 1.75),
  phs_half = c(width = 10, height = 6, dpi = 200, text_scale = 1.75),
  phs_third = c(width = 6.5, height = 6, dpi = 200, text_scale = 1.75),
  phs_callout = c(width = 4, height = 2.5, dpi = 200, text_scale = 1.65)
)

#' Save an Island Health plot with a standard size
#'
#' Saves a PNG at one of the standard sizes. The file records its own size,
#' so PowerPoint and Word place it at the size it was made: insert it at 100%
#' and never stretch it. Stretching changes the text size and can distort it.
#'
#' @section Presets:
#'
#' | Preset | Size (inches) | Use |
#' |---|---|---|
#' | `"report"` | 6.5 × 4.2 | Full text width of a Word or HTML report |
#' | `"slide"` | 10 × 5.625 | A standard 13.33-inch slide |
#' | `"half_width"` | 3.15 × 3.5 | One of two figures side by side in a report |
#' | `"phs_wide"` | 13 × 6 | Wide frame of the PHS update deck |
#' | `"phs_half"` | 10 × 6 | Half-slide frame of the PHS update deck |
#' | `"phs_third"` | 6.5 × 6 | Third-slide frame of the PHS update deck |
#' | `"phs_callout"` | 4 × 2.5 | A number tile from [islh_stat_callout()] |
#'
#' The population health status (PHS) update deck uses a 20 by 11.25 inch
#' canvas, one and a half times a standard slide. Its figure presets draw text,
#' lines and points 1.75 times larger (`text_scale = 1.75`), so a figure made
#' with the default `theme_islh(base_size = 13)` shows base text around 23
#' points and tick labels around 21 points on that canvas while keeping dense
#' 14-area layouts uncrowded. `"phs_callout"` uses `text_scale = 1.65`. Pass a
#' larger `text_scale` (such as `2.0`) on simpler figures if you want even
#' larger labels. A figure made for a report needs no changes: save it again
#' with a PHS preset.
#'
#' @param filename Output PNG filename.
#' @param plot Plot to save.
#' @param preset Standard output size. See the presets section.
#' @param width,height Optional size overrides in inches.
#' @param dpi Optional resolution override.
#' @param text_scale Optional override for how much larger text, lines and
#'   points are drawn than the theme sets, such as `2.0`. Each preset has its
#'   own default: 1, 1.75 for the PHS figure presets, and 1.65 for
#'   `"phs_callout"`.
#' @param bg Background colour.
#' @param ... Additional arguments passed to `ggplot2::ggsave()`.
#'
#' @return The filename, invisibly.
#'
#' @examples
#' \dontshow{.islh_example_font <- get0("font", getFromNamespace(".islh_state", "islandbrand"), inherits = FALSE)
#' assign("font", "", envir = getFromNamespace(".islh_state", "islandbrand"))}
#' if (requireNamespace("ragg", quietly = TRUE)) {
#'   path <- tempfile(fileext = ".png")
#'   islh_save_plot(path, islh_example_plot(), preset = "half_width")
#'
#'   # The same figure for the half-slide frame of the PHS update deck.
#'   islh_save_plot(path, islh_example_plot(), preset = "phs_half")
#'   saved <- file.exists(path)
#'   unlink(path)
#'   saved
#' }
#' \dontshow{if (is.null(.islh_example_font)) rm("font", envir = getFromNamespace(".islh_state", "islandbrand")) else assign("font", .islh_example_font, envir = getFromNamespace(".islh_state", "islandbrand")); rm(.islh_example_font)}
#'
#' @export
islh_save_plot <- function(
  filename,
  plot = ggplot2::last_plot(),
  preset = c(
    "report",
    "slide",
    "half_width",
    "phs_wide",
    "phs_half",
    "phs_third",
    "phs_callout"
  ),
  width = NULL,
  height = NULL,
  dpi = NULL,
  text_scale = NULL,
  bg = "white",
  ...
) {
  .islh_require("ragg", "saving standard Island Health plot files")
  preset <- match.arg(preset)

  if (!is.character(filename) || length(filename) != 1L || is.na(filename)) {
    .islh_abort("{.arg filename} must be one file path.")
  }
  if (tolower(tools::file_ext(filename)) != "png") {
    .islh_abort("{.arg filename} must end in {.file .png}.")
  }
  if ("scaling" %in% names(list(...))) {
    .islh_abort(c(
      "{.arg scaling} is set by {.fn islh_save_plot}.",
      i = "Use {.arg text_scale} to draw text larger or smaller."
    ))
  }

  settings <- .islh_save_presets[[preset]]

  width <- .islh_check_dimension(
    if (is.null(width)) settings[["width"]] else width,
    "width"
  )
  height <- .islh_check_dimension(
    if (is.null(height)) settings[["height"]] else height,
    "height"
  )
  dpi <- .islh_check_dpi(if (is.null(dpi)) settings[["dpi"]] else dpi)
  text_scale <- .islh_check_text_scale(
    if (is.null(text_scale)) settings[["text_scale"]] else text_scale
  )

  .islh_check_layout_width(plot, width, text_scale)
  .islh_check_layout_height(plot, height, text_scale)

  ggplot2::ggsave(
    filename = filename,
    plot = plot,
    device = ragg::agg_png,
    width = width,
    height = height,
    units = "in",
    dpi = dpi,
    bg = bg,
    scaling = text_scale,
    ...
  )

  invisible(filename)
}

# Slide figures record the width they were laid out for. Saved much
# narrower, at the same text size, their labels and panels collide, so say so
# and say what width would fit.
.islh_check_layout_width <- function(plot, width, text_scale) {
  needed <- attr(plot, "islh_layout_width", exact = TRUE)
  if (!is.numeric(needed) || length(needed) != 1L || !is.finite(needed)) {
    return(invisible(TRUE))
  }
  available <- width * 72 / text_scale
  if (available < 0.8 * needed) {
    minimum <- needed * 0.8 * text_scale / 72
    inches <- formatC(minimum, format = "f", digits = 1)
    # Name the narrowest preset at the same text size that is wide enough,
    # so a report figure is pointed to a report size and a deck figure to a
    # deck size.
    presets <- .islh_save_presets
    fits <- vapply(
      presets,
      function(p) {
        isTRUE(all.equal(p[["text_scale"]], text_scale)) &&
          p[["width"]] >= minimum
      },
      logical(1)
    )
    suggestion <- if (any(fits)) {
      widths <- vapply(presets[fits], function(p) p[["width"]], numeric(1))
      paste0(
        " such as with {.code preset = \"",
        names(widths)[which.min(widths)],
        "\"},"
      )
    } else {
      ""
    }
    .islh_warn(c(
      "This figure needs more width than this size gives it, so its labels
       or panels may collide.",
      i = paste0(
        "Save it at least {inches} inches wide at this text size,",
        suggestion,
        " or use a simpler layout."
      )
    ))
  }
  invisible(TRUE)
}

# The height in points a crowded figure needs, counting its title when it has
# one, or NULL when it suits any height.
.islh_height_needed <- function(plot) {
  needed <- attr(plot, "islh_layout_height", exact = TRUE)
  if (!is.numeric(needed) || length(needed) != 2L || anyNA(needed)) {
    return(NULL)
  }
  has_title <- !is.na(.islh_plot_title(plot))
  needed[["body"]] + has_title * needed[["title"]]
}

# The same for height: 14 areas in rows need smaller text on a short figure,
# or their names print over each other.
.islh_check_layout_height <- function(plot, height, text_scale) {
  needed <- .islh_height_needed(plot)
  if (is.null(needed) || height * 72 / text_scale >= 0.8 * needed) {
    return(invisible(TRUE))
  }
  taller <- formatC(needed * text_scale / 72, format = "f", digits = 1)
  smaller <- floor(10 * height * 72 / needed) / 10
  .islh_warn(c(
    "This figure needs more height than this size gives it, so its labels may
     overlap.",
    i = if (smaller >= 1) {
      "Save it with {.code text_scale = {smaller}} for smaller text, or
       {taller} inches tall."
    } else {
      "Save it {taller} inches tall, or show fewer areas."
    }
  ))
  invisible(TRUE)
}

# How much larger the device draws text, lines and points. Below a half the
# text is unreadable at any size, and above 4 a 13-point base becomes a
# headline.
.islh_check_text_scale <- function(x, call = rlang::caller_env()) {
  if (
    !is.numeric(x) ||
      length(x) != 1L ||
      is.na(x) ||
      !is.finite(x) ||
      x < 0.5 ||
      x > 4
  ) {
    .islh_abort(
      c(
        "{.arg text_scale} must be one number from 0.5 to 4.",
        i = "It multiplies text, line and point sizes: 1.5 draws them half as
             large again."
      ),
      call = call
    )
  }
  as.numeric(x)
}
