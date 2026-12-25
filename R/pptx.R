#' Place a saved figure on a PowerPoint slide at its own size
#'
#' Puts a PNG saved with [islh_save_plot()] on the current slide of a
#' PowerPoint deck opened with officer, at the size it was made. Nobody has to
#' resize images by hand, so text stays the size the preset chose.
#'
#' Name a `frame` to place the figure in it: a placeholder in the slide's
#' layout, such as `"Content Placeholder 2"`, or a shape already on the slide.
#' The figure is centred in the frame. Or give `left` and `top` in inches
#' from the slide's top left corner.
#'
#' The figure is never stretched to fill the frame. When it is larger than
#' the frame or runs off the slide, a warning says so and names the preset to
#' use instead.
#'
#' @param x A presentation from [officer::read_pptx()], with a slide added.
#' @param image Path to a PNG saved with [islh_save_plot()].
#' @param frame Name of a placeholder or shape to centre the figure in. See
#'   [officer::layout_properties()] for a template's placeholder names.
#' @param left,top Position of the figure's top left corner, in inches. Used
#'   when `frame` is `NULL`.
#' @param layout Layout to look up `frame` in. Defaults to the current
#'   slide's layout.
#' @param alt Alternative text for screen readers: say what the figure shows,
#'   as its title would.
#'
#' @return `x`, with the figure added to its current slide, invisibly, so
#'   calls can be piped.
#'
#' @seealso [islh_pptx_deck()] to build a whole deck from a list of figures.
#'
#' @examples
#' \dontshow{.islh_example_font <- get0("font", getFromNamespace(".islh_state", "islandbrand"), inherits = FALSE)
#' assign("font", "", envir = getFromNamespace(".islh_state", "islandbrand"))}
#' if (requireNamespace("officer", quietly = TRUE) &&
#'   requireNamespace("ragg", quietly = TRUE)) {
#'   figure <- tempfile(fileext = ".png")
#'   islh_save_plot(figure, islh_example_plot(), preset = "half_width")
#'
#'   deck <- officer::read_pptx()
#'   deck <- officer::add_slide(deck, layout = "Title and Content")
#'   deck <- islh_pptx_place(
#'     deck,
#'     figure,
#'     frame = "Content Placeholder 2",
#'     alt = "Encounters by program"
#'   )
#'
#'   path <- tempfile(fileext = ".pptx")
#'   print(deck, target = path)
#'   unlink(c(figure, path))
#' }
#' \dontshow{if (is.null(.islh_example_font)) rm("font", envir = getFromNamespace(".islh_state", "islandbrand")) else assign("font", .islh_example_font, envir = getFromNamespace(".islh_state", "islandbrand")); rm(.islh_example_font)}
#'
#' @export
islh_pptx_place <- function(
  x,
  image,
  frame = NULL,
  left = NULL,
  top = NULL,
  layout = NULL,
  alt = ""
) {
  .islh_require("officer", "placing figures on PowerPoint slides")
  if (!inherits(x, "rpptx")) {
    .islh_abort(
      "{.arg x} must be a presentation from {.fn officer::read_pptx}."
    )
  }
  if (length(x) == 0L) {
    .islh_abort(c(
      "{.arg x} has no slides.",
      i = "Add one with {.fn officer::add_slide} first."
    ))
  }
  if (!is.character(image) || length(image) != 1L || is.na(image)) {
    .islh_abort("{.arg image} must be one file path.")
  }
  if (!file.exists(image)) {
    .islh_abort("{.file {image}} does not exist.")
  }
  .islh_check_label(frame, "frame")
  .islh_check_label(layout, "layout")
  if (!is.character(alt) || length(alt) != 1L || is.na(alt)) {
    .islh_abort("{.arg alt} must be one string.")
  }

  size <- .islh_png_size(image)
  slide <- officer::slide_size(x)
  # cli reads "{." as a style, so sizes are written out before the messages.
  fig_w <- .islh_inches(size$width)
  fig_h <- .islh_inches(size$height)

  if (!is.null(frame)) {
    if (!is.null(left) || !is.null(top)) {
      .islh_abort("Give {.arg frame} or {.arg left} and {.arg top}, not both.")
    }
    box <- .islh_pptx_frame(x, frame, layout)
    left <- box$left + (box$width - size$width) / 2
    top <- box$top + (box$height - size$height) / 2
    if (
      size$width > box$width * 1.02 ||
        size$height > box$height * 1.02
    ) {
      box_w <- .islh_inches(box$width)
      box_h <- .islh_inches(box$height)
      preset <- .islh_preset_for(box$width, box$height)
      .islh_warn(c(
        "The figure is {fig_w} by {fig_h} inches, larger than the
         {.val {frame}} frame ({box_w} by {box_h}).",
        i = if (is.null(preset)) {
          "It is placed at its own size. Save it with {.arg width} and
           {.arg height} to fit the frame."
        } else {
          "It is placed at its own size. Save it with
           {.code preset = \"{preset}\"}, which fits the frame, or with
           {.arg width} and {.arg height}."
        }
      ))
    }
  } else {
    if (is.null(left) || is.null(top)) {
      .islh_abort("Give {.arg frame}, or both {.arg left} and {.arg top}.")
    }
    left <- .islh_check_offset(left, "left")
    top <- .islh_check_offset(top, "top")
  }

  if (
    left < -0.01 ||
      top < -0.01 ||
      left + size$width > slide$width + 0.01 ||
      top + size$height > slide$height + 0.01
  ) {
    slide_w <- .islh_inches(slide$width)
    slide_h <- .islh_inches(slide$height)
    .islh_warn(c(
      "The figure runs off the slide.",
      i = "The slide is {slide_w} by {slide_h} inches; the figure is
           {fig_w} by {fig_h}."
    ))
  }

  x <- officer::ph_with(
    x,
    value = officer::external_img(
      image,
      width = size$width,
      height = size$height,
      alt = .islh_officer_alt(alt)
    ),
    location = officer::ph_location(
      left = left,
      top = top,
      width = size$width,
      height = size$height
    ),
    use_loc_size = TRUE
  )
  invisible(x)
}

# Width and height in inches of a PNG, from its pixel size and the
# resolution recorded in its pHYs chunk. islh_save_plot() always records it;
# without it, the size a program shows the image at is a guess.
.islh_png_size <- function(path, call = rlang::caller_env()) {
  bytes <- readBin(path, "raw", n = file.size(path))
  signature <- as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a))
  if (length(bytes) < 33L || !identical(bytes[1:8], signature)) {
    .islh_abort("{.file {path}} is not a PNG file.", call = call)
  }
  read_int <- function(at) {
    readBin(bytes[at:(at + 3L)], "integer", size = 4L, endian = "big")
  }
  pixels <- c(read_int(17L), read_int(21L))
  if (anyNA(pixels) || any(pixels <= 0)) {
    .islh_abort("{.file {path}} is not a readable PNG file.", call = call)
  }

  # Walk the chunks to find pHYs, which comes before the image data. A chunk
  # is a 4-byte length, a 4-byte type, its data and a 4-byte checksum. A
  # damaged file stops the walk rather than sending it backwards or past the
  # end: lengths above 2^31 read as negative, and a type holding a zero byte
  # cannot be a chunk name.
  at <- 9L
  per_metre <- NULL
  while (at + 7L <= length(bytes)) {
    len <- read_int(at)
    # Doubles, so a huge length in a damaged file cannot overflow to NA.
    if (
      is.na(len) ||
        len < 0L ||
        as.numeric(at) + 11 + as.numeric(len) > length(bytes)
    ) {
      break
    }
    type_bytes <- bytes[(at + 4L):(at + 7L)]
    if (any(type_bytes == as.raw(0L))) {
      break
    }
    type <- rawToChar(type_bytes)
    if (type == "pHYs" && len >= 9L) {
      unit <- as.integer(bytes[at + 16L])
      if (identical(unit, 1L)) {
        per_metre <- c(read_int(at + 8L), read_int(at + 12L))
      }
      break
    }
    if (type %in% c("IDAT", "IEND")) {
      break
    }
    at <- at + 12L + len
  }
  if (is.null(per_metre) || anyNA(per_metre) || any(per_metre <= 0)) {
    .islh_abort(
      c(
        "{.file {path}} does not record its size in inches.",
        i = "Save it with {.fn islh_save_plot}, which does."
      ),
      call = call
    )
  }
  inches <- pixels / (per_metre * 0.0254)
  list(width = inches[1], height = inches[2])
}

# Where a frame sits: a shape on the current slide, or a placeholder in a
# layout.
.islh_pptx_frame <- function(x, frame, layout, call = rlang::caller_env()) {
  # A layout the caller names is looked up in that layout only. Otherwise a
  # shape on the slide comes first, then the current slide's layout.
  if (is.null(layout)) {
    on_slide <- officer::slide_summary(x)
    hit <- on_slide[!is.na(on_slide$ph_label) & on_slide$ph_label == frame, ]
    if (nrow(hit) > 1L) {
      .islh_abort(
        c(
          "The slide has {nrow(hit)} shapes called {.val {frame}}.",
          i = "Rename them in PowerPoint, or place the figure with
               {.arg left} and {.arg top}."
        ),
        call = call
      )
    }
    if (nrow(hit) == 1L) {
      return(.islh_pptx_box(hit))
    }
  }
  named <- !is.null(layout)
  if (!named) {
    layout <- .islh_pptx_current_layout(x)
  }
  props <- officer::layout_properties(x)
  if (!is.null(layout)) {
    if (named && !layout %in% props$name) {
      .islh_abort(
        c(
          "The template has no layout called {.val {layout}}.",
          i = "Layouts: {.val {unique(props$name)}}."
        ),
        call = call
      )
    }
    props <- props[props$name == layout, , drop = FALSE]
  }
  hit <- props[!is.na(props$ph_label) & props$ph_label == frame, ]
  positions <- unique(round(hit[c("offx", "offy", "cx", "cy")], 3))
  if (nrow(positions) > 1L) {
    message <- if (length(unique(hit$name)) > 1L) {
      c(
        "Layouts {.val {unique(hit$name)}} each have a {.val {frame}}
         placeholder, in different places.",
        i = "Name the layout with {.arg layout}."
      )
    } else {
      c(
        "Layout {.val {hit$name[1]}} has more than one {.val {frame}}
         placeholder, in different places.",
        i = "Rename them in the template, or place the figure with
             {.arg left} and {.arg top}."
      )
    }
    .islh_abort(message, call = call)
  }
  if (nrow(hit) == 0L) {
    .islh_abort(
      c(
        "No placeholder or shape is called {.val {frame}}.",
        i = "See the names with {.code officer::layout_properties(x)}."
      ),
      call = call
    )
  }
  .islh_pptx_box(hit)
}

.islh_pptx_box <- function(hit) {
  list(
    left = hit$offx[1],
    top = hit$offy[1],
    width = hit$cx[1],
    height = hit$cy[1]
  )
}

# The largest save preset that fits a frame, to name in a warning.
.islh_preset_for <- function(width, height) {
  sizes <- vapply(.islh_save_presets, function(p) p[["width"]], numeric(1))
  heights <- vapply(.islh_save_presets, function(p) p[["height"]], numeric(1))
  fits <- sizes <= width * 1.02 & heights <= height * 1.02
  if (!any(fits)) {
    return(NULL)
  }
  area <- sizes * heights
  names(.islh_save_presets)[fits][which.max(area[fits])]
}

# The current slide's layout name. officer has no exported accessor, so this
# asks its slide object for the layout's file and looks the name up. It gives
# NULL, meaning any layout, if that fails.
.islh_pptx_current_layout <- function(x) {
  tryCatch(
    {
      file <- x$slide$get_slide(x$cursor)$layout_name()
      layouts <- x$slideLayouts$get_metadata()
      name <- layouts$name[match(file, layouts$filename)]
      if (length(name) == 1L && !is.na(name)) name else NULL
    },
    error = function(cnd) NULL
  )
}

.islh_check_offset <- function(x, arg, call = rlang::caller_env()) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || !is.finite(x)) {
    .islh_abort("{.arg {arg}} must be one number of inches.", call = call)
  }
  as.numeric(x)
}

.islh_inches <- function(x) {
  formatC(x, format = "f", digits = 2)
}

# Text that is safe inside a slide's XML.
.islh_escape_xml <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub("\"", "&quot;", x, fixed = TRUE)
}

# Before 0.7.9, officer stopped with an error when alternative text held an
# `&`, a `<` or a double quotation mark. Newer versions escape it themselves,
# and would do so twice if it were done here too.
.islh_officer_alt <- function(
  alt,
  version = utils::packageVersion("officer")
) {
  if (version < "0.7.9") .islh_escape_xml(alt) else alt
}
