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
      .islh_warn(c(
        "The figure is {fig_w} by {fig_h} inches, larger than the
         {.val {frame}} frame ({box_w} by {box_h}).",
        i = "It is placed at its own size. Save it with a smaller preset, or
             with {.arg width} and {.arg height} to fit the frame."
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

  officer::ph_with(
    x,
    value = officer::external_img(
      image,
      width = size$width,
      height = size$height,
      alt = alt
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

  # Walk the chunks to find pHYs, which comes before the image data.
  at <- 9L
  per_metre <- NULL
  while (at + 7L <= length(bytes)) {
    len <- read_int(at)
    type <- rawToChar(bytes[(at + 4L):(at + 7L)])
    if (type == "pHYs" && len >= 9L) {
      unit <- as.integer(bytes[at + 16L])
      if (unit == 1L) {
        per_metre <- c(read_int(at + 8L), read_int(at + 12L))
      }
      break
    }
    if (type %in% c("IDAT", "IEND")) {
      break
    }
    at <- at + 12L + len
  }
  if (is.null(per_metre) || any(per_metre <= 0)) {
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
  on_slide <- officer::slide_summary(x)
  hit <- on_slide[!is.na(on_slide$ph_label) & on_slide$ph_label == frame, ]
  if (nrow(hit) == 0L) {
    if (is.null(layout)) {
      layout <- .islh_pptx_current_layout(x)
    }
    props <- officer::layout_properties(x)
    if (!is.null(layout)) {
      props <- props[props$name == layout, , drop = FALSE]
    }
    hit <- props[!is.na(props$ph_label) & props$ph_label == frame, ]
    positions <- unique(round(hit[c("offx", "offy", "cx", "cy")], 3))
    if (nrow(positions) > 1L) {
      .islh_abort(
        c(
          "Layouts {.val {unique(hit$name)}} each have a {.val {frame}}
           placeholder, in different places.",
          i = "Name the layout with {.arg layout}."
        ),
        call = call
      )
    }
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
  list(
    left = hit$offx[1],
    top = hit$offy[1],
    width = hit$cx[1],
    height = hit$cy[1]
  )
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
