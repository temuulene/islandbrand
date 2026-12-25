# Layouts islh_pptx_deck() looks for when none is named, best first: the
# Island Health template's chart layout, whose titles are bold, then the ones
# every Office template has.
.islh_deck_layouts <- c(
  "Text + Chart",
  "Title and Content",
  "Title Only"
)

#' Describe one slide of a deck
#'
#' Puts together what goes on one slide for [islh_pptx_deck()]: a figure, the
#' key message as the title, and, beside the figure, number callouts and a
#' short message. Nothing is drawn until the deck is built, so there are no
#' sizes or positions to work out.
#'
#' The layout follows from what you give:
#'
#' | You give | The slide shows |
#' |---|---|
#' | One figure | The figure across the whole slide |
#' | Two figures | The figures side by side |
#' | A `message` | The message in a box across the bottom |
#' | A `callout` | The callout in a column on the right |
#' | Both | The callout on the right, with the message below it |
#'
#' @param figure A plot, or a list of two plots to show side by side. The
#'   file name of a figure saved with [islh_save_plot()] also works, such as
#'   `"figures/trend.png"`. It is placed at the size it was saved.
#' @param title The slide's title: the key message, such as "Island Health
#'   stays above BC". Without it, the figure's own title moves to the slide.
#'   With two figures, give a title here; each figure keeps its own above it.
#' @param subtitle Optional line under the title that says what the figure
#'   measures, such as "Rate per 100,000 people, 2015 to 2024".
#' @param message Optional short message in plain language, in a coloured
#'   box. Say what the title does not, such as why it matters.
#' @param callout Optional number tile from [islh_stat_callout()], or a list of
#'   two. The deck writes the tile's words and number as text in a light blue
#'   box, sized to fit, so changes made to the tile with `+` do not carry over.
#' @param section Optional name of the section the slide belongs to, written
#'   small at the bottom right, beside the slide number.
#' @param notes Optional speaker notes. Give several strings for several
#'   paragraphs, such as a short script and then the data sources.
#' @param alt Optional alternative text for screen readers, one for each
#'   figure: say what the figure shows. Without it, the plot's
#'   `labs(alt = )` is used, and then its title.
#'
#' @return A slide to put in the list you give to [islh_pptx_deck()].
#'
#' @seealso [islh_pptx_deck()], which has a full example.
#'
#' @examples
#' trends <- islh_example_trends()
#' both <- subset(trends, area %in% c("Island Health", "British Columbia"))
#'
#' islh_slide(
#'   islh_trend_plot(both),
#'   title = "Island Health stays above the provincial rate",
#'   subtitle = "Rate per 100,000 people, 2015 to 2024",
#'   message = "The gap has not closed in ten years.",
#'   callout = islh_stat_callout(
#'     534.4,
#'     reference = 448.4,
#'     direction = "higher",
#'     label = "Island Health, 2024",
#'     reference_label = "BC",
#'     highlight = "difference"
#'   ),
#'   section = "Population health overview"
#' )
#'
#' @export
islh_slide <- function(
  figure,
  title = NULL,
  subtitle = NULL,
  message = NULL,
  callout = NULL,
  section = NULL,
  notes = NULL,
  alt = NULL
) {
  figures <- .islh_slide_figures(figure)
  n <- length(figures)
  for (arg in c("title", "subtitle", "message", "section")) {
    .islh_check_label(get(arg), arg)
  }

  title <- .islh_one_string(title)
  if (is.na(title) && n == 1L) {
    title <- .islh_plot_title(figures[[1]])
  }
  if (is.na(title)) {
    .islh_abort(c(
      if (n == 1L) {
        "The slide has no title."
      } else {
        "A slide with two figures needs a {.arg title}."
      },
      i = "Give the key message in {.arg title}."
    ))
  }

  if (!is.null(notes) && (!is.character(notes) || anyNA(notes))) {
    .islh_abort("{.arg notes} must be text.")
  }
  if (is.null(alt)) {
    alt <- rep(NA_character_, n)
  }
  if (!is.character(alt) || length(alt) != n) {
    .islh_abort("{.arg alt} must have one string for each figure.")
  }
  for (i in which(is.na(alt))) {
    options <- c(
      .islh_plot_alt(figures[[i]]),
      .islh_plot_title(figures[[i]]),
      title
    )
    alt[i] <- options[!is.na(options)][1]
  }

  subtitle <- .islh_one_string(subtitle)
  message <- .islh_one_string(message)
  section <- .islh_one_string(section)
  structure(
    list(
      figures = figures,
      # A title broken over lines for a figure is one line of text on a slide,
      # which wraps it to its own width.
      title = trimws(gsub("[[:space:]]+", " ", title)),
      subtitle = if (!is.na(subtitle)) subtitle,
      message = if (!is.na(message)) message,
      callouts = .islh_slide_callouts(callout),
      section = if (!is.na(section)) section,
      notes = notes,
      alt = alt
    ),
    class = "islh_slide"
  )
}

#' @export
print.islh_slide <- function(x, ...) {
  n <- length(x$figures)
  n_callouts <- length(x$callouts)
  cli::cli_text("Slide: {.strong {x$title}}")
  cli::cli_bullets(c(
    "*" = "{n} figure{?s}",
    "*" = if (n_callouts > 0L) "{n_callouts} callout{?s}",
    "*" = if (!is.null(x$message)) "Message: {x$message}",
    "*" = if (!is.null(x$section)) "Section: {x$section}",
    "*" = if (!is.null(x$notes)) "Speaker notes"
  ))
  invisible(x)
}

#' Change the look of a deck
#'
#' Every colour, size and width that [islh_pptx_deck()] uses is an argument
#' here, so you can change the look of a whole deck in one place. Leave out
#' anything you want to keep as it is.
#'
#' Sizes are for a standard 13.33-inch slide. On a larger slide, such as the
#' 20-inch canvas of the PHS update, everything grows to match.
#'
#' @param title_size,subtitle_size Text sizes in points.
#' @param message_size Largest text size for messages, in points. Longer
#'   messages use less, down to 16.
#' @param message_colour,callout_colour,footer_colour Box colours. Pick one with
#'   [islh_hex()], or give any colour name or code that R knows. The text on it
#'   turns white or dark, whichever is easier to read.
#' @param column_width Width of the column beside a figure, as a share of the
#'   slide: 0.29 is a little under a third. Beside two figures it is a sixth
#'   narrower.
#' @param margin Space at the left and right edges, in inches.
#' @param footer Show the strip at the bottom with the deck's title, the
#'   section and the slide number? Use `FALSE` to leave it out.
#'
#' @return A style to give to `style` in [islh_pptx_deck()].
#'
#' @seealso [islh_pptx_deck()], which builds the deck.
#'
#' @examples
#' # Green message boxes, larger titles and a wider column.
#' islh_deck_style(
#'   message_colour = islh_hex("fern", 30),
#'   title_size = 34,
#'   column_width = 0.33
#' )
#'
#' @export
islh_deck_style <- function(
  title_size = 30,
  subtitle_size = 18,
  message_size = 26,
  message_colour = islh_hex("thistle", 30),
  callout_colour = islh_hex("blue", 96),
  footer_colour = islh_hex("blue", 20),
  column_width = 0.29,
  margin = 0.6,
  footer = TRUE
) {
  between <- function(x, arg, low, high) {
    if (!is.numeric(x) || length(x) != 1L || is.na(x) || x < low || x > high) {
      .islh_abort(
        "{.arg {arg}} must be one number from {low} to {high}.",
        call = rlang::caller_env(2)
      )
    }
    x
  }
  colour <- function(x, arg) {
    ok <- is.character(x) &&
      length(x) == 1L &&
      !is.na(x) &&
      !inherits(try(grDevices::col2rgb(x), silent = TRUE), "try-error")
    if (!ok) {
      .islh_abort(
        c(
          "{.arg {arg}} must be one colour.",
          i = "Pick one with {.fn islh_hex}, such as
               {.code islh_hex(\"blue\", 30)}."
        ),
        call = rlang::caller_env(2)
      )
    }
    rgb <- grDevices::col2rgb(x) / 255
    grDevices::rgb(rgb[1], rgb[2], rgb[3])
  }
  structure(
    list(
      title_size = between(title_size, "title_size", 16, 60),
      subtitle_size = between(subtitle_size, "subtitle_size", 10, 40),
      message_size = between(message_size, "message_size", 16, 48),
      message_colour = colour(message_colour, "message_colour"),
      callout_colour = colour(callout_colour, "callout_colour"),
      footer_colour = colour(footer_colour, "footer_colour"),
      column_width = between(column_width, "column_width", 0.2, 0.5),
      margin = between(margin, "margin", 0.2, 2),
      footer = .islh_check_flag(footer, "footer")
    ),
    class = "islh_deck_style"
  )
}

#' @export
print.islh_deck_style <- function(x, ...) {
  cli::cli_text("Deck style")
  cli::cli_bullets(stats::setNames(
    paste0(names(x), ": ", vapply(x, format, character(1))),
    rep("*", length(x))
  ))
  invisible(x)
}

# White or dark text, whichever is easier to read on a colour.
.islh_deck_text_on <- function(fill) {
  dark <- islh_hex("blue", 20)
  white <- .islh_contrast_ratio("#FFFFFF", fill)
  if (white >= .islh_contrast_ratio(dark, fill)) "#FFFFFF" else dark
}

#' Build a slide deck from figures
#'
#' Writes a PowerPoint deck from a list of slides, such as the population
#' health status update. Each slide has its key message as the title, one or
#' two figures, boxes beside them for number callouts and a short message, and
#' a footer with the section's name and the slide number.
#' Every figure is drawn at the size of its space, so nothing is stretched and
#' text keeps one size across the deck.
#'
#' Describe each slide with [islh_slide()]. A plot on its own works too, and
#' becomes a slide with the plot's title.
#'
#' Give the function your copy of the Island Health PowerPoint template, which
#' is not part of this package. Any other `.potx` or `.pptx` file works too.
#' The deck takes the template's layouts, colours and fonts. Slides already in
#' the template are left out, and the template file itself is never changed.
#'
#' @section Changing the deck in PowerPoint:
#'
#' Titles, messages, callouts and the footer are ordinary text boxes, so you can
#' edit, move and recolour them in PowerPoint. Figures are pictures: change
#' those in R and build the deck again. Building again replaces edits made in
#' PowerPoint, so finish the figures first.
#'
#' To change colours, sizes or widths on every slide at once, use
#' [islh_deck_style()].
#'
#' @section Text sizes:
#'
#' On a standard 13.33-inch slide, titles are 30 points. A figure's 13-point
#' text is drawn at about 23 points when the figure has the whole slide, 20
#' beside a column and 16 beside another figure. A larger slide gets larger text to match. A long title gets a
#' second line, and the figures are drawn shorter to make room.
#'
#' Messages use one size across the deck, from 26 points down to 16: the
#' largest that the longest message allows. A shorter message makes all of them
#' larger.
#'
#' A crowded figure from this package, such as one with a row for each of the
#' 14 local health areas, gets smaller text so that its labels do not overlap.
#' A message says so when the text falls below 12 points.
#'
#' @param filename Output file, ending in `.pptx`.
#' @param slides A list of slides from [islh_slide()], in order. An item can
#'   also be a plot that has a title.
#' @param template File name of the PowerPoint template, ending in `.potx` or
#'   `.pptx`. If it is not in your RStudio project folder, give the folder too,
#'   such as `"templates/island-health.potx"`.
#' @param deck_title,deck_subtitle Optional text for a title slide at the
#'   start. With no `deck_title`, the deck starts at the first figure. The
#'   title also shows at the bottom left of every slide.
#' @param style Colours, sizes and spacing, from [islh_deck_style()].
#' @param layout Name of the template layout to use for the figure slides.
#'   By default, the first of "Text + Chart" (the Island Health template),
#'   "Title and Content" and "Title Only" that the template has.
#'   A name the template does not have stops with a list of the ones it has.
#' @param text_scale How much larger text, lines and points are drawn than the
#'   theme sets, for every figure. By default this is 1.75, as in the PHS
#'   presets of [islh_save_plot()], or less for a crowded or narrow figure.
#' @param overwrite Replace `filename` if it exists. The default stops
#'   instead, because the deck may hold edits made in PowerPoint.
#'
#' @return `filename`, invisibly.
#'
#' @seealso [islh_pptx_place()] to put one figure on a slide of a deck you are
#'   building with officer.
#'
#' @examples
#' \dontshow{.islh_example_font <- get0("font", getFromNamespace(".islh_state", "islandbrand"), inherits = FALSE)
#' assign("font", "", envir = getFromNamespace(".islh_state", "islandbrand"))}
#' if (requireNamespace("officer", quietly = TRUE) &&
#'   requireNamespace("xml2", quietly = TRUE) &&
#'   requireNamespace("ragg", quietly = TRUE)) {
#'   trends <- islh_example_trends()
#'   both <- subset(trends, area %in% c("Island Health", "British Columbia"))
#'   latest <- subset(trends, period == 2024 & area_level != "LHA")
#'
#'   slides <- list(
#'     islh_slide(
#'       islh_trend_plot(both),
#'       title = "Island Health stays above the provincial rate",
#'       subtitle = "Rate per 100,000 people, 2015 to 2024",
#'       message = "The gap has not closed in ten years.",
#'       callout = islh_stat_callout(
#'         534.4,
#'         reference = 448.4,
#'         direction = "higher",
#'         label = "Island Health, 2024",
#'         reference_label = "BC",
#'         unit = "per 100,000",
#'         highlight = "difference"
#'       ),
#'       section = "Population health overview",
#'       notes = c("Rates dipped in 2020 and 2021.", "Source: simulated data."),
#'       alt = "Two lines, 2015 to 2024. Island Health is above BC every year."
#'     ),
#'     islh_bar_compare(latest, title = "Central Island is highest")
#'   )
#'
#'   # officer's blank template stands in for the Island Health one here.
#'   template <- system.file("template", "template.pptx", package = "officer")
#'
#'   path <- tempfile(fileext = ".pptx")
#'   islh_pptx_deck(
#'     path,
#'     slides,
#'     template = template,
#'     deck_title = "Rates in Island Health"
#'   )
#'   unlink(path)
#' }
#' \dontshow{if (is.null(.islh_example_font)) rm("font", envir = getFromNamespace(".islh_state", "islandbrand")) else assign("font", .islh_example_font, envir = getFromNamespace(".islh_state", "islandbrand")); rm(.islh_example_font)}
#'
#' @export
islh_pptx_deck <- function(
  filename,
  slides,
  template,
  deck_title = NULL,
  deck_subtitle = NULL,
  style = islh_deck_style(),
  layout = NULL,
  text_scale = NULL,
  overwrite = FALSE
) {
  .islh_require("officer", "building slide decks")
  .islh_require("xml2", "building slide decks")
  .islh_require("ragg", "drawing figures for slides")

  # Everything is checked before the first figure is drawn: a deck can take a
  # while, and a mistake on the last slide should not cost that time.
  if (!inherits(style, "islh_deck_style")) {
    .islh_abort(c(
      "{.arg style} must come from {.fn islh_deck_style}.",
      i = "For example, {.code style = islh_deck_style(title_size = 32)}."
    ))
  }
  overwrite <- .islh_check_flag(overwrite, "overwrite")
  .islh_check_deck_files(filename, template, overwrite)
  if (!is.null(text_scale)) {
    text_scale <- .islh_check_text_scale(text_scale)
  }
  .islh_check_label(deck_title, "deck_title")
  .islh_check_label(deck_subtitle, "deck_subtitle")
  .islh_check_label(layout, "layout")
  if (!is.null(deck_subtitle) && is.null(deck_title)) {
    .islh_abort("{.arg deck_subtitle} needs a {.arg deck_title}.")
  }
  slides <- .islh_deck_slides(slides)

  deck <- officer::read_pptx(template)
  while (length(deck) > 0L) {
    deck <- officer::remove_slide(deck, 1L)
  }
  spec <- .islh_deck_layout(deck, layout)
  spec$style <- style
  plans <- .islh_deck_plans(slides, spec)

  # The template's own title and author would otherwise show in the deck's
  # file properties.
  deck <- officer::set_doc_properties(
    deck,
    title = deck_title %||% "",
    creator = ""
  )
  if (!is.null(deck_title)) {
    deck <- .islh_deck_cover(deck, deck_title, deck_subtitle)
  }

  # officer copies the images only when the deck is written, so they have to
  # outlive the loop.
  drawn <- tempfile("islh-deck-")
  dir.create(drawn)
  on.exit(unlink(drawn, recursive = TRUE), add = TRUE)

  for (i in seq_along(slides)) {
    deck <- officer::add_slide(
      deck,
      layout = spec$layout,
      master = spec$master
    )
    deck <- .islh_deck_fill(
      deck,
      slides[[i]],
      plans[[i]],
      spec,
      text_scale = text_scale,
      deck_title = deck_title,
      images = file.path(drawn, paste0("slide-", i))
    )
  }

  # Written beside the figures first, so a failure cannot leave half a deck
  # in place of a good one.
  built <- file.path(drawn, "deck.pptx")
  print(deck, target = built)
  if (!file.copy(built, filename, overwrite = TRUE)) {
    .islh_abort(c(
      "{.file {filename}} could not be written.",
      i = "Close it in PowerPoint if it is open, then try again."
    ))
  }
  invisible(filename)
}

# Checking the input ----------------------------------------------------------

.islh_check_deck_files <- function(
  filename,
  template,
  overwrite,
  call = rlang::caller_env()
) {
  if (!is.character(filename) || length(filename) != 1L || is.na(filename)) {
    .islh_abort(
      "{.arg filename} must be one file name, in quotes.",
      call = call
    )
  }
  if (tolower(tools::file_ext(filename)) != "pptx") {
    .islh_abort("{.arg filename} must end in {.file .pptx}.", call = call)
  }
  folder <- dirname(filename)
  if (!dir.exists(folder)) {
    .islh_abort("The folder {.file {folder}} does not exist.", call = call)
  }
  if (!is.character(template) || length(template) != 1L || is.na(template)) {
    .islh_abort(
      "{.arg template} must be one file name, in quotes.",
      call = call
    )
  }
  if (!tolower(tools::file_ext(template)) %in% c("potx", "pptx")) {
    .islh_abort(
      "{.arg template} must be a {.file .potx} or {.file .pptx} file.",
      call = call
    )
  }
  if (!file.exists(template)) {
    .islh_abort(
      c(
        "The template {.file {template}} does not exist.",
        i = "Save a copy of the Island Health PowerPoint template in your
             RStudio project folder, and check the file name."
      ),
      call = call
    )
  }
  if (file.exists(filename)) {
    if (normalizePath(filename) == normalizePath(template)) {
      .islh_abort(
        "{.arg filename} is the template. Give the deck another name.",
        call = call
      )
    }
    if (!overwrite) {
      .islh_abort(
        c(
          "{.file {filename}} already exists.",
          i = "Use {.code overwrite = TRUE} to replace it. Any edits made to it
               in PowerPoint are lost."
        ),
        call = call
      )
    }
  }
  invisible(TRUE)
}

# The deck's slides, with a bare plot turned into a slide. One slide or plot on
# its own is a list of one: both are lists themselves, so they are caught first.
.islh_deck_slides <- function(slides, call = rlang::caller_env()) {
  if (inherits(slides, c("ggplot", "islh_slide"))) {
    slides <- list(slides)
  }
  if (!is.list(slides) || is.data.frame(slides) || length(slides) == 0L) {
    .islh_abort(
      "{.arg slides} must be a list of slides from {.fn islh_slide}.",
      call = call
    )
  }
  lapply(seq_along(slides), function(i) {
    slide <- slides[[i]]
    if (inherits(slide, "islh_slide")) {
      return(slide)
    }
    if (!inherits(slide, "ggplot")) {
      .islh_abort(
        c(
          "Item {i} of {.arg slides} is not a slide.",
          i = "Make it with {.fn islh_slide}."
        ),
        call = call
      )
    }
    tryCatch(
      islh_slide(slide),
      error = function(cnd) {
        .islh_abort(
          "Item {i} of {.arg slides} cannot be a slide on its own.",
          call = call,
          parent = cnd
        )
      }
    )
  })
}

# One or two plots or PNG paths, as a list. A ggplot is itself a list in
# ggplot2 3.5, so it is caught before is.list().
.islh_slide_figures <- function(figure, call = rlang::caller_env()) {
  if (inherits(figure, "ggplot") || is.character(figure)) {
    figure <- if (is.character(figure)) as.list(figure) else list(figure)
  }
  if (!is.list(figure) || is.data.frame(figure) || length(figure) == 0L) {
    .islh_abort(
      "{.arg figure} must be a plot, or a list of two plots.",
      call = call
    )
  }
  if (length(figure) > 2L) {
    .islh_abort(
      c(
        "A slide holds at most two figures, not {length(figure)}.",
        i = "Put the others on slides of their own."
      ),
      call = call
    )
  }
  for (one in figure) {
    if (.islh_is_callout(one)) {
      .islh_abort(
        c(
          "A callout goes beside a figure, not on a slide of its own.",
          i = "Give the graph as {.arg figure} and the tile as {.arg callout}."
        ),
        call = call
      )
    }
    if (inherits(one, "ggplot")) {
      next
    }
    if (!is.character(one) || length(one) != 1L || is.na(one)) {
      .islh_abort(
        c(
          "{.arg figure} must be a plot, or the file name of a saved figure
           ending in {.file .png}.",
          i = "Save a figure with {.fn islh_save_plot}."
        ),
        call = call
      )
    }
    if (!file.exists(one)) {
      .islh_abort("{.file {one}} does not exist.", call = call)
    }
    .islh_png_size(one, call = call)
  }
  unname(figure)
}

.islh_slide_callouts <- function(callout, call = rlang::caller_env()) {
  if (is.null(callout)) {
    return(list())
  }
  if (inherits(callout, "ggplot")) {
    callout <- list(callout)
  }
  if (
    !is.list(callout) ||
      !all(vapply(callout, .islh_is_callout, logical(1)))
  ) {
    .islh_abort(
      "{.arg callout} must be a tile from {.fn islh_stat_callout}, or a list
       of them.",
      call = call
    )
  }
  if (length(callout) > 2L) {
    .islh_abort(
      "A slide has room for two callouts, not {length(callout)}.",
      call = call
    )
  }
  unname(callout)
}

.islh_is_callout <- function(x) {
  inherits(x, "ggplot") && is.list(attr(x, "islh_callout", exact = TRUE))
}

# Reading and drawing plots ----------------------------------------------------

# The title a plot shows, or NA. A combined plot keeps its own title in its
# annotation; its labels are those of its last panel.
.islh_plot_title <- function(plot) {
  if (is.character(plot)) {
    return(NA_character_)
  }
  title <- if (inherits(plot, "patchwork")) {
    plot$patches$annotation$title
  } else {
    plot$labels$title
  }
  .islh_one_string(title)
}

.islh_plot_alt <- function(plot) {
  if (is.character(plot)) {
    return(NA_character_)
  }
  .islh_one_string(plot$labels$alt)
}

.islh_one_string <- function(x) {
  if (is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x))) {
    x
  } else {
    NA_character_
  }
}

.islh_drop_title <- function(plot) {
  if (inherits(plot, "patchwork")) {
    return(plot + patchwork::plot_annotation(title = NULL))
  }
  plot + ggplot2::labs(title = NULL)
}

# How much larger to draw a slide's figures: the usual size, or less where a
# figure recorded that it needs more room than that leaves. Two figures share
# one size.
.islh_deck_scale <- function(plots, boxes, grow, title) {
  usual <- .islh_save_presets$phs_wide[["text_scale"]] * grow
  # A figure beside something else is narrower, so its text shrinks too, but
  # by less: half the width still gets seven tenths of the text size.
  widths <- vapply(boxes, function(box) box$width, numeric(1))
  usual <- min(usual, usual * sqrt(widths / (11 * grow)))
  fits <- vapply(
    seq_along(plots),
    function(i) {
      height <- .islh_height_needed(plots[[i]])
      width <- attr(plots[[i]], "islh_layout_width", exact = TRUE)
      min(
        usual,
        if (is.numeric(height)) boxes[[i]]$height * 72 / height,
        # The recorded width is roomy: nine tenths of it still reads well.
        if (is.numeric(width)) boxes[[i]]$width * 72 / (0.9 * width)
      )
    },
    numeric(1)
  )
  # Rounded down, and never so small that nobody can read it.
  fits <- max(floor(min(fits, usual) * 100) / 100, 0.75)
  # Judged as on a standard slide: under 12 points is hard to read from the
  # back of a room.
  if (13 * fits / grow < 12) {
    points <- round(13 * fits)
    .islh_inform(c(
      i = "The figure on slide {.val {title}} has little room, so its text is
           drawn at about {points} points. Show fewer areas, or give the figure the
           whole slide, for larger text."
    ))
  }
  fits
}

# Draws one plot at the size of its space. In a deck of many figures a warning
# or error is little use without the slide it came from, so both name it.
.islh_deck_draw <- function(
  plot,
  path,
  box,
  text_scale,
  title,
  call = rlang::caller_env()
) {
  withCallingHandlers(
    islh_save_plot(
      path,
      plot,
      width = box$width,
      height = box$height,
      dpi = 200,
      text_scale = text_scale
    ),
    warning = function(cnd) {
      message <- conditionMessage(cnd)
      .islh_warn(c(
        "Drawing slide {.val {title}} gave a warning.",
        "!" = "{message}"
      ))
      rlang::cnd_muffle(cnd)
    },
    error = function(cnd) {
      .islh_abort(
        "The figure on slide {.val {title}} could not be drawn.",
        call = call,
        parent = cnd
      )
    }
  )
}

# Finding the space on a slide -------------------------------------------------

# The layout for the figure slides, with where its title and content go.
.islh_deck_layout <- function(x, layout, call = rlang::caller_env()) {
  known <- officer::layout_summary(x)
  if (is.null(layout)) {
    layout <- intersect(.islh_deck_layouts, known$layout)[1]
    if (is.na(layout)) {
      .islh_abort(
        c(
          "Choose which of the template's layouts to use, with {.arg layout}.",
          i = "Layouts: {.val {unique(known$layout)}}."
        ),
        call = call
      )
    }
  } else if (!layout %in% known$layout) {
    .islh_abort(
      c(
        "The template has no layout called {.val {layout}}.",
        i = "Layouts: {.val {unique(known$layout)}}."
      ),
      call = call
    )
  }
  master <- known$master[match(layout, known$layout)]
  props <- officer::layout_properties(x, layout = layout, master = master)

  # The Island Health layouts hold their titles in ordinary text placeholders,
  # so without a title placeholder the topmost text is the title.
  is_title <- props$type %in% c("title", "ctrTitle")
  if (!any(is_title)) {
    text <- which(props$type == "body")
    is_title <- seq_len(nrow(props)) %in%
      text[order(props$offy[text], props$offx[text])][1]
  }
  if (!any(is_title)) {
    .islh_abort(
      c(
        "Layout {.val {layout}} has no title.",
        i = "Choose another with {.arg layout}."
      ),
      call = call
    )
  }
  title_row <- props[which(is_title)[1], , drop = FALSE]
  title <- c(
    .islh_pptx_box(title_row),
    list(label = title_row$ph_label, ph = title_row$ph),
    .islh_deck_title_style(x, layout, title_row$ph_label)
  )
  # PowerPoint's outline, its accessibility checker and screen readers look for
  # a real title. Where the layout has only ordinary text, the slide gets one
  # that looks the same.
  if (!title_row$type %in% c("title", "ctrTitle")) {
    title$label <- "Title"
    title$ph <- '<p:ph type="title"/>'
    title$styled <- TRUE
  }

  size <- officer::slide_size(x)
  list(
    layout = layout,
    master = master,
    title = title,
    width = size$width,
    height = size$height,
    # Sizes are chosen for a standard 13.33-inch slide. A larger one, such as
    # the 20-inch PHS canvas, is shown on the same screen, so everything on it
    # grows to match.
    grow = max(1, size$width / (40 / 3))
  )
}

# Whether a layout's title is in capitals and how far its letters are spaced,
# which both make it wider. A layout that cannot be read counts as plain.
.islh_deck_title_style <- function(x, layout, label) {
  plain <- list(caps = FALSE, spacing = 0, size = NA_real_, bold = TRUE)
  tryCatch(
    {
      layouts <- x$slideLayouts$get_metadata()
      file <- layouts$filename[match(layout, layouts$name)]
      xml <- xml2::read_xml(
        file.path(x$package_dir, "ppt", "slideLayouts", file)
      )
      shapes <- xml2::xml_find_all(xml, "//p:sp")
      names <- xml2::xml_attr(
        xml2::xml_find_first(shapes, "./p:nvSpPr/p:cNvPr"),
        "name"
      )
      style <- xml2::xml_find_first(
        shapes[[match(label, names)]],
        ".//a:lstStyle/a:lvl1pPr/a:defRPr"
      )
      spacing <- as.numeric(xml2::xml_attr(style, "spc")) / 100
      list(
        caps = identical(xml2::xml_attr(style, "cap"), "all"),
        spacing = if (is.na(spacing)) 0 else spacing,
        size = as.numeric(xml2::xml_attr(style, "sz")) / 100,
        bold = !identical(xml2::xml_attr(style, "b"), "0")
      )
    },
    error = function(cnd) plain
  )
}

# Where everything goes on each slide, worked out before anything is drawn so
# that messages can share one size.
.islh_deck_plans <- function(slides, spec, call = rlang::caller_env()) {
  plan_all <- function(size = NULL) {
    lapply(
      slides,
      .islh_deck_plan,
      spec = spec,
      message_size = size,
      call = call
    )
  }
  # The first pass only finds the size, so its warnings would come twice.
  sizes <- unlist(lapply(
    suppressWarnings(plan_all()),
    function(plan) plan$message$size
  ))
  plan_all(if (length(sizes) > 0L) min(sizes))
}

.islh_deck_plan <- function(
  slide,
  spec,
  message_size = NULL,
  call = rlang::caller_env()
) {
  grow <- spec$grow
  style <- spec$style
  margin <- style$margin * grow
  gap <- 0.3 * grow
  width <- spec$width - 2 * margin
  name <- slide$title

  # The title starts higher than in most templates, which leaves the figure
  # more of the slide.
  title_size <- style$title_size * grow
  title <- spec$title
  title$left <- margin
  title$width <- width
  title$top <- 0.42 * grow
  lines <- .islh_deck_lines(slide$title, title_size, title)
  title$height <- 0.1 * grow + lines * .islh_line_height(title_size)
  if (lines > 2L) {
    .islh_warn(c(
      "The title of slide {.val {name}} takes {lines} lines, which leaves less
       room for the figure.",
      i = "Shorten it to one or two."
    ))
  }
  top <- title$top + title$height

  subtitle <- NULL
  if (!is.null(slide$subtitle)) {
    subtitle <- list(left = margin, top = top, width = width)
    subtitle$size <- style$subtitle_size * grow
    lines <- .islh_deck_lines(slide$subtitle, subtitle$size, subtitle, 0)
    subtitle$height <- lines * .islh_line_height(subtitle$size)
    top <- top + subtitle$height
  }

  footer <- list(left = 0, width = spec$width, height = 0.42 * grow)
  if (!style$footer) {
    footer$height <- 0.2 * grow
  }
  footer$top <- spec$height - footer$height

  area <- list(left = margin, top = top + 0.6 * gap, width = width)
  area$height <- footer$top - 0.8 * gap - area$top
  if (area$height < 2 * grow) {
    .islh_abort(
      c(
        "The title of slide {.val {name}} leaves no room for the figure.",
        i = "Shorten the title."
      ),
      call = call
    )
  }

  n <- length(slide$figures)
  n_callouts <- length(slide$callouts)
  has_message <- !is.null(slide$message)
  message <- NULL
  cards <- list()

  if (n_callouts > 0L) {
    # A column on the right, narrower beside two figures. Its boxes share the
    # figure's height, so both sides of the slide end on the same line.
    column <- area
    column$width <- style$column_width *
      (if (n == 1L) 1 else 5 / 6) *
      area$width
    column$left <- area$left + area$width - column$width
    area$width <- area$width - column$width - gap

    n_boxes <- n_callouts + has_message
    space <- gap / 2
    each <- (column$height - (n_boxes - 1L) * space) / n_boxes
    if (has_message) {
      message <- column
      message$height <- each
      message <- .islh_deck_fit(slide$message, message, message_size, spec)
      # A longer message takes room from the callouts, down to 1.4 inches.
      most <- column$height - n_callouts * (1.4 * grow + space)
      message$height <- max(each, min(message$needs, most))
      message$top <- column$top + column$height - message$height
      each <- (column$height - message$height) / n_callouts - space
    }
    cards <- lapply(seq_len(n_callouts), function(i) {
      card <- column
      card$height <- each
      card$top <- column$top + (i - 1L) * (each + space)
      card
    })
  } else if (has_message) {
    # A message on its own runs below the figures, in two lines at most. In
    # the column it would be one large block of colour.
    message <- area
    message$height <- 2 * .islh_line_height(22 * grow) + 0.3 * grow
    message <- .islh_deck_fit(slide$message, message, message_size, spec)
    message$height <- min(message$height, message$needs)
    message$top <- area$top + area$height - message$height
    area$height <- area$height - message$height - gap / 2
  }
  if (has_message && message$needs > message$height + 0.01) {
    .islh_warn(c(
      "The message on slide {.val {name}} is too long for its space.",
      i = "Shorten it, or move the detail to {.arg notes}."
    ))
  }

  each <- (area$width - (n - 1L) * gap) / n
  figures <- lapply(seq_len(n), function(i) {
    box <- area
    box$width <- each
    box$left <- area$left + (i - 1L) * (each + gap)
    box
  })
  # Side by side, each figure's own title is written above it, where it can
  # run to a second line. Both figures then start at the same height.
  headings <- if (n > 1L) vapply(slide$figures, .islh_plot_title, "")
  heading_size <- 18 * grow
  if (!all(is.na(headings))) {
    lines <- vapply(
      headings[!is.na(headings)],
      .islh_deck_lines,
      integer(1),
      size = heading_size,
      title = list(width = each),
      inset = 0
    )
    height <- max(lines) * .islh_line_height(heading_size)
    for (i in seq_len(n)) {
      figures[[i]]$heading <- list(
        left = figures[[i]]$left,
        top = area$top,
        width = each,
        height = height
      )
      figures[[i]]$top <- area$top + height + gap / 4
      figures[[i]]$height <- area$height - height - gap / 4
    }
  }
  list(
    title = title,
    title_size = title_size,
    subtitle = subtitle,
    headings = headings,
    heading_size = heading_size,
    figures = figures,
    cards = cards,
    message = message,
    footer = footer
  )
}

# The largest size from the style's down to 16 points at which a message fits its box,
# and the height it needs at that size.
.islh_deck_fit <- function(text, box, size, spec) {
  grow <- spec$grow
  inset <- 0.2 * grow
  height <- function(size) {
    .islh_deck_lines(text, size, box, 2 * inset) *
      .islh_line_height(size) +
      1.5 * inset
  }
  if (is.null(size)) {
    sizes <- seq(spec$style$message_size, 16, by = -1) * grow
    fits <- vapply(sizes, height, numeric(1)) <= box$height + 0.01
    size <- if (any(fits)) sizes[fits][1] else 16 * grow
  }
  box$size <- size
  box$needs <- height(size)
  box
}

# The lines of a callout, sized to fill its card without spilling out of it.
.islh_deck_card <- function(callout, card, spec) {
  grow <- spec$grow
  size <- c(label = 16, number = 54, unit = 16, note = 14) * grow
  # The arrow is smaller than the number, so it counts for less of the width.
  number <- paste0(if (!is.null(callout$arrow)) "0 ", callout$number)
  text <- list(
    label = callout$label,
    number = number,
    unit = callout$unit,
    note = callout$note
  )
  text <- text[!vapply(text, is.null, logical(1))]
  # Large type shrinks first, to fit one line and then the height. Small type
  # is hard to read any smaller, so it shrinks last.
  inset <- 0.4 * grow
  room <- (card$width - inset) * 72
  size[["number"]] <- size[["number"]] *
    min(1, room / .islh_text_width_pt(number, size[["number"]]))
  fits <- function(size) {
    lines <- vapply(
      names(text),
      function(part) {
        if (part == "number") {
          return(1L)
        }
        .islh_deck_lines(text[[part]], size[[part]], card, inset)
      },
      integer(1)
    )
    height <- sum(lines * .islh_line_height(size[names(text)]))
    height + inset / 2 <= card$height
  }
  while (!fits(size) && size[["number"]] > 32 * grow) {
    size[["number"]] <- size[["number"]] - grow
  }
  while (!fits(size) && size[["note"]] > 9 * grow) {
    size <- size * 0.96
  }

  ink <- .islh_deck_text_on(spec$style$callout_colour)
  grey <- if (ink == "#FFFFFF") ink else islh_hex("grey", 25)
  run <- .islh_deck_run
  lines <- list(
    label = list(run(callout$label, size[["label"]], grey, bold = TRUE)),
    number = c(
      if (!is.null(callout$arrow)) {
        list(run(
          paste0(callout$arrow, " "),
          size[["number"]] * 0.9,
          if (ink == "#FFFFFF") ink else callout$arrow_colour,
          raise = TRUE
        ))
      },
      list(run(callout$number, size[["number"]], ink, bold = TRUE))
    ),
    unit = list(run(callout$unit, size[["unit"]], grey)),
    note = list(run(callout$note, size[["note"]], grey))
  )
  unname(lines[names(text)])
}

# Puts everything on the current slide. Screen readers follow this order.
.islh_deck_fill <- function(
  x,
  slide,
  plan,
  spec,
  text_scale,
  deck_title,
  images,
  call = rlang::caller_env()
) {
  grow <- spec$grow
  name <- slide$title
  run <- .islh_deck_run
  x <- .islh_deck_put_title(x, name, plan$title, size = plan$title_size)
  if (!is.null(slide$subtitle)) {
    x <- .islh_deck_put_box(
      x,
      list(list(run(
        slide$subtitle,
        plan$subtitle$size,
        islh_hex("grey", 30)
      ))),
      plan$subtitle,
      label = "Subtitle"
    )
  }

  figures <- slide$figures
  is_plot <- !vapply(figures, is.character, logical(1))
  # The slide says each figure's title in real text instead.
  figures[is_plot] <- lapply(figures[is_plot], .islh_drop_title)
  if (is.null(text_scale) && any(is_plot)) {
    text_scale <- .islh_deck_scale(
      figures[is_plot],
      plan$figures[is_plot],
      grow = grow,
      title = name
    )
  }
  for (i in seq_along(figures)) {
    box <- plan$figures[[i]]
    if (!is.null(plan$headings) && !is.na(plan$headings[i])) {
      x <- .islh_deck_put_box(
        x,
        list(list(run(
          plan$headings[i],
          plan$heading_size,
          islh_hex("blue", 20),
          bold = TRUE
        ))),
        box$heading,
        label = paste("Figure title", i)
      )
    }
    if (is_plot[i]) {
      image <- paste0(images, "-figure-", i, ".png")
      .islh_deck_draw(figures[[i]], image, box, text_scale, name, call = call)
    } else {
      image <- figures[[i]]
    }
    size <- .islh_png_size(image)
    if (size$width > box$width * 1.02 || size$height > box$height * 1.02) {
      have <- paste(.islh_inches(c(size$width, size$height)), collapse = " by ")
      room <- paste(.islh_inches(c(box$width, box$height)), collapse = " by ")
      .islh_warn(c(
        "The figure on slide {.val {name}} was saved at {have} inches, larger
         than its space ({room}).",
        i = "It is placed at its own size. Give the plot itself, or save it
             with {.arg width} and {.arg height} to fit."
      ))
    }
    x <- islh_pptx_place(
      x,
      image,
      left = box$left + (box$width - size$width) / 2,
      top = box$top + (box$height - size$height) / 2,
      alt = slide$alt[i]
    )
  }

  for (i in seq_along(slide$callouts)) {
    card <- plan$cards[[i]]
    callout <- attr(slide$callouts[[i]], "islh_callout", exact = TRUE)
    x <- .islh_deck_put_box(
      x,
      .islh_deck_card(callout, card, spec),
      card,
      label = paste("Callout", i),
      fill = spec$style$callout_colour,
      inset = 0.2 * grow
    )
  }

  if (!is.null(slide$message)) {
    x <- .islh_deck_put_box(
      x,
      list(list(run(
        slide$message,
        plan$message$size,
        .islh_deck_text_on(spec$style$message_colour)
      ))),
      plan$message,
      label = "Message",
      fill = spec$style$message_colour,
      inset = 0.2 * grow
    )
  }

  if (spec$style$footer) {
    x <- .islh_deck_footer(x, plan$footer, deck_title, slide$section, spec)
  }
  if (!is.null(slide$notes)) {
    x <- officer::set_notes(
      x,
      slide$notes,
      officer::notes_location_type("body")
    )
  }
  x
}

# The strip at the bottom: the deck's title on the left, and the section and
# slide number on the right.
.islh_deck_footer <- function(x, box, deck_title, section, spec) {
  fill <- spec$style$footer_colour
  small <- function(text, field = FALSE) {
    .islh_deck_run(
      text,
      13 * spec$grow,
      .islh_deck_text_on(fill),
      field = field
    )
  }
  put <- function(x, runs, label, align, fill = NULL) {
    .islh_deck_put_box(
      x,
      list(runs),
      box,
      label = label,
      fill = fill,
      inset = spec$style$margin * spec$grow,
      align = align
    )
  }
  x <- put(x, list(small(deck_title %||% "")), "Footer", "l", fill = fill)
  section <- if (!is.null(section)) list(small(paste0(section, "   |   ")))
  put(
    x,
    c(section, list(small("1", field = TRUE))),
    "Section and slide number",
    "r"
  )
}

# Writing text ----------------------------------------------------------------

# One line of BC Sans in inches. PowerPoint uses 1.2 times the size, and a
# little more is allowed for programs that space lines further apart.
.islh_line_height <- function(size) {
  size * 1.25 / 72
}

# How many lines a title wraps to in its placeholder. Measured as bold, the
# widest it can be, so a title is given too much room rather than too little.
.islh_deck_lines <- function(text, size, title, inset = 0.2) {
  if (isTRUE(title$caps)) {
    text <- toupper(text)
  }
  width <- function(x) {
    .islh_text_width_pt(x, size) + nchar(x) * (title$spacing %||% 0)
  }
  words <- strsplit(text, " ", fixed = TRUE)[[1]]
  # PowerPoint insets text by a tenth of an inch on each side.
  room <- (title$width - inset) * 72
  lines <- 1L
  line <- words[1]
  for (word in words[-1]) {
    longer <- paste(line, word)
    if (width(longer) > room) {
      lines <- lines + 1L
      line <- word
    } else {
      line <- longer
    }
  }
  lines
}

# Text that is safe inside a slide's XML.
.islh_deck_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub("\"", "&quot;", x, fixed = TRUE)
}

# A stretch of text in one size and colour. A `field` is the slide's own
# number, which PowerPoint keeps up to date when slides move.
.islh_deck_run <- function(
  text,
  size = NULL,
  colour = NULL,
  bold = FALSE,
  field = FALSE,
  caps = FALSE,
  spacing = 0,
  raise = FALSE
) {
  if (is.null(text)) {
    return(NULL)
  }
  tag <- if (field) "a:fld" else "a:r"
  paste0(
    "<",
    tag,
    if (field) {
      ' id="{B6F15528-21DE-4FAA-801E-634DDDAF4B2B}" type="slidenum"'
    },
    '><a:rPr lang="en-CA"',
    if (!is.null(size)) sprintf(' sz="%d"', round(size * 100)),
    if (bold) ' b="1"',
    if (caps) ' cap="all"',
    if (spacing > 0) sprintf(' spc="%d"', round(spacing * 100)),
    # Raised text is also drawn at two thirds of its size.
    if (raise) ' baseline="14000"',
    ">",
    if (!is.null(colour)) {
      sprintf(
        '<a:solidFill><a:srgbClr val="%s"/></a:solidFill>',
        sub("#", "", colour, fixed = TRUE)
      )
    },
    "</a:rPr><a:t>",
    .islh_deck_escape(text),
    "</a:t></",
    tag,
    ">"
  )
}

# Fills a placeholder of the slide's layout, whose look it keeps. officer sets
# a text size only together with a colour, and then turns the layout's capitals
# off, so the shape is written here.
.islh_deck_put_title <- function(x, text, box, size = NULL) {
  .islh_deck_put_shape(
    x,
    box,
    label = box$label,
    kind = '<p:cNvSpPr><a:spLocks noGrp="1"/></p:cNvSpPr>',
    placeholder = box$ph,
    body = paste0(
      # Without the layout's own settings, PowerPoint would indent the title.
      if (isTRUE(box$styled)) {
        paste0(
          '<a:bodyPr lIns="0" tIns="0" rIns="0" bIns="0" anchor="t">',
          '<a:noAutofit/></a:bodyPr><a:lstStyle/><a:p><a:pPr algn="l">',
          '<a:lnSpc><a:spcPct val="100000"/></a:lnSpc></a:pPr>'
        )
      } else {
        "<a:bodyPr><a:noAutofit/></a:bodyPr><a:lstStyle/><a:p>"
      },
      if (isTRUE(box$styled)) {
        .islh_deck_run(
          text,
          size,
          islh_hex("blue", 20),
          bold = box$bold,
          caps = box$caps,
          spacing = box$spacing
        )
      } else {
        .islh_deck_run(text, size)
      },
      "</a:p>"
    )
  )
}

# A text box, filled when a colour is given, holding one paragraph for each
# item of `paragraphs`. Filled boxes centre their text from top to bottom.
.islh_deck_put_box <- function(
  x,
  paragraphs,
  box,
  label,
  fill = NULL,
  inset = 0,
  align = "l"
) {
  emu <- .islh_deck_emu
  .islh_deck_put_shape(
    x,
    box,
    label = label,
    kind = '<p:cNvSpPr txBox="1"/>',
    style = if (!is.null(fill)) {
      sprintf(
        '<a:solidFill><a:srgbClr val="%s"/></a:solidFill>',
        sub("#", "", fill, fixed = TRUE)
      )
    },
    body = paste0(
      sprintf(
        '<a:bodyPr wrap="square" lIns="%s" rIns="%s" tIns="0" bIns="0"',
        emu(inset),
        emu(inset)
      ),
      if (inset > 0) ' anchor="ctr"',
      "/><a:lstStyle/>",
      paste(
        vapply(
          paragraphs,
          function(runs) {
            paste0(
              sprintf('<a:p><a:pPr algn="%s"/>', align),
              paste(unlist(runs), collapse = ""),
              "</a:p>"
            )
          },
          character(1)
        ),
        collapse = ""
      )
    )
  )
}

# PowerPoint measures in units of 914,400 to the inch.
.islh_deck_emu <- function(inches) {
  format(round(inches * 914400), scientific = FALSE, trim = TRUE)
}

.islh_deck_put_shape <- function(
  x,
  box,
  label,
  kind,
  body,
  placeholder = NULL,
  style = NULL
) {
  emu <- .islh_deck_emu
  schema <- "http://schemas.openxmlformats.org/"
  shape <- paste0(
    '<p:sp xmlns:a="',
    schema,
    'drawingml/2006/main" xmlns:r="',
    schema,
    'officeDocument/2006/relationships" xmlns:p="',
    schema,
    'presentationml/2006/main"><p:nvSpPr><p:cNvPr id="0" name="',
    .islh_deck_escape(label),
    '"/>',
    kind,
    "<p:nvPr>",
    placeholder,
    '</p:nvPr></p:nvSpPr><p:spPr><a:xfrm><a:off x="',
    emu(box$left),
    '" y="',
    emu(box$top),
    '"/><a:ext cx="',
    emu(box$width),
    '" cy="',
    emu(box$height),
    '"/></a:xfrm>',
    if (is.null(placeholder)) {
      '<a:prstGeom prst="rect"><a:avLst/></a:prstGeom>'
    },
    style,
    "</p:spPr><p:txBody>",
    body,
    "</p:txBody></p:sp>"
  )
  officer::ph_with(
    x,
    xml2::read_xml(shape),
    location = officer::ph_location(
      left = box$left,
      top = box$top,
      width = box$width,
      height = box$height,
      newlabel = label
    )
  )
}

# The title slide. Its title keeps the template's size unless it needs more
# lines than the placeholder holds, when it is set smaller.
.islh_deck_cover <- function(
  x,
  title,
  subtitle,
  call = rlang::caller_env()
) {
  props <- officer::layout_properties(x)
  covers <- unique(props$name[props$type == "ctrTitle"])
  layout <- c(intersect(c("Title", "Title Slide"), covers), covers)[1]
  if (is.na(layout)) {
    .islh_abort(
      c(
        "The template has no layout for a title slide.",
        i = "Leave out {.arg deck_title}, and add the slide in PowerPoint."
      ),
      call = call
    )
  }
  props <- props[props$name == layout, , drop = FALSE]
  props <- props[props$master_name == props$master_name[1], , drop = FALSE]
  x <- officer::add_slide(x, layout = layout, master = props$master_name[1])

  row <- props[which(props$type == "ctrTitle")[1], , drop = FALSE]
  box <- c(
    .islh_pptx_box(row),
    list(label = row$ph_label, ph = row$ph),
    .islh_deck_title_style(x, layout, row$ph_label)
  )
  size <- NULL
  if (!is.na(box$size)) {
    sizes <- unique(c(box$size, seq(floor(box$size), 20, by = -2)))
    fits <- vapply(
      sizes,
      function(s) .islh_deck_lines(title, s, box) * s * 1.2 / 72 <= box$height,
      logical(1)
    )
    size <- if (any(fits)) sizes[fits][1] else 20
  }
  x <- .islh_deck_put_title(x, title, box, size = size)

  if (!is.null(subtitle)) {
    row <- props[which(props$type == "subTitle")[1], , drop = FALSE]
    if (is.na(row$ph_label)) {
      .islh_abort(
        "The template's title slide has no place for {.arg deck_subtitle}.",
        call = call
      )
    }
    x <- .islh_deck_put_title(
      x,
      subtitle,
      c(.islh_pptx_box(row), list(label = row$ph_label, ph = row$ph))
    )
  }
  x
}
