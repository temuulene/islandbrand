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
#' | One figure with a `callout`, a `message` or both | The figure on the left, and a column on the right with the callout above the message |
#' | Two figures | The figures side by side |
#' | Two figures with a `message` | The figures side by side, with the message below them |
#' | Two figures with a `callout` | The figures side by side, and the column on the right |
#'
#' @param figure A plot, or a list of two plots to show side by side. The
#'   file name of a figure saved with [islh_save_plot()] also works, such as
#'   `"figures/trend.png"`. It is placed at the size it was saved.
#' @param title The slide's title: the key message, such as "Island Health
#'   stays above BC". Without it, the figure's own title moves to the slide.
#'   With two figures, give a title here; each figure keeps its own above it.
#' @param message Optional short message in plain language, beside the figure.
#'   Say what the title does not, such as why it matters.
#' @param callout Optional number tile from [islh_stat_callout()], or a list of
#'   two. It is drawn to fit beside the figure.
#' @param section Optional name of the section the slide belongs to, written
#'   small at the bottom right.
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
#'   message = "The gap has not closed in ten years.",
#'   callout = islh_stat_callout(
#'     534.4,
#'     reference = 448.4,
#'     direction = "higher",
#'     label = "Island Health, 2024",
#'     reference_label = "BC"
#'   ),
#'   section = "Population health overview"
#' )
#'
#' @export
islh_slide <- function(
  figure,
  title = NULL,
  message = NULL,
  callout = NULL,
  section = NULL,
  notes = NULL,
  alt = NULL
) {
  figures <- .islh_slide_figures(figure)
  n <- length(figures)
  for (arg in c("title", "message", "section")) {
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

  message <- .islh_one_string(message)
  section <- .islh_one_string(section)
  structure(
    list(
      figures = figures,
      # A title broken over lines for a figure is one line of text on a slide,
      # which wraps it to its own width.
      title = trimws(gsub("[[:space:]]+", " ", title)),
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

#' Build a slide deck from figures
#'
#' Writes a PowerPoint deck from a list of slides, such as the population
#' health status update. Each slide has its key message as the title, one or
#' two figures, and room beside them for number callouts and a short message.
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
#' @section Text sizes:
#'
#' On a standard 13.33-inch slide, titles are 28 points and a figure's
#' 13-point text is drawn at about 23 points, or smaller when two figures share
#' the slide. A larger slide gets larger text to match. A long title gets a
#' second line, and the figures are drawn shorter to make room.
#'
#' Messages use one size across the deck, from 28 points down to 18: the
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
#'   start. With no `deck_title`, the deck starts at the first figure.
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
#'       islh_trend_plot(both, y_title = "Rate per 100,000"),
#'       title = "Island Health stays above the provincial rate",
#'       message = "The gap has not closed in ten years.",
#'       callout = islh_stat_callout(
#'         534.4,
#'         reference = 448.4,
#'         direction = "higher",
#'         label = "Island Health, 2024",
#'         reference_label = "BC",
#'         unit = "per 100,000"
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
  layout = NULL,
  text_scale = NULL,
  overwrite = FALSE
) {
  .islh_require("officer", "building slide decks")
  .islh_require("xml2", "building slide decks")
  .islh_require("ragg", "drawing figures for slides")

  # Everything is checked before the first figure is drawn: a deck can take a
  # while, and a mistake on the last slide should not cost that time.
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
  inherits(x, "ggplot") && isTRUE(attr(x, "islh_callout", exact = TRUE))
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
  # Two figures side by side are narrow, so their text shrinks with them.
  widths <- vapply(boxes, function(box) box$width, numeric(1))
  usual <- min(usual, usual * widths / (6.5 * grow))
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

  below <- props[
    !is_title &
      !props$type %in% c("dt", "ftr", "sldNum") &
      props$offy >= title$top + title$height / 2,
    ,
    drop = FALSE
  ]
  content <- if (nrow(below) > 0L) {
    left <- min(below$offx)
    top <- min(below$offy)
    list(
      left = left,
      top = top,
      width = max(below$offx + below$cx) - left,
      height = max(below$offy + below$cy) - top
    )
  } else {
    top <- title$top + title$height
    list(
      left = title$left,
      top = top,
      width = title$width,
      height = officer::slide_size(x)$height - 0.6 - top
    )
  }
  size <- officer::slide_size(x)
  list(
    layout = layout,
    master = master,
    title = title,
    content = content,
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
  plain <- list(caps = FALSE, spacing = 0, size = NA_real_)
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
        size = as.numeric(xml2::xml_attr(style, "sz")) / 100
      )
    },
    error = function(cnd) plain
  )
}

# Moves the top of a box down to `top`, keeping its bottom where it is.
.islh_deck_below <- function(box, top) {
  shift <- max(0, top - box$top)
  box$top <- box$top + shift
  box$height <- box$height - shift
  box
}

# Where everything goes on each slide, worked out before anything is drawn so
# that messages can share one size.
.islh_deck_plans <- function(slides, spec, call = rlang::caller_env()) {
  plans <- lapply(slides, .islh_deck_plan, spec = spec, call = call)
  sizes <- vapply(
    plans,
    function(plan) if (is.null(plan$message)) NA_real_ else plan$message$size,
    numeric(1)
  )
  if (all(is.na(sizes))) {
    return(plans)
  }
  size <- min(sizes, na.rm = TRUE)
  lapply(seq_along(slides), function(i) {
    if (is.na(sizes[i])) {
      return(plans[[i]])
    }
    .islh_deck_plan(slides[[i]], spec, message_size = size, call = call)
  })
}

.islh_deck_plan <- function(
  slide,
  spec,
  message_size = NULL,
  call = rlang::caller_env()
) {
  grow <- spec$grow
  gap <- 0.35 * grow
  name <- slide$title

  title_size <- 28 * grow
  lines <- .islh_deck_lines(slide$title, title_size, spec$title)
  title <- spec$title
  title$height <- max(
    title$height,
    0.1 + lines * .islh_line_height(title_size)
  )
  if (lines > 2L) {
    .islh_warn(c(
      "The title of slide {.val {name}} takes {lines} lines, which leaves less
       room for the figure.",
      i = "Shorten it to one or two."
    ))
  }

  area <- .islh_deck_below(spec$content, title$top + title$height)
  if (!is.null(slide$section)) {
    # The section's name sits under the content, near the bottom edge.
    area$height <- min(area$height, spec$height - 0.7 * grow - area$top)
  }
  if (area$height < 2 * grow) {
    .islh_abort(
      c(
        "The title of slide {.val {name}} leaves no room for the figure.",
        i = "Shorten the title, or choose another {.arg layout}."
      ),
      call = call
    )
  }

  n <- length(slide$figures)
  n_callouts <- length(slide$callouts)
  has_message <- !is.null(slide$message)
  message <- NULL
  tiles <- list()

  if (n_callouts > 0L || (has_message && n == 1L)) {
    # A column on the right, narrower beside two figures.
    column <- area
    column$width <- (if (n == 1L) 0.3 else 0.25) * area$width
    column$left <- area$left + area$width - column$width
    area$width <- area$width - column$width - gap

    # A tile keeps the shape of the "phs_callout" preset. Two tiles that do
    # not fit are drawn smaller.
    shape <- .islh_save_presets$phs_callout
    ratio <- shape[["height"]] / shape[["width"]]
    below <- if (has_message) 1.6 * grow + gap else 0
    room <- column$height - below - (n_callouts - 1L) * gap / 2
    width <- min(column$width, room / max(n_callouts, 1L) / ratio)
    tiles <- lapply(seq_len(n_callouts), function(i) {
      list(
        left = column$left,
        top = column$top + (i - 1L) * (width * ratio + gap / 2),
        width = width,
        height = width * ratio
      )
    })
    used <- if (n_callouts > 0L) {
      last <- tiles[[n_callouts]]
      last$top + last$height - column$top
    } else {
      0
    }
    if (has_message) {
      message <- column
      message$top <- column$top + used + if (used > 0) gap else 0
      message$height <- column$height - (message$top - column$top)
    }
  } else if (has_message) {
    # Two figures leave no column, so the message runs below them: two lines
    # at most.
    message <- area
    message$height <- 2 * .islh_line_height(22 * grow)
    message$top <- area$top + area$height - message$height
    area$height <- area$height - message$height - gap / 2
  }

  if (has_message) {
    message <- .islh_deck_fit(slide$message, message, message_size, grow, name)
    if (n_callouts == 0L && n == 1L) {
      # A message on its own sits halfway down the figure.
      message$top <- message$top + (message$height - message$needs) / 2
    }
    message$height <- message$needs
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
      title = list(width = each, caps = FALSE, spacing = 0),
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
    headings = headings,
    heading_size = heading_size,
    figures = figures,
    tiles = tiles,
    message = message
  )
}

# The largest size from 28 points down to 18 at which a message fits its box.
.islh_deck_fit <- function(text, box, size, grow, name) {
  height <- function(size) {
    lines <- .islh_deck_lines(text, size, c(box, caps = FALSE, spacing = 0), 0)
    lines * .islh_line_height(size)
  }
  if (is.null(size)) {
    sizes <- seq(28, 18, by = -1) * grow
    fits <- vapply(sizes, height, numeric(1)) <= box$height + 0.01
    if (!any(fits)) {
      .islh_warn(c(
        "The message on slide {.val {name}} is too long for its space.",
        i = "Shorten it, or move the detail to {.arg notes}."
      ))
    }
    size <- if (any(fits)) sizes[fits][1] else 18 * grow
  }
  box$size <- size
  box$needs <- height(size)
  box
}

# Puts everything on the current slide. Screen readers follow this order.
.islh_deck_fill <- function(
  x,
  slide,
  plan,
  spec,
  text_scale,
  images,
  call = rlang::caller_env()
) {
  name <- slide$title
  x <- .islh_deck_put_text(x, name, plan$title, size = plan$title_size)

  figures <- slide$figures
  is_plot <- !vapply(figures, is.character, logical(1))
  # The slide says each figure's title in real text instead.
  figures[is_plot] <- lapply(figures[is_plot], .islh_drop_title)
  if (is.null(text_scale) && any(is_plot)) {
    text_scale <- .islh_deck_scale(
      figures[is_plot],
      plan$figures[is_plot],
      grow = spec$grow,
      title = name
    )
  }
  for (i in seq_along(figures)) {
    box <- plan$figures[[i]]
    if (!is.null(plan$headings) && !is.na(plan$headings[i])) {
      x <- .islh_deck_put_text(
        x,
        plan$headings[i],
        c(box$heading, label = paste("Figure title", i)),
        size = plan$heading_size,
        colour = islh_hex("blue", 20),
        bold = TRUE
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

  shape <- .islh_save_presets$phs_callout
  for (i in seq_along(slide$callouts)) {
    box <- plan$tiles[[i]]
    image <- paste0(images, "-callout-", i, ".png")
    tile <- slide$callouts[[i]]
    .islh_deck_draw(
      tile,
      image,
      box,
      # The text a tile holds at its preset size, scaled with the tile.
      text_scale = shape[["text_scale"]] * box$width / shape[["width"]],
      title = name,
      call = call
    )
    x <- islh_pptx_place(
      x,
      image,
      left = box$left,
      top = box$top,
      alt = .islh_plot_alt(tile)
    )
  }

  if (!is.null(slide$message)) {
    x <- .islh_deck_put_text(
      x,
      slide$message,
      c(plan$message, label = "Message"),
      size = plan$message$size,
      colour = islh_hex("grey", 15)
    )
  }
  if (!is.null(slide$section)) {
    x <- .islh_deck_put_text(
      x,
      slide$section,
      list(
        left = spec$content$left,
        top = spec$height - 0.6 * spec$grow,
        width = spec$content$width,
        height = .islh_line_height(14 * spec$grow),
        label = "Section"
      ),
      size = 14 * spec$grow,
      colour = islh_hex("grey", 30),
      align = "r"
    )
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

# Writing text ----------------------------------------------------------------

# One line of BC Sans in inches.
.islh_line_height <- function(size) {
  size * 1.36 / 72
}

# How many lines a title wraps to in its placeholder. Measured as bold, the
# widest it can be, so a title is given too much room rather than too little.
.islh_deck_lines <- function(text, size, title, inset = 0.2) {
  if (title$caps) {
    text <- toupper(text)
  }
  width <- function(x) {
    .islh_text_width_pt(x, size) + nchar(x) * title$spacing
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

# Writes text on the current slide: into a placeholder of its layout, whose
# look it keeps, or, when `box` names none, into a plain text box of the given
# colour. officer sets a text size only together with a colour, and then turns
# the layout's capitals off, so the shape is written here.
.islh_deck_put_text <- function(
  x,
  text,
  box,
  size = NULL,
  colour = NULL,
  align = "l",
  bold = FALSE
) {
  escape <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    x <- gsub(">", "&gt;", x, fixed = TRUE)
    gsub("\"", "&quot;", x, fixed = TRUE)
  }
  emu <- function(inches) {
    format(round(inches * 914400), scientific = FALSE, trim = TRUE)
  }
  in_layout <- !is.null(box$ph)
  schema <- "http://schemas.openxmlformats.org/"
  shape <- paste0(
    '<p:sp xmlns:a="',
    schema,
    'drawingml/2006/main" xmlns:r="',
    schema,
    'officeDocument/2006/relationships" xmlns:p="',
    schema,
    'presentationml/2006/main"><p:nvSpPr><p:cNvPr id="0" name="',
    escape(box$label),
    '"/>',
    if (in_layout) {
      '<p:cNvSpPr><a:spLocks noGrp="1"/></p:cNvSpPr>'
    } else {
      '<p:cNvSpPr txBox="1"/>'
    },
    "<p:nvPr>",
    box$ph,
    '</p:nvPr></p:nvSpPr><p:spPr><a:xfrm><a:off x="',
    emu(box$left),
    '" y="',
    emu(box$top),
    '"/><a:ext cx="',
    emu(box$width),
    '" cy="',
    emu(box$height),
    '"/></a:xfrm>',
    if (!in_layout) '<a:prstGeom prst="rect"><a:avLst/></a:prstGeom>',
    "</p:spPr><p:txBody>",
    if (in_layout) {
      "<a:bodyPr/>"
    } else {
      '<a:bodyPr wrap="square" lIns="0" tIns="0" rIns="0" bIns="0"/>'
    },
    "<a:lstStyle/><a:p>",
    if (!in_layout) sprintf('<a:pPr algn="%s"/>', align),
    '<a:r><a:rPr lang="en-CA"',
    if (!is.null(size)) sprintf(' sz="%d"', round(size * 100)),
    if (bold) ' b="1"',
    ">",
    if (!is.null(colour)) {
      sprintf(
        '<a:solidFill><a:srgbClr val="%s"/></a:solidFill>',
        sub("#", "", colour, fixed = TRUE)
      )
    },
    "</a:rPr><a:t>",
    escape(text),
    "</a:t></a:r></a:p></p:txBody></p:sp>"
  )
  officer::ph_with(
    x,
    xml2::read_xml(shape),
    location = officer::ph_location(
      left = box$left,
      top = box$top,
      width = box$width,
      height = box$height,
      newlabel = box$label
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
  x <- .islh_deck_put_text(x, title, box, size = size)

  if (!is.null(subtitle)) {
    row <- props[which(props$type == "subTitle")[1], , drop = FALSE]
    if (is.na(row$ph_label)) {
      .islh_abort(
        "The template's title slide has no place for {.arg deck_subtitle}.",
        call = call
      )
    }
    x <- .islh_deck_put_text(
      x,
      subtitle,
      c(.islh_pptx_box(row), list(label = row$ph_label, ph = row$ph))
    )
  }
  x
}
