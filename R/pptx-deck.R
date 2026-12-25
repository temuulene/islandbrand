# Layouts islh_pptx_deck() looks for when none is named, best first: the
# Island Health template's figure layout, then the ones every Office template
# has.
.islh_deck_layouts <- c(
  "Minor Title + Chart",
  "Title and Content",
  "Title Only"
)

#' Build a slide deck from a list of figures
#'
#' Writes a PowerPoint deck with one slide for each figure: the figure's title
#' becomes the slide's title, and the figure is drawn to fill the space below
#' it. Nothing is stretched, so text keeps one size across the deck.
#'
#' Give it the Island Health PowerPoint template, which is not part of this
#' package. Any other `.potx` or `.pptx` file works too. The deck takes the
#' template's layouts, colours and fonts. Slides already in the template are
#' left out, and the template file itself is never changed.
#'
#' @section Titles:
#'
#' A title set in `labs(title = )`, or in the `title` argument of a function
#' such as [islh_trend_plot()], moves from the figure to the slide, so it is
#' not shown twice. Make it the takeaway: "Island Health stays above BC", not
#' "Rate by year". A title that needs two lines gets them, and the figure is
#' drawn shorter to make room.
#'
#' @section Saved figures:
#'
#' A figure can also be the path to a PNG saved with [islh_save_plot()]. It is
#' centred at the size it was saved. Use this for a number tile from
#' [islh_stat_callout()], or for one figure that needs its own size. A saved
#' figure needs a title in `titles`, and should not have one of its own.
#'
#' @param filename Output file, ending in `.pptx`.
#' @param figures A list of plots, in slide order. An item can also be the path
#'   to a PNG saved with [islh_save_plot()].
#' @param template Path to the PowerPoint template, a `.potx` or `.pptx` file.
#' @param titles Optional slide titles, one for each figure. Use `NA` to keep
#'   a plot's own title.
#' @param alt Optional alternative text for screen readers, one for each
#'   figure: say what the figure shows. Where it is missing, the plot's
#'   `labs(alt = )` is used, and then the slide's title.
#' @param notes Optional speaker notes, one for each figure. Use `NA` for a
#'   slide with none.
#' @param deck_title,deck_subtitle Optional text for a title slide at the
#'   start. With no `deck_title`, the deck starts at the first figure.
#' @param layout Name of the template layout to use for the figure slides.
#'   By default, the first of "Minor Title + Chart" (the Island Health
#'   template), "Title and Content" and "Title Only" that the template has.
#'   [officer::layout_summary()] lists a template's layouts.
#' @param frame Optional name of the placeholder to draw the figures in. By
#'   default they fill the area below the title that the layout sets aside for
#'   content.
#' @param text_scale How much larger text, lines and points are drawn than the
#'   theme sets, for every figure. By default this is 1.75, as in the PHS
#'   presets of [islh_save_plot()], which draws 13-point text at about 23
#'   points. A crowded figure from this package, such as one with a row for
#'   each of the 14 local health areas, gets smaller text so that its labels
#'   do not overlap, and a message says so.
#' @param title_size Size of the slide titles in points.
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
#'   figures <- list(
#'     islh_trend_plot(both, title = "Island Health stays above BC"),
#'     islh_bar_compare(latest, title = "Central Island is highest")
#'   )
#'
#'   # officer's blank template stands in for the Island Health one here.
#'   template <- system.file("template", "template.pptx", package = "officer")
#'
#'   path <- tempfile(fileext = ".pptx")
#'   islh_pptx_deck(
#'     path,
#'     figures,
#'     template = template,
#'     alt = c(
#'       "Two lines from 2015 to 2024. Island Health is above BC every year.",
#'       "Bars of 2024 rates. Central Island is highest and BC is lowest."
#'     ),
#'     deck_title = "Rates in Island Health"
#'   )
#'   unlink(path)
#' }
#' \dontshow{if (is.null(.islh_example_font)) rm("font", envir = getFromNamespace(".islh_state", "islandbrand")) else assign("font", .islh_example_font, envir = getFromNamespace(".islh_state", "islandbrand")); rm(.islh_example_font)}
#'
#' @export
islh_pptx_deck <- function(
  filename,
  figures,
  template,
  titles = NULL,
  alt = NULL,
  notes = NULL,
  deck_title = NULL,
  deck_subtitle = NULL,
  layout = NULL,
  frame = NULL,
  text_scale = NULL,
  title_size = 28,
  overwrite = FALSE
) {
  .islh_require("officer", "building slide decks")
  .islh_require("xml2", "building slide decks")
  .islh_require("ragg", "drawing figures for slides")

  # Everything is checked before the first figure is drawn: a deck can take a
  # while, and a missing title on the last slide should not cost that time.
  overwrite <- .islh_check_flag(overwrite, "overwrite")
  .islh_check_deck_files(filename, template, overwrite)
  if (!is.null(text_scale)) {
    text_scale <- .islh_check_text_scale(text_scale)
  }
  title_size <- .islh_check_size(title_size, "title_size")
  .islh_check_label(deck_title, "deck_title")
  .islh_check_label(deck_subtitle, "deck_subtitle")
  .islh_check_label(layout, "layout")
  .islh_check_label(frame, "frame")
  if (!is.null(deck_subtitle) && is.null(deck_title)) {
    .islh_abort("{.arg deck_subtitle} needs a {.arg deck_title}.")
  }

  figures <- .islh_deck_figures(figures)
  n <- length(figures)
  titles <- .islh_deck_text(titles, "titles", n)
  alt <- .islh_deck_text(alt, "alt", n)
  notes <- .islh_deck_text(notes, "notes", n)
  titles <- .islh_deck_titles(figures, titles)
  no_alt <- is.na(alt)
  alt[no_alt] <- vapply(figures[no_alt], .islh_plot_alt, character(1))
  no_alt <- is.na(alt)
  alt[no_alt] <- titles[no_alt]

  deck <- officer::read_pptx(template)
  while (length(deck) > 0L) {
    deck <- officer::remove_slide(deck, 1L)
  }
  spec <- .islh_deck_layout(deck, layout)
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

  for (i in seq_len(n)) {
    deck <- officer::add_slide(
      deck,
      layout = spec$layout,
      master = spec$master
    )
    lines <- .islh_deck_lines(titles[i], title_size, spec$title)
    title_height <- max(
      spec$title$height,
      0.1 + lines * .islh_line_height(title_size)
    )
    deck <- .islh_deck_put_text(
      deck,
      titles[i],
      spec$title,
      size = title_size,
      height = title_height
    )
    box <- if (is.null(frame)) {
      spec$content
    } else {
      .islh_pptx_frame(deck, frame, spec$layout)
    }
    box <- .islh_deck_below(box, spec$title$top + title_height)
    if (lines > 2L || box$height < 2) {
      .islh_warn(c(
        "The title of figure {i} takes {lines} lines, which leaves less room
         for the figure.",
        i = "Shorten it: {.val {titles[i]}}"
      ))
    }
    if (box$height < 1) {
      .islh_abort("The title of figure {i} leaves no room for the figure.")
    }

    if (is.character(figures[[i]])) {
      image <- figures[[i]]
      size <- .islh_png_size(image)
      if (size$width > box$width * 1.02 || size$height > box$height * 1.02) {
        have <- paste(
          .islh_inches(c(size$width, size$height)),
          collapse = " by "
        )
        room <- paste(.islh_inches(c(box$width, box$height)), collapse = " by ")
        .islh_warn(c(
          "Figure {i} was saved at {have} inches, larger than the space on the
           slide ({room}).",
          i = "It is placed at its own size. Save it with {.arg width} and
               {.arg height} to fit, or give the plot itself."
        ))
      }
    } else {
      image <- file.path(drawn, paste0("figure-", i, ".png"))
      plot <- .islh_drop_title(figures[[i]])
      scale <- text_scale %||% .islh_deck_scale(plot, box, i)
      .islh_deck_draw(plot, image, box, scale, i)
      size <- .islh_png_size(image)
    }
    deck <- islh_pptx_place(
      deck,
      image,
      left = box$left + (box$width - size$width) / 2,
      top = box$top + (box$height - size$height) / 2,
      alt = alt[i]
    )
    if (!is.na(notes[i])) {
      deck <- officer::set_notes(
        deck,
        notes[i],
        officer::notes_location_type("body")
      )
    }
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
    .islh_abort("{.arg filename} must be one file path.", call = call)
  }
  if (tolower(tools::file_ext(filename)) != "pptx") {
    .islh_abort("{.arg filename} must end in {.file .pptx}.", call = call)
  }
  folder <- dirname(filename)
  if (!dir.exists(folder)) {
    .islh_abort("The folder {.file {folder}} does not exist.", call = call)
  }
  if (!is.character(template) || length(template) != 1L || is.na(template)) {
    .islh_abort("{.arg template} must be one file path.", call = call)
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
        i = "Save a copy of the Island Health PowerPoint template on your
             computer and give its path."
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

# A list of plots and PNG paths. One plot on its own is a list of one: a
# ggplot is itself a list in ggplot2 3.5, so it is caught before is.list().
.islh_deck_figures <- function(figures, call = rlang::caller_env()) {
  if (inherits(figures, "ggplot")) {
    figures <- list(figures)
  } else if (is.character(figures)) {
    figures <- as.list(figures)
  }
  if (!is.list(figures) || is.data.frame(figures) || length(figures) == 0L) {
    .islh_abort("{.arg figures} must be a list of plots.", call = call)
  }
  figures <- unname(figures)
  for (i in seq_along(figures)) {
    figure <- figures[[i]]
    if (inherits(figure, "ggplot")) {
      next
    }
    if (!is.character(figure) || length(figure) != 1L || is.na(figure)) {
      .islh_abort(
        c(
          "Figure {i} is not a plot or the path to a PNG.",
          i = "Give a ggplot, or a file saved with {.fn islh_save_plot}."
        ),
        call = call
      )
    }
    if (!file.exists(figure)) {
      .islh_abort(
        "Figure {i}, {.file {figure}}, does not exist.",
        call = call
      )
    }
    .islh_png_size(figure, call = call)
  }
  figures
}

# One string for each figure, with NA where there is none.
.islh_deck_text <- function(x, arg, n, call = rlang::caller_env()) {
  if (is.null(x)) {
    return(rep(NA_character_, n))
  }
  if (is.logical(x) && all(is.na(x))) {
    x <- as.character(x)
  }
  if (!is.character(x) || length(x) != n) {
    .islh_abort(
      c(
        "{.arg {arg}} must have one string for each figure.",
        x = "There {cli::qty(n)}{?is/are} {n} figure{?s} and {length(x)}
             {.arg {arg}}.",
        i = "Use {.code NA} for a figure with none."
      ),
      call = call
    )
  }
  x <- unname(x)
  x[!is.na(x) & !nzchar(trimws(x))] <- NA_character_
  x
}

.islh_deck_titles <- function(figures, titles, call = rlang::caller_env()) {
  own <- is.na(titles)
  titles[own] <- vapply(figures[own], .islh_plot_title, character(1))
  missing <- as.character(which(is.na(titles)))
  if (length(missing) > 0L) {
    .islh_abort(
      c(
        "{cli::qty(missing)}Figure{?s} {missing} {?has/have} no title.",
        i = "Every slide needs one. Set it in the plot, or in
             {.arg titles}."
      ),
      call = call
    )
  }
  # A title broken over lines for a figure is one line of text on a slide,
  # which wraps it to its own width.
  trimws(gsub("[[:space:]]+", " ", titles))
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

# How much larger to draw a figure's text: 1.75 times, or less where the
# figure recorded that it needs more room than that leaves.
.islh_deck_scale <- function(plot, box, i) {
  usual <- .islh_save_presets$phs_wide[["text_scale"]]
  height <- .islh_height_needed(plot)
  width <- attr(plot, "islh_layout_width", exact = TRUE)
  fits <- min(
    usual,
    if (is.numeric(height)) box$height * 72 / height,
    # The recorded width is roomy: nine tenths of it still reads well.
    if (is.numeric(width)) box$width * 72 / (0.9 * width)
  )
  # Rounded down, and never so small that nobody can read it.
  fits <- max(floor(fits * 100) / 100, 0.75)
  if (fits < 0.9 * usual) {
    share <- round(100 * fits / usual)
    .islh_inform(c(
      i = "Figure {i} is crowded, so its text is drawn at {share}% of the size
           used on the other slides."
    ))
  }
  fits
}

# Draws one plot at the size of its space. In a deck of many figures a warning
# or error is little use without the figure it came from, so both name it.
.islh_deck_draw <- function(
  plot,
  path,
  box,
  text_scale,
  i,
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
      .islh_warn(c("Drawing figure {i} gave a warning.", "!" = "{message}"))
      rlang::cnd_muffle(cnd)
    },
    error = function(cnd) {
      .islh_abort("Figure {i} could not be drawn.", call = call, parent = cnd)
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
  list(layout = layout, master = master, title = title, content = content)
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

# Writing text ----------------------------------------------------------------

# One line of BC Sans in inches.
.islh_line_height <- function(size) {
  size * 1.36 / 72
}

# How many lines a title wraps to in its placeholder. Measured as bold, the
# widest it can be, so a title is given too much room rather than too little.
.islh_deck_lines <- function(text, size, title) {
  if (title$caps) {
    text <- toupper(text)
  }
  width <- function(x) {
    .islh_text_width_pt(x, size) + nchar(x) * title$spacing
  }
  words <- strsplit(text, " ", fixed = TRUE)[[1]]
  # PowerPoint insets text by a tenth of an inch on each side.
  room <- (title$width - 0.2) * 72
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

# Fills a placeholder of the current slide. officer sets a text size only
# together with a colour, and then turns the layout's capitals off, so the
# shape is written here. Everything but the size and height comes from the
# layout.
.islh_deck_put_text <- function(
  x,
  text,
  box,
  size = NULL,
  height = box$height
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
  sz <- if (is.null(size)) "" else sprintf(' sz="%d"', round(size * 100))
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
    '"/><p:cNvSpPr><a:spLocks noGrp="1"/></p:cNvSpPr><p:nvPr>',
    box$ph,
    '</p:nvPr></p:nvSpPr><p:spPr><a:xfrm><a:off x="',
    emu(box$left),
    '" y="',
    emu(box$top),
    '"/><a:ext cx="',
    emu(box$width),
    '" cy="',
    emu(height),
    '"/></a:xfrm></p:spPr><p:txBody><a:bodyPr/><a:lstStyle/><a:p><a:r>',
    '<a:rPr lang="en-CA"',
    sz,
    "/><a:t>",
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
      height = height,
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
