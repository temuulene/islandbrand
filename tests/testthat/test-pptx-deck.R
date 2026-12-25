skip_if_no_deck <- function() {
  skip_if_not_installed("officer")
  skip_if_not_installed("xml2")
  skip_if_not_installed("ragg")
}

blank_template <- function() {
  system.file("template", "template.pptx", package = "officer")
}

titled <- function(title, ...) {
  ggplot2::ggplot(data.frame(x = 1:3, y = 1:3), ggplot2::aes(x, y)) +
    ggplot2::geom_line() +
    ggplot2::labs(title = title, ...)
}

# The text and pictures on each slide of a saved deck.
slides_of <- function(path) {
  deck <- officer::read_pptx(path)
  lapply(seq_len(length(deck)), function(i) officer::slide_summary(deck, i))
}

# A slide's XML, for what slide_summary() leaves out.
slide_xml <- function(path, i) {
  folder <- withr::local_tempdir()
  utils::unzip(path, exdir = folder)
  paste(
    readLines(
      file.path(folder, "ppt", "slides", paste0("slide", i, ".xml")),
      warn = FALSE
    ),
    collapse = "\n"
  )
}

test_that("a deck has one slide per figure, with its title moved onto it", {
  skip_if_no_deck()
  path <- withr::local_tempfile(fileext = ".pptx")
  out <- withVisible(islh_pptx_deck(
    path,
    list(titled("Rates rose"), titled("Rates\nfell")),
    template = blank_template()
  ))
  expect_false(out$visible)
  expect_identical(out$value, path)

  slides <- slides_of(path)
  expect_length(slides, 2L)
  expect_equal(slides[[1]]$type[1], "title")
  expect_equal(slides[[1]]$ph_label[1], "Title 1")
  expect_equal(nrow(slides[[1]]), 2L)
  expect_equal(slides[[1]]$text[1], "Rates rose")
  # A line break in a figure's title is a space on the slide.
  expect_equal(slides[[2]]$text[1], "Rates fell")

  # The figure fills the layout's content area, inside the slide.
  picture <- slides[[1]][2, ]
  expect_equal(picture$cx, 9, tolerance = 0.01)
  expect_equal(picture$cy, 4.95, tolerance = 0.01)
  expect_equal(c(picture$offx, picture$offy), c(0.5, 1.75), tolerance = 0.01)
})

test_that("the title is taken off the figure", {
  plot <- titled("Rates rose", subtitle = "By year")
  bare <- .islh_drop_title(plot)
  expect_null(bare$labels$title)
  expect_equal(bare$labels$subtitle, "By year")

  skip_if_not_installed("patchwork")
  both <- patchwork::wrap_plots(titled("Left"), titled("Right")) +
    patchwork::plot_annotation(title = "Overall", caption = "Source")
  # The overall title, not the last panel's.
  expect_equal(.islh_plot_title(both), "Overall")
  bare <- .islh_drop_title(both)
  expect_true(is.na(.islh_plot_title(bare)))
  expect_equal(bare$patches$annotation$caption, "Source")
  expect_equal(bare$labels$title, "Right")
})

test_that("titles, alternative text and notes reach their own slides", {
  skip_if_no_deck()
  path <- withr::local_tempfile(fileext = ".pptx")
  islh_pptx_deck(
    path,
    list(
      titled("First"),
      titled("Second", alt = "From the plot"),
      titled("Third")
    ),
    template = blank_template(),
    titles = c(NA, "Better & <shorter>", NA),
    alt = c("A \"rising\" line", NA, NA),
    notes = c(NA, "Say this", NA)
  )
  slides <- slides_of(path)
  expect_equal(slides[[1]]$text[1], "First")
  expect_equal(slides[[2]]$text[1], "Better & <shorter>")

  expect_match(slide_xml(path, 1), "A &quot;rising&quot; line", fixed = TRUE)
  expect_match(slide_xml(path, 2), 'descr="From the plot"', fixed = TRUE)
  # With no alternative text anywhere, the title stands in.
  expect_match(slide_xml(path, 3), 'descr="Third"', fixed = TRUE)

  files <- utils::unzip(path, list = TRUE)$Name
  expect_length(grep("notesSlides/notesSlide[0-9]+[.]xml$", files), 1L)
})

test_that("a title slide is added only when asked for", {
  skip_if_no_deck()
  path <- withr::local_tempfile(fileext = ".pptx")
  islh_pptx_deck(
    path,
    titled("Rates rose"),
    template = blank_template(),
    deck_title = "Season update",
    deck_subtitle = "Simulated data"
  )
  slides <- slides_of(path)
  expect_length(slides, 2L)
  expect_equal(slides[[1]]$type, c("ctrTitle", "subTitle"))
  expect_equal(slides[[1]]$text, c("Season update", "Simulated data"))

  properties <- officer::doc_properties(officer::read_pptx(path))
  value <- function(tag) properties$value[properties$tag == tag]
  expect_equal(value("title"), "Season update")
  # The template's author is not the deck's.
  expect_equal(value("creator"), "")
})

test_that("slides already in the template are left out, and it is unchanged", {
  skip_if_no_deck()
  template <- withr::local_tempfile(fileext = ".pptx")
  islh_pptx_deck(
    template,
    list(titled("Old one"), titled("Old two")),
    template = blank_template(),
    notes = c("Old note", NA)
  )
  before <- tools::md5sum(template)
  path <- withr::local_tempfile(fileext = ".pptx")
  islh_pptx_deck(path, titled("New"), template = template)
  slides <- slides_of(path)
  expect_length(slides, 1L)
  expect_equal(slides[[1]]$text[1], "New")
  expect_identical(tools::md5sum(template), before)
})

test_that("a saved PNG is placed at its own size, centred", {
  skip_if_no_deck()
  figure <- withr::local_tempfile(fileext = ".png")
  islh_save_plot(figure, ggplot2::ggplot(), preset = "half_width", dpi = 50)
  path <- withr::local_tempfile(fileext = ".pptx")
  islh_pptx_deck(
    path,
    list(titled("A plot"), figure),
    template = blank_template(),
    titles = c(NA, "A saved figure")
  )
  picture <- slides_of(path)[[2]][2, ]
  expect_equal(c(picture$cx, picture$cy), c(3.15, 3.5), tolerance = 0.01)
  expect_equal(picture$offx, 0.5 + (9 - 3.15) / 2, tolerance = 0.01)

  islh_save_plot(figure, ggplot2::ggplot(), width = 9, height = 6, dpi = 30)
  expect_warning(
    islh_pptx_deck(
      path,
      figure,
      template = blank_template(),
      titles = "Too tall",
      overwrite = TRUE
    ),
    "Figure 1 was saved at 9.00 by 6.00 inches"
  )
})

test_that("layouts and frames can be chosen", {
  skip_if_no_deck()
  path <- withr::local_tempfile(fileext = ".pptx")
  build <- function(...) {
    islh_pptx_deck(
      path,
      titled("Rates rose"),
      template = blank_template(),
      overwrite = TRUE,
      ...
    )
    slides_of(path)[[1]][2, ]
  }
  # A layout with only a title leaves the rest of the slide to the figure.
  picture <- build(layout = "Title Only")
  expect_gt(picture$cy, 4.5)
  expect_lt(picture$offy + picture$cy, 7.5)

  # Side by side placeholders are one space, unless one is named.
  expect_equal(build(layout = "Two Content")$cx, 9, tolerance = 0.02)
  expect_equal(
    build(layout = "Two Content", frame = "Content Placeholder 2")$cx,
    4.42,
    tolerance = 0.02
  )
  expect_error(build(layout = "Nope"), "no layout called")
  expect_error(build(layout = "Blank"), "has no title")
  expect_error(build(frame = "Nope"), "No placeholder")
})

test_that("a long title gets a second line and the figure makes room", {
  skip_if_no_deck()
  path <- withr::local_tempfile(fileext = ".pptx")
  long <- paste(rep("Rates rose again", 4), collapse = " ")
  build <- function(title, ...) {
    islh_pptx_deck(
      path,
      titled(title),
      template = blank_template(),
      title_size = 40,
      overwrite = TRUE,
      ...
    )
    slides_of(path)[[1]]
  }
  short <- build("Rates rose")
  tall <- suppressWarnings(build(long))
  expect_gt(tall$cy[1], short$cy[1])
  # The figure starts below the title and still ends where the layout says.
  expect_gte(tall$offy[2], tall$offy[1] + tall$cy[1] - 0.01)
  expect_equal(
    tall$offy[2] + tall$cy[2],
    short$offy[2] + short$cy[2],
    tolerance = 0.01
  )
  expect_warning(build(paste(long, long)), "Shorten it")
  expect_error(
    suppressWarnings(build(paste(rep(long, 4), collapse = " "))),
    "no room"
  )
  expect_match(slide_xml(path, 1), 'sz="4000"', fixed = TRUE)
})

test_that("capitals and letter spacing count towards a title's width", {
  title <- list(width = 8, caps = FALSE, spacing = 0)
  text <- "Island Health stays above the provincial rate"
  plain <- .islh_deck_lines(text, 28, title)
  title$caps <- TRUE
  title$spacing <- 12
  expect_gt(.islh_deck_lines(text, 28, title), plain)
  expect_equal(.islh_deck_lines("Word", 28, title), 1L)
})

test_that("a crowded figure gets smaller text, and others keep the usual", {
  box <- list(width = 11.5, height = 5.06)
  expect_no_message(usual <- .islh_deck_scale(titled("A"), box, 1L))
  expect_equal(usual, 1.75)

  trends <- islh_example_trends()
  areas <- subset(trends, area_level != "HSDA")
  crowded <- islh_trend_plot(areas, layout = "dumbbell", title = "Areas")
  expect_message(
    scale <- .islh_deck_scale(.islh_drop_title(crowded), box, 2L),
    "Figure 2 is crowded"
  )
  expect_lt(scale, 1.4)
  # At that size the figure has the height it asked for.
  expect_no_warning(.islh_check_layout_height(crowded, 5.06, scale))
})

test_that("problems are reported before anything is drawn or written", {
  skip_if_no_deck()
  path <- withr::local_tempfile(fileext = ".pptx")
  template <- blank_template()
  plot <- titled("Rates rose")
  deck <- function(filename = path, figures = plot, ...) {
    islh_pptx_deck(filename, figures, template = template, ...)
  }

  expect_error(deck("deck.ppt"), "must end in")
  expect_error(deck(file.path(tempdir(), "nowhere", "d.pptx")), "folder")
  expect_error(
    islh_pptx_deck(path, plot, template = "missing.potx"),
    "does not exist"
  )
  expect_error(
    islh_pptx_deck(path, plot, template = "template.docx"),
    ".potx"
  )
  expect_error(deck(figures = list()), "list of plots")
  expect_error(deck(figures = list(plot, 1)), "Figure 2 is not a plot")
  expect_error(deck(figures = list(plot, "none.png")), "does not exist")
  expect_error(
    deck(figures = list(plot, titled(NULL), titled(NULL))),
    "Figures 2 and 3 have no title"
  )
  expect_error(deck(figures = titled(NULL)), "Figure 1 has no title")
  expect_error(deck(titles = c("One", "Two")), "one string for each figure")
  expect_error(deck(alt = 1), "one string for each figure")
  expect_error(deck(deck_subtitle = "Alone"), "deck_title")
  expect_error(deck(text_scale = 9), "text_scale")
  expect_false(file.exists(path))
})

test_that("an existing deck and the template are safe", {
  skip_if_no_deck()
  path <- withr::local_tempfile(fileext = ".pptx")
  plot <- titled("Rates rose")
  islh_pptx_deck(path, plot, template = blank_template())
  before <- tools::md5sum(path)
  expect_error(
    islh_pptx_deck(path, plot, template = blank_template()),
    "already exists"
  )
  expect_error(
    islh_pptx_deck(path, plot, template = path, overwrite = TRUE),
    "is the template"
  )
  broken <- plot + ggplot2::aes(y = not_a_column)
  expect_error(
    islh_pptx_deck(
      path,
      list(plot, broken),
      template = blank_template(),
      overwrite = TRUE
    ),
    "Figure 2 could not be drawn"
  )
  expect_identical(tools::md5sum(path), before)
})

test_that("a warning while drawing names the figure", {
  skip_if_no_deck()
  path <- withr::local_tempfile(fileext = ".pptx")
  gap <- titled("Gap") + ggplot2::geom_point(ggplot2::aes(y = c(1, NA, 3)))
  expect_warning(
    islh_pptx_deck(path, list(titled("A"), gap), template = blank_template()),
    "Drawing figure 2"
  )
})
