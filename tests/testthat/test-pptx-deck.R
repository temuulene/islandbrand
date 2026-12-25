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

tile <- function(label = "Island Health") {
  islh_stat_callout(
    534.4,
    reference = 448.4,
    direction = "higher",
    label = label,
    reference_label = "BC",
    unit = "per 100,000"
  )
}

# Builds a deck of one slide and returns what is on it.
build_slide <- function(..., path = withr::local_tempfile(fileext = ".pptx")) {
  islh_pptx_deck(
    path,
    islh_slide(...),
    template = blank_template(),
    overwrite = TRUE
  )
  slides_of(path)[[1]]
}

# Whether any two boxes on a slide overlap, or one runs off it. The footer is
# two boxes on purpose: one text on the left and one on the right.
expect_tidy <- function(slide, width = 10, height = 7.5) {
  slide <- slide[-nrow(slide), ]
  right <- slide$offx + slide$cx
  bottom <- slide$offy + slide$cy
  expect_true(all(slide$offx >= 0 & slide$offy >= 0))
  expect_true(all(right <= width & bottom <= height))
  for (i in seq_len(nrow(slide) - 1L)) {
    j <- seq(i + 1L, nrow(slide))
    apart <- right[i] <= slide$offx[j] + 0.01 |
      right[j] <= slide$offx[i] + 0.01 |
      bottom[i] <= slide$offy[j] + 0.01 |
      bottom[j] <= slide$offy[i] + 0.01
    expect_true(all(apart))
  }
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
  # Title, figure, and the two halves of the footer.
  expect_equal(nrow(slides[[1]]), 4L)
  expect_equal(slides[[1]]$text[1], "Rates rose")
  # A line break in a figure's title is a space on the slide.
  expect_equal(slides[[2]]$text[1], "Rates fell")

  # The figure fills the slide between the title and the footer.
  expect_tidy(slides[[1]])
  picture <- slides[[1]][2, ]
  expect_equal(c(picture$offx, picture$cx), c(0.6, 8.8), tolerance = 0.01)
  expect_gt(picture$cy, 5)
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
      islh_slide(titled("First"), alt = "A \"rising\" line"),
      islh_slide(
        titled("Second", alt = "From the plot"),
        title = "Better & <shorter>",
        notes = c("Say this", "Source: simulated")
      ),
      titled("Third")
    ),
    template = blank_template()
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

test_that("a callout and a message fill a column beside the figure", {
  skip_if_no_deck()
  path <- withr::local_tempfile(fileext = ".pptx")
  slide <- build_slide(
    titled("Rates rose"),
    subtitle = "Rate per 100,000",
    message = "The gap has not closed.",
    callout = tile(),
    section = "Overview",
    path = path
  )
  expect_tidy(slide)
  # The order it is read in.
  expect_equal(
    slide$text[c(1, 2, 3, 5)],
    c(
      "Rates rose",
      "Rate per 100,000",
      "",
      "The gap has not closed."
    )
  )
  figure <- slide[3, ]
  callout <- slide[4, ]
  message <- slide[5, ]
  # The callout is text, so it can be edited and read aloud.
  for (part in c("Island Health", "534.4", "per 100,000", "19% higher")) {
    expect_match(callout$text, part, fixed = TRUE)
  }
  expect_gt(callout$offx, figure$offx + figure$cx)
  # Both sides start and end on the same lines.
  expect_equal(callout$offy, figure$offy, tolerance = 0.01)
  expect_equal(
    message$offy + message$cy,
    figure$offy + figure$cy,
    tolerance = 0.01
  )
  xml <- slide_xml(path, 1)
  expect_match(xml, "Overview", fixed = TRUE)
  expect_match(xml, 'type="slidenum"', fixed = TRUE)
})

test_that("a message alone, and two callouts, also fit", {
  skip_if_no_deck()
  alone <- build_slide(titled("Rates rose"), message = "The gap is open.")
  expect_tidy(alone)
  # Across the bottom, under a figure as wide as the slide allows.
  expect_equal(alone$cx[2:3], c(8.8, 8.8), tolerance = 0.01)
  expect_gt(alone$offy[3], alone$offy[2] + alone$cy[2])

  two <- build_slide(
    titled("Rates rose"),
    message = "The gap is widest in the north, and has been for years.",
    callout = list(tile("North Island"), tile("Central Island")),
    section = "Overview"
  )
  expect_equal(nrow(two), 7L)
  expect_tidy(two)
})

test_that("a callout's text shrinks to fit its card", {
  callout <- attr(tile(), "islh_callout")
  spec <- list(grow = 1, style = islh_deck_style())
  size <- function(card, part = 2) {
    text <- .islh_deck_card(callout, card, spec)[[part]]
    text <- text[[length(text)]]
    as.numeric(sub('.*sz="([0-9]+)".*', "\\1", text)) / 100
  }
  # Wide enough for any font the test machine has.
  expect_equal(size(list(width = 5, height = 4)), 54)
  expect_lt(size(list(width = 1.8, height = 4)), 54)
  # The large type gives way before the small type does.
  short <- list(width = 5, height = 1.7)
  expect_lt(size(short), 54)
  expect_equal(size(short, 4), 14)
  expect_lt(size(list(width = 5, height = 1.2), 4), 14)
  # The arrow and comparison are left out when there are none.
  plain <- attr(islh_stat_callout(12), "islh_callout")
  expect_length(.islh_deck_card(plain, list(width = 3, height = 2), spec), 1L)
})

test_that("a style changes the whole deck", {
  skip_if_no_deck()
  path <- withr::local_tempfile(fileext = ".pptx")
  slide <- islh_slide(titled("Rates rose"), callout = tile())
  build <- function(...) {
    islh_pptx_deck(
      path,
      slide,
      template = blank_template(),
      style = islh_deck_style(...),
      overwrite = TRUE
    )
    slides_of(path)[[1]]
  }
  usual <- build()
  expect_match(
    slide_xml(path, 1),
    sub("#", "", islh_hex("blue", 96)),
    fixed = TRUE
  )
  changed <- build(
    callout_colour = "yellow",
    title_size = 40,
    column_width = 0.4,
    margin = 1,
    footer = FALSE
  )
  xml <- slide_xml(path, 1)
  expect_match(xml, "FFFF00", fixed = TRUE)
  # Dark text on a light colour.
  expect_match(xml, sub("#", "", islh_hex("blue", 20)), fixed = TRUE)
  expect_match(xml, 'sz="4000"', fixed = TRUE)
  expect_equal(changed$cx[3], 0.4 * 8, tolerance = 0.01)
  expect_equal(nrow(changed), nrow(usual) - 2L)
})

test_that("islh_deck_style() checks its values", {
  expect_s3_class(islh_deck_style(), "islh_deck_style")
  expect_error(islh_deck_style(title_size = 200), "from 16 to 60")
  expect_error(islh_deck_style(message_colour = "pinkish"), "one colour")
  expect_error(islh_deck_style(footer = NA), "footer")
  expect_message(print(islh_deck_style()), "title_size: 30")
  skip_if_no_deck()
  expect_error(
    islh_pptx_deck(
      tempfile(fileext = ".pptx"),
      titled("A"),
      template = blank_template(),
      style = "blue"
    ),
    "islh_deck_style"
  )
})

test_that("two figures sit side by side under their own titles", {
  skip_if_no_deck()
  long <- "A much longer title that has to run to a second line here"
  slide <- build_slide(
    list(titled("Left"), titled(long)),
    title = "Both rose",
    message = "What this means."
  )
  expect_tidy(slide)
  expect_equal(
    slide$text[1:6],
    c("Both rose", "Left", "", long, "", "What this means.")
  )
  figures <- slide[c(3, 5), ]
  expect_equal(figures$offy[1], figures$offy[2])
  expect_equal(figures$cx[1], figures$cx[2])
  # The message runs below both.
  expect_gt(slide$offy[6], max(figures$offy + figures$cy))

  expect_message(
    beside <- build_slide(
      list(titled(NULL), titled(NULL)),
      title = "Both rose",
      callout = tile()
    ),
    "has little room"
  )
  expect_tidy(beside)
  expect_equal(nrow(beside), 6L)
  expect_gt(beside$offx[4], beside$offx[3] + beside$cx[3])
})

test_that("messages share the size that the longest one needs", {
  skip_if_no_deck()
  path <- withr::local_tempfile(fileext = ".pptx")
  sizes <- function(...) {
    slides <- lapply(c(...), function(message) {
      islh_slide(titled("Rates rose"), message = message, callout = tile())
    })
    islh_pptx_deck(path, slides, template = blank_template(), overwrite = TRUE)
    vapply(
      seq_along(slides),
      function(i) {
        found <- regmatches(
          slide_xml(path, i),
          gregexpr('sz="[0-9]+"', slide_xml(path, i))
        )[[1]]
        # The two last are in the footer.
        as.numeric(gsub("[^0-9]", "", rev(found)[3])) / 100
      },
      numeric(1)
    )
  }
  expect_equal(sizes("Short."), 26)
  long <- paste(rep("The gap is still open.", 7), collapse = " ")
  shared <- sizes("Short.", long)
  expect_equal(shared[1], shared[2])
  expect_lt(shared[1], 26)
  expect_gte(shared[1], 16)
  expect_warning(sizes(strrep(paste0(long, " "), 4)), "too long for its space")
})

test_that("islh_slide() checks what it is given", {
  plot <- titled("Rates rose")
  expect_s3_class(islh_slide(plot), "islh_slide")
  expect_equal(islh_slide(plot)$title, "Rates rose")
  expect_error(islh_slide(titled(NULL)), "no title")
  expect_error(islh_slide(list(plot, plot)), "two figures needs a")
  expect_error(islh_slide(list(plot, plot, plot), title = "A"), "two")
  expect_error(islh_slide(1, title = "A"), "plot")
  expect_error(islh_slide("none.png", title = "A"), "does not exist")
  expect_error(islh_slide(tile(), title = "A"), "callout")
  expect_error(islh_slide(plot, callout = plot), "islh_stat_callout")
  expect_error(islh_slide(plot, callout = list(tile(), tile(), tile())), "two")
  expect_error(islh_slide(plot, alt = c("a", "b")), "one string for each")
  expect_error(islh_slide(plot, notes = 1), "must be text")
  expect_error(islh_slide(plot, message = 1), "message")
  expect_message(print(islh_slide(plot, callout = tile())), "1 callout")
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
    list(islh_slide(titled("Old one"), notes = "Old note"), titled("Old two")),
    template = blank_template()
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
    list(titled("A plot"), islh_slide(figure, title = "A saved figure")),
    template = blank_template()
  )
  picture <- slides_of(path)[[2]][2, ]
  expect_equal(c(picture$cx, picture$cy), c(3.15, 3.5), tolerance = 0.01)
  expect_equal(picture$offx + picture$cx / 2, 5, tolerance = 0.01)

  islh_save_plot(figure, ggplot2::ggplot(), width = 9.2, height = 5, dpi = 30)
  expect_warning(
    islh_pptx_deck(
      path,
      islh_slide(figure, title = "Too tall"),
      template = blank_template(),
      overwrite = TRUE
    ),
    "\"Too tall\" was saved at 9.20 by 5.00 inches"
  )
})

test_that("a layout can be chosen", {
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
  expect_equal(build(layout = "Title Only")$cx, 8.8, tolerance = 0.01)
  expect_error(build(layout = "Nope"), "no layout called")
  expect_error(build(layout = "Blank"), "has no title")
})

test_that("a long title gets a second line and the figure makes room", {
  skip_if_no_deck()
  path <- withr::local_tempfile(fileext = ".pptx")
  long <- paste(rep("Rates rose again", 6), collapse = " ")
  build <- function(title, ...) {
    islh_pptx_deck(
      path,
      titled(title),
      template = blank_template(),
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
  expect_match(slide_xml(path, 1), 'sz="3000"', fixed = TRUE)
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

test_that("a crowded or narrow figure gets smaller text", {
  box <- list(width = 11.5, height = 5.06)
  scale <- function(plots, boxes) .islh_deck_scale(plots, boxes, 1, "Areas")
  expect_equal(scale(list(titled("A")), list(box)), 1.75)
  # A larger slide gets larger text to match.
  big <- list(width = 17.25, height = 7.6)
  expect_equal(.islh_deck_scale(list(titled("A")), list(big), 1.5, "A"), 2.62)
  narrow <- list(width = 5.5, height = 4)
  expect_lt(scale(list(titled("A"), titled("B")), list(narrow, narrow)), 1.6)

  trends <- islh_example_trends()
  areas <- subset(trends, area_level != "HSDA")
  crowded <- islh_trend_plot(areas, layout = "dumbbell", title = "Areas")
  bare <- .islh_drop_title(crowded)
  expect_no_message(size <- scale(list(bare), list(box)))
  expect_lt(size, 1.4)
  # At that size the figure has the height it asked for.
  expect_no_warning(.islh_check_layout_height(bare, 5.06, size))
  expect_message(
    scale(list(bare), list(list(width = 5, height = 3))),
    "\"Areas\" has little room"
  )
})

test_that("problems are reported before anything is drawn or written", {
  skip_if_no_deck()
  path <- withr::local_tempfile(fileext = ".pptx")
  template <- blank_template()
  plot <- titled("Rates rose")
  deck <- function(filename = path, slides = plot, ...) {
    islh_pptx_deck(filename, slides, template = template, ...)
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
  expect_error(deck(slides = list()), "list of slides")
  expect_error(deck(slides = list(plot, 1)), "Item 2 .* is not a slide")
  expect_error(deck(slides = list(plot, titled(NULL))), "Item 2")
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
    "slide \"Rates rose\" could not be drawn"
  )
  expect_identical(tools::md5sum(path), before)
})

test_that("a warning while drawing names the slide", {
  skip_if_no_deck()
  path <- withr::local_tempfile(fileext = ".pptx")
  gap <- titled("Gap") + ggplot2::geom_point(ggplot2::aes(y = c(1, NA, 3)))
  expect_warning(
    islh_pptx_deck(path, list(titled("A"), gap), template = blank_template()),
    "Drawing slide \"Gap\""
  )
})

test_that("alternative text is escaped once, whatever the officer version", {
  text <- "Ages <20 & \"other\""
  old <- .islh_officer_alt(text, package_version("0.7.6"))
  expect_equal(old, "Ages &lt;20 &amp; &quot;other&quot;")
  expect_equal(.islh_officer_alt(text, package_version("0.7.9")), text)

  skip_if_no_deck()
  path <- withr::local_tempfile(fileext = ".pptx")
  islh_pptx_deck(path, titled("Heart & lung, ages <20"), blank_template())
  expect_match(
    slide_xml(path, 1),
    'descr="Heart &amp; lung, ages &lt;20"',
    fixed = TRUE
  )
})
