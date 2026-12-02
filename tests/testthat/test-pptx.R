test_that("islh_pptx_place() puts a figure at its own size in a frame", {
  skip_if_not_installed("officer")
  skip_if_not_installed("ragg")
  figure <- withr::local_tempfile(fileext = ".png")
  islh_save_plot(figure, ggplot2::ggplot(), preset = "half_width", dpi = 50)

  deck <- officer::read_pptx()
  deck <- officer::add_slide(deck, layout = "Title and Content")
  deck <- islh_pptx_place(
    deck,
    figure,
    frame = "Content Placeholder 2",
    alt = "A figure"
  )
  shapes <- officer::slide_summary(deck)
  expect_equal(nrow(shapes), 1L)
  expect_equal(shapes$cx, 3.15, tolerance = 0.01)
  expect_equal(shapes$cy, 3.5, tolerance = 0.01)
  # Centred in the 9 by 4.95 inch placeholder at (0.5, 1.75).
  expect_equal(shapes$offx, 0.5 + (9 - 3.15) / 2, tolerance = 0.01)
  expect_equal(shapes$offy, 1.75 + (4.95 - 3.5) / 2, tolerance = 0.01)

  deck <- officer::add_slide(deck, layout = "Blank")
  deck <- islh_pptx_place(deck, figure, left = 1, top = 2)
  shapes <- officer::slide_summary(deck)
  expect_equal(c(shapes$offx, shapes$offy), c(1, 2), tolerance = 0.01)

  path <- withr::local_tempfile(fileext = ".pptx")
  print(deck, target = path)
  expect_true(file.exists(path))
})

test_that("islh_pptx_place() warns rather than stretch a figure", {
  skip_if_not_installed("officer")
  skip_if_not_installed("ragg")
  figure <- withr::local_tempfile(fileext = ".png")
  islh_save_plot(figure, ggplot2::ggplot(), preset = "phs_wide", dpi = 30)
  deck <- officer::add_slide(officer::read_pptx(), layout = "Title and Content")
  expect_warning(
    expect_warning(
      islh_pptx_place(deck, figure, frame = "Content Placeholder 2"),
      "larger than"
    ),
    "runs off the slide"
  )
})

test_that("islh_pptx_place() checks its arguments", {
  skip_if_not_installed("officer")
  deck <- officer::read_pptx()
  expect_error(islh_pptx_place("deck", "f.png"), "read_pptx")
  expect_error(islh_pptx_place(deck, "f.png"), "no slides")
  deck <- officer::add_slide(deck, layout = "Blank")
  expect_error(
    islh_pptx_place(deck, "missing.png", left = 1, top = 1),
    "does not exist"
  )
  text <- withr::local_tempfile(fileext = ".png", lines = "not a png")
  expect_error(islh_pptx_place(deck, text, left = 1, top = 1), "not a PNG")
  skip_if_not_installed("ragg")
  figure <- withr::local_tempfile(fileext = ".png")
  islh_save_plot(figure, ggplot2::ggplot(), dpi = 30)
  expect_error(islh_pptx_place(deck, figure), "both")
  expect_error(
    islh_pptx_place(deck, figure, frame = "Nowhere"),
    "No placeholder"
  )
})

test_that("damaged PNG files stop with a message, not a crash or a hang", {
  png_bytes <- function(chunks) {
    signature <- as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a))
    int <- function(x) {
      writeBin(as.integer(x), raw(), size = 4L, endian = "big")
    }
    ihdr <- c(
      int(13L),
      charToRaw("IHDR"),
      int(100L),
      int(50L),
      as.raw(rep(0, 5)),
      int(0L)
    )
    c(signature, ihdr, chunks)
  }
  write_png <- function(bytes) {
    path <- withr::local_tempfile(
      fileext = ".png",
      .local_envir = parent.frame()
    )
    writeBin(bytes, path)
    path
  }
  int <- function(x) writeBin(as.integer(x), raw(), size = 4L, endian = "big")

  negative <- write_png(png_bytes(c(int(-12L), charToRaw("tEXt"))))
  expect_error(.islh_png_size(negative), "does not record its size")

  truncated <- write_png(png_bytes(c(int(9L), charToRaw("pHYs"), int(7874L))))
  expect_error(.islh_png_size(truncated), "does not record its size")

  zero_type <- write_png(png_bytes(c(
    int(0L),
    as.raw(c(0x74, 0, 0x58, 0x74)),
    int(0L)
  )))
  expect_error(.islh_png_size(zero_type), "does not record its size")

  no_pixels <- png_bytes(raw())
  no_pixels[17:20] <- as.raw(0L)
  expect_error(.islh_png_size(write_png(no_pixels)), "not a readable PNG")
})

test_that("an explicit layout is used, and duplicate names are refused", {
  skip_if_not_installed("officer")
  skip_if_not_installed("ragg")
  figure <- withr::local_tempfile(fileext = ".png")
  islh_save_plot(figure, ggplot2::ggplot(), preset = "half_width", dpi = 30)
  deck <- officer::add_slide(officer::read_pptx(), layout = "Title and Content")

  # "Content Placeholder 2" sits elsewhere in "Two Content"; naming that
  # layout uses its position, not the current slide's.
  deck <- islh_pptx_place(
    deck,
    figure,
    frame = "Content Placeholder 2",
    layout = "Two Content"
  )
  props <- officer::layout_properties(deck, layout = "Two Content")
  box <- props[props$ph_label == "Content Placeholder 2", ]
  placed <- officer::slide_summary(deck)
  expect_equal(placed$offx, box$offx + (box$cx - 3.15) / 2, tolerance = 0.01)

  expect_error(
    islh_pptx_place(
      deck,
      figure,
      frame = "Content Placeholder 2",
      layout = "Nope"
    ),
    "no layout called"
  )
})

test_that("an oversize figure's warning names a preset that fits", {
  skip_if_not_installed("officer")
  skip_if_not_installed("ragg")
  figure <- withr::local_tempfile(fileext = ".png")
  islh_save_plot(figure, ggplot2::ggplot(), preset = "phs_wide", dpi = 20)
  deck <- officer::add_slide(officer::read_pptx(), layout = "Title and Content")
  warnings <- character()
  withCallingHandlers(
    islh_pptx_place(deck, figure, frame = "Content Placeholder 2"),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  # The 9 by 4.95 inch frame holds the report preset, 6.5 by 4.2.
  expect_true(any(grepl('preset = "report"', warnings, fixed = TRUE)))
  expect_true(any(grepl("runs off the slide", warnings)))
})
