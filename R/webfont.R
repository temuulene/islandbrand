.islh_bc_sans_webfont_css <- function(refresh = FALSE) {
  if (
    !isTRUE(refresh) &&
      exists("webfont_css", envir = .islh_state, inherits = FALSE)
  ) {
    return(.islh_state$webfont_css)
  }

  .islh_require("base64enc", "embedding BC Sans in HTML output")

  if (isTRUE(refresh)) {
    systemfonts::reset_font_cache()
  }
  installed <- systemfonts::system_fonts()
  faces <- data.frame(
    name = c(
      "BCSans-Regular",
      "BCSans-Italic",
      "BCSans-Bold",
      "BCSans-BoldItalic"
    ),
    style = c("normal", "italic", "normal", "italic"),
    weight = c(400L, 400L, 700L, 700L)
  )
  faces$path <- installed$path[match(faces$name, installed$name)]

  if (anyNA(faces$path)) {
    .islh_warn(c(
      "BC Sans could not be embedded in the HTML output.",
      i = "Missing font {?face/faces}: {.val {faces$name[is.na(faces$path)]}}."
    ))
    .islh_state$webfont_css <- ""
    return("")
  }

  css <- vapply(
    seq_len(nrow(faces)),
    function(i) {
      encoded <- base64enc::base64encode(faces$path[[i]])
      # The installed files can be TrueType, OpenType or web fonts. A browser
      # drops a face whose declared format does not match its bytes.
      kind <- .islh_font_kind(faces$path[[i]])
      paste0(
        "@font-face {\n",
        "  font-family: \"BC Sans\";\n",
        "  font-style: ",
        faces$style[[i]],
        ";\n",
        "  font-weight: ",
        faces$weight[[i]],
        ";\n",
        "  src: url(\"data:",
        kind$mime,
        ";base64,",
        encoded,
        "\") format(\"",
        kind$format,
        "\");\n",
        "}"
      )
    },
    character(1)
  )

  license_notice <- paste0(
    "/* BC Sans: Copyright 2015 Google Inc. and 2023 Province of B.C.\n",
    "   Licensed under the SIL Open Font License 1.1:\n",
    "   https://openfontlicense.org/open-font-license-official-text/ */"
  )
  .islh_state$webfont_css <- paste(c(license_notice, css), collapse = "\n")
  .islh_state$webfont_css
}

# The MIME type and CSS format name for a font file, from its extension.
.islh_font_kind <- function(path) {
  switch(
    tolower(tools::file_ext(path)),
    woff2 = list(mime = "font/woff2", format = "woff2"),
    woff = list(mime = "font/woff", format = "woff"),
    otf = list(mime = "font/otf", format = "opentype"),
    list(mime = "font/ttf", format = "truetype")
  )
}

# Adds BC Sans to the document being knitted. knitr's metadata belongs to one
# render, so this runs every time: a session that renders two reports must
# register the font in both. Rendering removes duplicates by name, so a
# second call within one document costs nothing.
.islh_register_webfont_dependency <- function() {
  .islh_require("htmltools", "registering BC Sans with a Quarto HTML document")
  .islh_require("knitr", "registering BC Sans with a Quarto HTML document")

  css <- .islh_bc_sans_webfont_css()
  if (!nzchar(css)) {
    return(FALSE)
  }

  dependency_dir <- file.path(
    tempdir(),
    paste0("islandbrand-", islh_version())
  )
  dir.create(dependency_dir, recursive = TRUE, showWarnings = FALSE)
  css_file <- file.path(dependency_dir, "bc-sans.css")
  writeLines(css, css_file, useBytes = TRUE)

  dependency <- htmltools::htmlDependency(
    name = "islh-bc-sans",
    version = as.character(islh_version()),
    src = c(file = dependency_dir),
    stylesheet = basename(css_file),
    all_files = FALSE
  )
  knitr::knit_meta_add(list(dependency))
  .islh_state$webfont_document <- .islh_current_input()
  TRUE
}

# Whether the document being knitted right now already carries BC Sans. The
# islh.document_webfont option outlives the render that set it, so on its own
# it would stop a table exported later in the same session, or knitted into
# another document, from embedding the font it needs.
.islh_document_has_webfont <- function() {
  if (!isTRUE(getOption("islh.document_webfont", FALSE))) {
    return(FALSE)
  }
  if (!isTRUE(getOption("knitr.in.progress", FALSE))) {
    return(FALSE)
  }
  registered <- .islh_state$webfont_document
  current <- .islh_current_input()
  !is.null(registered) && !is.null(current) && identical(registered, current)
}

.islh_current_input <- function() {
  if (!requireNamespace("knitr", quietly = TRUE)) {
    return(NULL)
  }
  tryCatch(knitr::current_input(dir = TRUE), error = function(e) NULL)
}
