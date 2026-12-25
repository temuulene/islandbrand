#' Make a ggplot interactive for an HTML report
#'
#' Adds Island Health styling and converts a ggplot to a Plotly widget with
#' hover labels, zooming and a clickable legend. Works with [islh_epi_curve()]
#' and ordinary ggplots. No server or online account is needed.
#'
#' @param plot A ggplot object. Existing layers, scales and data are kept.
#'   Uses the current session theme while [islh_setup()] is active, otherwise
#'   the default Island Health theme. Partial theme tweaks are layered on top.
#'   A supplied complete theme, such as `theme_minimal()` or [theme_islh_map()],
#'   is kept.
#' @param tooltip Fields shown on hover, passed to [plotly::ggplotly()].
#'   Use `"none"` to hide hover labels, or a vector such as `c("x", "y")`.
#'   Epidemic curves use reporting dates and counts, with `"x"`, `"y"`,
#'   `"fill"`, `"facet"`, `"ymin"` and `"ymax"` selecting their fields.
#' @param width,height Widget dimensions in pixels. `NULL` uses the available
#'   width and the renderer's default height. Headings and notes sit outside
#'   these dimensions.
#' @param embed_fonts Embed installed BC Sans faces for readers without the
#'   font. Follows [islh_setup()] by default.
#' @param ... Additional named arguments to [plotly::ggplotly()].
#'
#' @return A `plotly` HTML widget, suitable for further [plotly::layout()] or
#'   [plotly::config()] calls and [htmlwidgets::saveWidget()].
#'
#' @section Reporting:
#' Print the widget as the last expression in a Quarto or R Markdown HTML
#' chunk. For one shareable Quarto file, set `embed-resources: true`.
#' Interactive output requires HTML; in Word or PDF chunks print the original
#' ggplot instead. Titles, subtitles and captions are plain text, placed
#' outside the plotting panel so they remain visible after zooming.
#' Epidemic-curve tooltips show each period's start date, rather than the
#' offset used to centre its bar. Case tiles show the period's group count,
#' and reference layers identify the mean and limits. Year separators have
#' no tooltip. Explicit axis and fill labels are also used in the tooltips.
#' Reference numbers display up to two decimal places without changing the
#' underlying values.
#'
#' A combined plot, such as a patchwork or the `"sparkbar"` and `"hsda"`
#' layouts of [islh_trend_plot()], is refused, because plotly would keep only
#' its last panel.
#'
#' Plotly converts common ggplot layers, but some extension geoms, map
#' coordinates and theme details are not supported. Check the rendered plot
#' before sharing. Use the original plot when conversion is unsuitable.
#'
#' Only pass data approved for inclusion in the report. Widgets embed data in
#' the HTML; hiding a hover field does not remove the underlying values.
#'
#' @examples
#' if (requireNamespace("plotly", quietly = TRUE)) {
#'   p <- ggplot2::ggplot(datasets::mtcars, ggplot2::aes(wt, mpg)) +
#'     ggplot2::geom_point(colour = islh_brand("primary")) +
#'     ggplot2::labs(
#'       title = "Fuel economy", x = "Weight", y = "Miles per gallon"
#'     )
#'   islh_plotly(p, embed_fonts = FALSE)
#' }
#' @export
islh_plotly <- function(
  plot,
  tooltip = "all",
  width = NULL,
  height = NULL,
  embed_fonts = getOption("islh.embed_fonts", TRUE),
  ...
) {
  .islh_check_widget_output()
  .islh_require("plotly", "interactive Island Health plots")
  .islh_require("htmltools", "interactive Island Health plots")
  if (!inherits(plot, "ggplot")) {
    .islh_abort(
      paste0(
        "{.arg plot} must be a ggplot, such as the result of ",
        "{.fn islh_epi_curve}."
      )
    )
  }
  if (inherits(plot, "patchwork")) {
    .islh_abort(c(
      "{.arg plot} combines several plots, and plotly would keep only the last
       one.",
      i = "Convert each plot on its own. For {.fn islh_trend_plot}, use a
           single-plot layout such as {.val dumbbell} or
           {.val small_multiples}."
    ))
  }
  width <- .islh_widget_dimension(width, "width")
  height <- .islh_widget_dimension(height, "height")
  embed_fonts <- .islh_check_flag(embed_fonts, "embed_fonts")
  labels <- lapply(c("title", "subtitle", "caption"), function(name) {
    .islh_widget_label(plot$labels[[name]], paste0("plot label ", name))
  })
  if (!isTRUE(attr(plot$theme, "complete", exact = TRUE))) {
    base <- if (!is.null(.islh_state$setup)) {
      ggplot2::theme_get()
    } else {
      theme_islh()
    }
    plot <- plot + (base + plot$theme)
  }
  plot <- plot + ggplot2::labs(title = NULL, subtitle = NULL, caption = NULL)
  plot <- .islh_drop_empty_layers(plot)
  plot <- .islh_labels_as_text(plot)
  hover <- .islh_prepare_epi_hover(plot, tooltip)
  args <- .islh_widget_args(
    list(p = hover$plot, tooltip = tooltip, width = width, height = height),
    list(...)
  )
  widget <- do.call(plotly::ggplotly, args)
  widget <- .islh_finish_epi_hover(widget, hover$state)
  widget <- .islh_place_plotly_text(widget, plot)
  widget <- .islh_close_open_bands(widget)
  widget <- plotly::config(
    widget,
    displaylogo = FALSE,
    scrollZoom = FALSE,
    responsive = TRUE
  )
  .islh_widget_labels(
    widget,
    labels[[1]],
    labels[[2]],
    labels[[3]],
    embed_fonts
  )
}

# plotly stops on a segment layer that has no rows, such as the leader lines of
# a trend figure whose end labels all sit beside their line. Such a layer draws
# nothing, so leave it out.
.islh_drop_empty_layers <- function(plot) {
  empty <- vapply(
    plot$layers,
    function(layer) is.data.frame(layer$data) && nrow(layer$data) == 0L,
    logical(1)
  )
  plot$layers <- plot$layers[!empty]
  plot
}

# plotly cannot draw geom_label() and leaves it out, which would drop the
# values written on the dumbbell and spotlight figures. Text without the box
# keeps them. Layers are cloned, so the plot passed in is not changed.
.islh_labels_as_text <- function(plot) {
  plot$layers <- lapply(plot$layers, function(layer) {
    if (!inherits(layer$geom, "GeomLabel")) {
      return(layer)
    }
    ggplot2::ggproto(NULL, layer, geom = ggplot2::GeomText)
  })
  plot
}

# A band with no limit on one side, such as a target of 450 or lower, has an
# infinite edge. plotly has no such value and would leave the band out, so end
# it at the edge of its panel, and give it no hover label of its own.
.islh_close_open_bands <- function(widget) {
  widget$x$data <- lapply(widget$x$data, function(trace) {
    open <- FALSE
    for (side in c("x", "y")) {
      at <- trace[[side]]
      if (!is.numeric(at) || !any(is.infinite(at))) {
        next
      }
      name <- trace[[paste0(side, "axis")]]
      number <- if (is.null(name)) "" else sub("^[xy]", "", name)
      range <- widget$x$layout[[paste0(side, "axis", number)]]$range
      if (!is.numeric(range) || length(range) != 2L) {
        next
      }
      at[which(at == -Inf)] <- min(range)
      at[which(at == Inf)] <- max(range)
      trace[[side]] <- at
      open <- TRUE
    }
    if (open) {
      trace$hoverinfo <- "skip"
    }
    trace
  })
  widget
}

# plotly centres every text label on its point, whatever its `hjust`, so a
# label meant to start beside a line's end covers it. Put the labels of layers
# with a fixed `hjust` of 0 or 1 back on their side of the point.
.islh_place_plotly_text <- function(widget, plot) {
  sides <- list(right = character(), left = character())
  for (layer in plot$layers) {
    hjust <- layer$aes_params$hjust
    if (
      !inherits(layer$geom, "GeomText") ||
        !is.numeric(hjust) ||
        length(hjust) != 1L ||
        !hjust %in% c(0, 1)
    ) {
      next
    }
    data <- if (is.data.frame(layer$data)) layer$data else plot$data
    quo <- layer$mapping$label
    if (is.null(quo)) {
      quo <- plot$mapping$label
    }
    labels <- tryCatch(
      as.character(rlang::eval_tidy(quo, data)),
      error = function(condition) character()
    )
    side <- if (hjust == 0) "right" else "left"
    sides[[side]] <- c(sides[[side]], labels)
  }
  widget$x$data <- lapply(widget$x$data, function(trace) {
    if (!identical(trace$mode, "text") || length(trace$text) == 0L) {
      return(trace)
    }
    for (side in names(sides)) {
      if (all(trace$text %in% sides[[side]])) {
        trace$textposition <- paste("middle", side)
        trace$cliponaxis <- FALSE
        break
      }
    }
    trace
  })
  widget
}
