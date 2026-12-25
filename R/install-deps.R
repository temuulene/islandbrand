#' Install the packages your output format needs
#'
#' Installs whatever [islh_check()] reports as missing or out of date.
#'
#' It cannot install the packages `islandbrand` itself is built on (cli,
#' ggplot2, rlang, scales and systemfonts): R loads those before this function
#' can run. The GitHub install command in the README installs them for you.
#'
#' Island Health laptops block programs run from a user library, which breaks
#' installers that unpack with their own helper binary (`pak` is the usual
#' one), and they have no compiler, so a source build fails too. This uses base
#' R's [utils::install.packages()] with `type = "binary"` on Windows and macOS,
#' which is the route that works there. Linux has no CRAN binaries, so it falls
#' back to the platform default.
#'
#' @param format Output format to install for. `auto` detects Quarto HTML and
#'   DOCX renders; outside a render it selects plot-only setup. `"both"`
#'   installs the HTML and Word stacks together, for a project that renders to
#'   either.
#' @param quiet Suppress the status messages. A warning that packages are
#'   still not ready after installing is given either way.
#' @param interactive Also install optional plotly and reactable dependencies.
#'   Use with `format = "html"` or `format = "both"`. With `"auto"`, the
#'   detected format is used; at the console this selects HTML.
#'
#' @return The packages it tried to install, invisibly. After installing, it
#'   checks again and warns if any of them is still missing or out of date.
#' @export
#'
#' @examples
#' # Report what would be installed without installing it:
#' islh_check("html", quiet = TRUE)$missing
islh_install_deps <- function(
  format = c("auto", "html", "docx", "plots", "both"),
  quiet = FALSE,
  interactive = FALSE
) {
  format <- match.arg(format)
  quiet <- .islh_check_flag(quiet, "quiet")
  interactive <- .islh_check_flag(interactive, "interactive")
  if (interactive && format == "auto") {
    format <- .islh_interactive_format(format)
  }
  if (interactive && !format %in% c("html", "both")) {
    .islh_abort(
      paste0(
        "{.arg interactive} requires {.code format = \"html\"} ",
        "or {.code format = \"both\"}."
      )
    )
  }

  # A project that renders to both formats needs both table stacks. Checking
  # only one leaves the other render to fail at the table chunk.
  checks <- if (format == "both") {
    list(
      islh_check("html", quiet = TRUE, interactive = interactive),
      islh_check("docx", quiet = TRUE)
    )
  } else {
    list(islh_check(format = format, quiet = TRUE, interactive = interactive))
  }
  check <- checks[[1]]
  wanted <- unique(unlist(lapply(checks, function(x) c(x$missing, x$outdated))))

  if (length(wanted) == 0L) {
    if (!isTRUE(quiet)) {
      .islh_inform(c(
        "v" = paste0(
          "Nothing to install; ",
          .islh_format_label(if (format == "both") "both" else check$format),
          " output is ready to go."
        )
      ))
    }
    return(invisible(character()))
  }

  if (!isTRUE(quiet)) {
    .islh_inform(c("i" = "Installing {.pkg {wanted}}."))
  }

  # Linux builds from source because CRAN publishes no Linux binaries; there,
  # asking for "binary" would fail outright.
  type <- if (.islh_binary_platform()) "binary" else getOption("pkgType")

  .islh_install_packages(wanted, type = type)

  # A package already loaded keeps running its old version until R restarts.
  # islandbrand itself loads ggplot2, scales, systemfonts and cli, so an upgrade
  # of any of those is not in effect yet.
  loaded <- intersect(wanted, loadedNamespaces())

  # Check readiness whether or not messages are wanted: a failed install is
  # not a status message.
  after <- if (format == "both") {
    html <- islh_check("html", quiet = TRUE, interactive = interactive)
    docx <- islh_check("docx", quiet = TRUE)
    # Report what is still wrong for either format, not only the first.
    .islh_merge_checks(html, docx)
  } else {
    islh_check(format = check$format, quiet = TRUE, interactive = interactive)
  }
  if (!after$ok) {
    .islh_warn(c(
      "!" = "Some packages are still not ready.",
      .islh_problem_bullets(after)
    ))
  }

  if (!isTRUE(quiet)) {
    if (after$ok) {
      .islh_inform(c("v" = "Done. Run {.code islh_setup()} in your report."))
    }
    if (length(loaded) > 0L) {
      .islh_inform(c(
        "!" = "Restart R before you render: {.pkg {loaded}} {?was/were}
               already loaded, so this session is still using the old
               version{?s}.",
        "i" = "In RStudio, use Session > Restart R."
      ))
    }
  }

  invisible(wanted)
}

# The one place packages are installed, so tests can replace it. Base R's
# installer is the only one that works on a locked-down laptop; see
# `islh_install_deps()`.
.islh_install_packages <- function(packages, type) {
  utils::install.packages(packages, type = type)
}

# One readiness result covering two formats, so a warning names every package
# that is still missing or too old.
.islh_merge_checks <- function(first, second) {
  missing <- unique(c(first$missing, second$missing))
  outdated <- unique(c(first$outdated, second$outdated))
  required <- unique(c(first$required, second$required))
  first$ok <- isTRUE(first$ok) && isTRUE(second$ok)
  first$format <- "both"
  first$required <- required
  first$missing <- missing
  first$outdated <- outdated
  first$install_command <- .islh_install_command(
    if (length(missing) > 0L || length(outdated) > 0L) {
      c(missing, outdated)
    } else {
      required
    }
  )
  first
}
