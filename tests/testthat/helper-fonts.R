# BC Sans is licensed by the BC government and is not shipped with the
# package; CI runners have neither it nor the Noto Sans fallback. Setup and the
# webfont builder then warn, correctly. Tests that exercise those paths use
# this helper so the expected warning is handled rather than left to surface as
# an unhandled condition in the check log — and so an *unexpected* warning
# still fails the test.

expect_only_font_warnings <- function(expr) {
  warnings <- character()
  result <- withCallingHandlers(
    force(expr),
    warning = function(condition) {
      warnings <<- c(warnings, conditionMessage(condition))
      invokeRestart("muffleWarning")
    }
  )

  unexpected <- warnings[
    !grepl("BC Sans|Noto Sans|font", warnings, ignore.case = TRUE)
  ]
  testthat::expect_equal(
    unexpected,
    character(),
    label = "unexpected warnings"
  )

  invisible(result)
}

# Draws in the default font, so a test does not depend on which fonts are
# installed.
local_font_off <- function(env = parent.frame()) {
  old <- get0("font", .islh_state, inherits = FALSE)
  assign("font", "", envir = .islh_state)
  withr::defer(
    if (is.null(old)) {
      rm("font", envir = .islh_state)
    } else {
      assign("font", old, envir = .islh_state)
    },
    envir = env
  )
}
