#' Simulated rates for practising slide figures
#'
#' A long table in the shape the slide figures expect: one row per area and
#' year, 2015 to 2024, for Island Health's 14 local health areas, its 3
#' health service delivery areas, Island Health and British Columbia. Use it
#' to try [islh_trend_plot()], [islh_bar_compare()] and the other slide
#' figures before your own data are ready.
#'
#' **Every number is simulated.** The area names are real; the counts,
#' populations and rates are made up and describe no real condition. HSDA and
#' Island Health rows are the sums of their local health areas, as
#' `islandepi::islh_add_totals()` would build them.
#'
#' @return A data frame with 190 rows and columns `area`, `area_code` (the
#'   LHA or HSDA code, or `NA` for Island Health and BC), `area_level`
#'   (`"LHA"`, `"HSDA"`, `"Island Health"` or `"British Columbia"`), `hsda`,
#'   `period` (the year), `cases`, `population`, `value` (the crude rate per
#'   100,000), and `lower` and `upper` (exact 95% Poisson limits).
#'
#' @examples
#' trends <- islh_example_trends()
#' head(trends)
#' table(trends$area_level)
#'
#' @export
islh_example_trends <- function() {
  lha <- islh_areas("lha")
  hsda <- islh_areas("hsda")
  hsda_codes <- stats::setNames(hsda$code, hsda$name)
  years <- 2015:2024
  n_lha <- nrow(lha)

  # Made-up populations and rates with a gentle rise, a dip in 2020 and 2021,
  # and an area-specific wobble so lines cross now and then.
  population <- round(seq(14000, 98000, length.out = n_lha)[
    c(14, 9, 7, 2, 6, 4, 5, 12, 10, 8, 11, 9, 1, 3)
  ])
  base_rate <- c(
    410,
    360,
    300,
    330,
    450,
    520,
    470,
    430,
    390,
    610,
    380,
    480,
    650,
    560
  )
  rows <- expand.grid(i = seq_len(n_lha), year = years)
  t <- rows$year - min(years)
  dip <- ifelse(rows$year %in% c(2020, 2021), 0.88, 1)
  rate <- base_rate[rows$i] *
    (1 + 0.025 * t) *
    dip *
    (1 + 0.05 * sin(rows$i + t / 1.7))
  pop <- round(population[rows$i] * (1 + 0.012 * t))
  lha_rows <- data.frame(
    area = lha$name[rows$i],
    area_code = lha$code[rows$i],
    area_level = "LHA",
    hsda = lha$hsda[rows$i],
    period = rows$year,
    cases = round(rate * pop / 1e5),
    population = pop,
    stringsAsFactors = FALSE
  )

  total <- function(data, by, area, area_code, area_level, hsda) {
    keys <- unique(data[by])
    out <- lapply(seq_len(nrow(keys)), function(k) {
      match_rows <- Reduce(
        `&`,
        lapply(by, function(col) data[[col]] == keys[[col]][k])
      )
      part <- data[match_rows, , drop = FALSE]
      name <- if (is.null(area)) part$hsda[1] else area
      data.frame(
        area = name,
        area_code = if (is.null(area_code)) unname(hsda_codes[name]) else area_code,
        area_level = area_level,
        hsda = if (is.null(hsda)) part$hsda[1] else hsda,
        period = part$period[1],
        cases = sum(part$cases),
        population = sum(part$population),
        stringsAsFactors = FALSE
      )
    })
    do.call(rbind, out)
  }
  hsda_rows <- total(
    lha_rows,
    c("hsda", "period"),
    NULL,
    NULL,
    "HSDA",
    NULL
  )
  islh_rows <- total(
    lha_rows,
    "period",
    "Island Health",
    NA_character_,
    "Island Health",
    NA_character_
  )

  bc_pop <- round(5.0e6 * (1 + 0.014 * (years - min(years))))
  bc_rate <- 380 *
    (1 + 0.02 * (years - min(years))) *
    ifelse(years %in% c(2020, 2021), 0.9, 1)
  bc_rows <- data.frame(
    area = "British Columbia",
    area_code = NA_character_,
    area_level = "British Columbia",
    hsda = NA_character_,
    period = years,
    cases = round(bc_rate * bc_pop / 1e5),
    population = bc_pop,
    stringsAsFactors = FALSE
  )

  out <- rbind(lha_rows, hsda_rows, islh_rows, bc_rows)
  out$value <- out$cases / out$population * 1e5
  # Exact Poisson limits for the count, on the rate scale.
  out$lower <- ifelse(
    out$cases == 0,
    0,
    stats::qchisq(0.025, 2 * out$cases) / 2
  ) /
    out$population *
    1e5
  out$upper <- stats::qchisq(0.975, 2 * (out$cases + 1)) /
    2 /
    out$population *
    1e5
  rownames(out) <- NULL
  out
}
