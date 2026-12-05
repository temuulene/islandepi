test_that("an independent comparison matches poisson.test()", {
  out <- islh_compare_reference(205, 133395, 160, 258999, nested = FALSE)
  exact <- stats::poisson.test(c(205, 160), c(133395, 258999))
  expect_equal(c(out$ratio_lower, out$ratio_upper), as.numeric(exact$conf.int))
  expect_equal(out$ratio, (205 / 133395) / (160 / 258999))
  expect_equal(out$value, 205 / 133395 * 1e5)
  expect_equal(out$direction, "higher")
  expect_equal(out$summary, "2.5 times the BC rate")
})

test_that("a nested comparison converts the interval for the rest", {
  out <- islh_compare_reference(4950, 930000, 25600, 5700000, nested = TRUE)
  rest <- stats::poisson.test(
    c(4950, 25600 - 4950),
    c(930000, 5700000 - 930000)
  )
  w <- 930000 / 5700000
  converted <- rest$conf.int / (w * rest$conf.int + 1 - w)
  expect_equal(c(out$ratio_lower, out$ratio_upper), as.numeric(converted))
  expect_equal(out$ratio, (4950 / 930000) / (25600 / 5700000))
  expect_equal(out$reference_value, 25600 / 5700000 * 1e5)
  expect_equal(out$summary, "19% higher than BC")
  # The area pulls the reference towards itself, so the ratio to the whole is
  # nearer 1 than the ratio to the rest.
  expect_lt(out$ratio, rest$estimate)
})

test_that("a nested interval reaches 1 / w when every case is in the area", {
  out <- islh_compare_reference(10, 1000, 10, 4000, nested = TRUE)
  expect_equal(out$ratio, 4)
  expect_equal(out$ratio_upper, 4)
  expect_gt(out$ratio_lower, 1)
})

test_that("proportions are compared in percentage points", {
  out <- islh_compare_reference(
    7320,
    10000,
    39180,
    60000,
    nested = TRUE,
    type = "proportion",
    per = 100
  )
  expect_equal(out$value, 73.2)
  expect_equal(out$reference_value, 65.3)
  expect_equal(out$difference, 7.9)
  expect_equal(
    out$summary,
    "7.9 percentage points higher than BC"
  )
  own <- islh_proportion(7320, 10000, per = 100)
  expect_equal(c(out$lower, out$upper), c(own$lower, own$upper))

  # Katz interval against an independent reference.
  ind <- islh_compare_reference(
    30,
    100,
    20,
    100,
    nested = FALSE,
    type = "proportion"
  )
  se <- sqrt(1 / 30 - 1 / 100 + 1 / 20 - 1 / 100)
  expect_equal(ind$ratio_lower, exp(log(1.5) - stats::qnorm(0.975) * se))
  expect_equal(ind$direction, "similar")
  expect_equal(ind$summary, "similar to BC")
  expect_message(
    zero <- islh_compare_reference(
      0,
      100,
      20,
      100,
      nested = FALSE,
      type = "proportion"
    ),
    "no events"
  )
  expect_true(is.na(zero$ratio_lower))
  expect_true(is.na(zero$direction))
})

test_that("islh_compare_reference() works row by row in mutate()", {
  areas <- dplyr::tibble(
    area = c("A", "B"),
    cases = c(10, 300),
    population = c(1e5, 1e5)
  )
  out <- dplyr::mutate(
    areas,
    islh_compare_reference(cases, population, 25000, 5.7e6, nested = TRUE) |>
      dplyr::select(ratio, direction)
  )
  expect_equal(out$direction, c("lower", "lower"))
})

test_that("islh_compare_reference() checks its inputs", {
  expect_error(islh_compare_reference(1, 10, 2, 20), "nested")
  expect_error(
    islh_compare_reference(5, 10, 2, 20, nested = TRUE),
    "contain the area"
  )
  expect_error(
    islh_compare_reference(1, 10, 2, 20, nested = NA),
    "TRUE or FALSE"
  )
  expect_error(
    islh_compare_reference(1:2, 10, 1:3, 20, nested = FALSE),
    "length"
  )
  expect_error(
    islh_compare_reference(1, 10, 2, 20, nested = FALSE, reference_name = 1),
    "non-empty string"
  )
})

test_that("islh_pct_change() gives the change as a percentage", {
  expect_equal(islh_pct_change(31, 22), (31 - 22) / 22 * 100)
  expect_equal(islh_pct_change(c(11, 9), 10), c(10, -10))
  expect_true(is.na(islh_pct_change(5, 0)))
  expect_error(islh_pct_change("5", 1), "numeric")
  expect_error(islh_pct_change(1:2, 1:3), "length")
})

test_that("islh_disparity_ratio() compares the highest and lowest areas", {
  rates <- data.frame(
    year = rep(1:2, each = 3),
    area = rep(c("A", "B", "C"), 2),
    rate = c(100, 250, 300, 50, 50, 0)
  )
  out <- suppressMessages(islh_disparity_ratio(rates, rate, area, by = year))
  expect_equal(out$highest_area, c("C", "A, B"))
  expect_equal(out$ratio, c(3, NA))
  expect_equal(out$difference, c(200, 50))
  expect_equal(out$n_areas, c(3L, 3L))
  expect_message(islh_disparity_ratio(rates, rate, area, by = year), "zero")

  rates$area[1] <- "Island Health"
  expect_error(islh_disparity_ratio(rates, rate, area, by = year), "comparator")
  expect_error(islh_disparity_ratio(rates, area, rate), "numeric")
})

test_that("islh_pyll() adds years lost before the limit", {
  out <- islh_pyll(c(22, 47, 68, 81, 90))
  expect_equal(out$pyll, (75 - 22) + (75 - 47) + (75 - 68))
  expect_equal(out$deaths, 5)
  expect_equal(out$deaths_before_limit, 3)

  grouped <- islh_pyll(c(2.5, 70, 80), deaths = c(2, 3, 4), population = 1000)
  expect_equal(grouped$pyll, 2 * 72.5 + 3 * 5)
  expect_equal(grouped$pyll_rate, grouped$pyll / 1000 * 1000)

  by_group <- dplyr::summarise(
    dplyr::tibble(g = c("a", "a", "b"), age = c(70, 80, 50)),
    islh_pyll(age),
    .by = g
  )
  expect_equal(by_group$pyll, c(5, 25))

  expect_error(islh_pyll(c(50, NA)), "missing")
  expect_error(islh_pyll(-1), "negative")
  expect_error(islh_pyll(50, deaths = 1:2), "same length")
  expect_error(islh_pyll(50, deaths = 0.5), "whole")
})

test_that("nested proportion ratios match the transformed Katz interval", {
  out <- islh_compare_reference(
    7320,
    10000,
    39180,
    60000,
    nested = TRUE,
    type = "proportion"
  )
  # Island Health against the rest of the reference.
  x <- 7320
  nx <- 10000
  z <- 39180 - 7320
  nz <- 60000 - 10000
  log_ratio <- log((x / nx) / (z / nz))
  se <- sqrt(1 / x - 1 / nx + 1 / z - 1 / nz)
  rest <- exp(log_ratio + c(-1, 1) * stats::qnorm(0.975) * se)
  w <- nx / 60000
  expect_equal(c(out$ratio_lower, out$ratio_upper), rest / (w * rest + 1 - w))
  expect_equal(out$ratio, (7320 / 10000) / (39180 / 60000))
})

test_that("impossible proportion inputs stop", {
  expect_error(
    islh_compare_reference(0, 10, 0, 0, nested = FALSE, type = "proportion"),
    "reference_population. must be positive"
  )
  expect_error(
    islh_compare_reference(
      5,
      10,
      120,
      100,
      nested = FALSE,
      type = "proportion"
    ),
    "must not be larger"
  )
  expect_error(
    islh_compare_reference(5, 10, 20, 20, nested = TRUE, type = "proportion"),
    "more\\s+events than people"
  )
  both_full <- islh_compare_reference(
    10,
    10,
    20,
    20,
    nested = FALSE,
    type = "proportion"
  )
  expect_equal(c(both_full$ratio_lower, both_full$ratio_upper), c(1, 1))
  expect_equal(both_full$direction, "similar")
})

test_that("rates with no cases, and lower areas, read sensibly", {
  out <- islh_compare_reference(0, 1e5, 100, 1e5, nested = FALSE)
  expect_equal(out$ratio, 0)
  expect_equal(out$ratio_lower, 0)
  expect_equal(out$direction, "lower")
  expect_equal(out$summary, "100% lower than BC")
  none <- islh_compare_reference(5, 1e5, 0, 1e5, nested = FALSE)
  expect_true(is.na(none$ratio))
  expect_true(is.na(none$summary))
  lower <- islh_compare_reference(300, 1e5, 25000, 5.7e6, nested = TRUE)
  expect_match(lower$summary, "% lower than BC$")
})

test_that("a nested message names the rest of the reference", {
  expect_message(
    islh_compare_reference(5, 10, 5, 20, nested = TRUE, type = "proportion"),
    "rest of the reference"
  )
})

test_that("a tiny real difference is not written as 0.0%", {
  out <- islh_compare_reference(1000400, 1e9, 1e6, 1e9, nested = FALSE)
  expect_equal(out$direction, "similar")
  # A 0.04% difference on 100 million cases is clear (z about 2.8), so the
  # phrase is tested end to end.
  big <- islh_compare_reference(100040000, 1e10, 1e8, 1e10, nested = FALSE)
  expect_equal(big$direction, "higher")
  expect_equal(big$summary, "less than 0.1% higher than BC")
  expect_equal(islandepi:::.islh_format_change(0.04, "%"), "less than 0.1%")
  expect_equal(islandepi:::.islh_format_change(0, "%"), "0.0%")
  expect_equal(
    islandepi:::.islh_format_change(c(9.94, 9.95, 1.99), "%"),
    c("9.9%", "10%", "2.0%")
  )
})

test_that("rounding fixes binary error without moving real values", {
  round_half_up <- islandepi:::.islh_round_half_up
  expect_equal(round_half_up(1.005 * 100, 0), 101)
  expect_equal(round_half_up(0.25, 1), 0.3)
  expect_equal(round_half_up(0.49999999, 0), 0)
  expect_equal(round_half_up(9.94999999, 1), 9.9)
  expect_equal(round_half_up(-0.25, 1), -0.3)
})

test_that("a blank reference name is refused", {
  expect_error(
    islh_compare_reference(1, 10, 2, 20, nested = FALSE, reference_name = " "),
    "non-empty"
  )
})

test_that("islh_disparity_ratio() handles names, ties, gaps and levels", {
  rates <- data.frame(area = c("A", "B", "C"), highest = c(10, 10, 30))
  out <- islh_disparity_ratio(rates, value = highest, area = area)
  expect_equal(out$lowest_area, "A, B")
  expect_equal(out$lowest, 10)
  expect_equal(out$ratio, 3)

  expect_message(
    single <- islh_disparity_ratio(
      data.frame(area = c("A", "B"), v = c(5, NA)),
      v,
      area
    ),
    "fewer than two"
  )
  expect_true(is.na(single$ratio))
  expect_equal(single$n_areas, 1L)

  empty_year <- data.frame(
    year = c(1, 1, 2, 2),
    area = c("A", "B"),
    v = c(1, 2, NA, NA)
  )
  out <- suppressMessages(islh_disparity_ratio(empty_year, v, area, by = year))
  expect_equal(nrow(out), 2L)
  expect_equal(out$n_areas, c(2L, 0L))

  expect_error(
    islh_disparity_ratio(data.frame(area = c("A", NA), v = 1:2), v, area),
    "missing or blank"
  )
  expect_error(
    islh_disparity_ratio(data.frame(area = c("A", "A"), v = 1:2), v, area),
    "more than one row"
  )
  expect_error(
    islh_disparity_ratio(data.frame(area = c("A", "B"), v = c(-1, 2)), v, area),
    "negative"
  )
  expect_error(
    islh_disparity_ratio(
      data.frame(area = c("A", "B"), v = c(Inf, 2)),
      v,
      area
    ),
    "finite"
  )
  expect_error(
    islh_disparity_ratio(data.frame(year = 1, v = 1), v, year, by = year),
    "cannot be both"
  )
  mixed <- data.frame(
    area = c("Comox Valley", "North Vancouver Island"),
    v = 1:2
  )
  expect_error(islh_disparity_ratio(mixed, v, area), "different levels")
  levelled <- data.frame(
    area = c("A", "B"),
    area_level = c("LHA", "HSDA"),
    v = 1:2
  )
  expect_error(islh_disparity_ratio(levelled, v, area), "different levels")
})

test_that("islh_pct_change() handles signs, gaps and missing arguments", {
  expect_true(is.na(islh_pct_change(5, -2)))
  expect_true(is.na(islh_pct_change(NA_real_, 2)))
  expect_true(is.na(islh_pct_change(5, NA_real_)))
  expect_error(islh_pct_change(Inf, 2), "finite")
  expect_identical(islh_pct_change(numeric(0), numeric(0)), numeric(0))
  value <- 99
  expect_error(islh_pct_change(reference = 2))
})

test_that("islh_pyll() handles the limit, offsets and denominators", {
  expect_equal(islh_pyll(75)$pyll, 0)
  expect_equal(islh_pyll(75)$deaths_before_limit, 0)
  expect_equal(islh_pyll(0)$pyll, 75)
  expect_equal(islh_pyll(numeric(0))$deaths, 0)
  expect_equal(islh_pyll(c(80, 90))$pyll, 0)
  expect_equal(islh_pyll(60, limit = 70)$pyll, 10)
  expect_equal(islh_pyll(74, age_offset = 0.5)$pyll, 0.5)
  rate <- islh_pyll(c(50, 60), population = 2000, per = 100000)
  expect_equal(rate$pyll_rate, 40 / 2000 * 100000)
  expect_error(islh_pyll(50, population = 0), "positive")
  expect_error(islh_pyll(1:3, population = 1:3), "sum\\(population\\)")
  expect_error(islh_pyll(50, age_offset = 1), "age_offset")
})

test_that("mixed levels are caught by short name and code, within groups", {
  short <- data.frame(area = c("Comox Valley", "North Island"), v = 1:2)
  expect_error(islh_disparity_ratio(short, v, area), "different levels")
  coded <- data.frame(area = c("431", "43"), v = 1:2)
  expect_error(islh_disparity_ratio(coded, v, area), "different levels")

  # Each level compared within itself, in one call.
  both <- data.frame(
    area_level = rep(c("LHA", "HSDA"), each = 2),
    area = c("Comox Valley", "Oceanside", "North Island", "Central Island"),
    v = c(5, 10, 6, 9)
  )
  out <- islh_disparity_ratio(both, v, area, by = area_level)
  expect_equal(out$ratio, c(2, 1.5))
})

test_that("the PYLL population hint covers line lists", {
  expect_error(
    islh_pyll(c(50, 60), population = c(1000, 1000)),
    "unique\\(population\\)"
  )
})

test_that("islh_compare_reference() area_names controls reference wording", {
  short <- islh_compare_reference(
    4950,
    930000,
    25600,
    5700000,
    nested = TRUE,
    area_names = "short"
  )
  official <- islh_compare_reference(
    4950,
    930000,
    25600,
    5700000,
    nested = TRUE,
    reference_name = "B.C.",
    area_names = "official"
  )
  as_is <- islh_compare_reference(
    4950,
    930000,
    25600,
    5700000,
    nested = TRUE,
    reference_name = "B.C.",
    area_names = "as_is"
  )
  expect_equal(short$summary, "19% higher than BC")
  expect_equal(short$reference_name, "British Columbia")
  expect_equal(official$summary, "19% higher than British Columbia")
  expect_equal(official$reference_name, "B.C.")
  expect_equal(as_is$summary, "19% higher than B.C.")

  hsda_short <- islh_compare_reference(
    20,
    10000,
    20,
    10000,
    nested = FALSE,
    reference_name = "South Vancouver Island"
  )
  expect_equal(hsda_short$summary, "similar to South Island")

  hsda_official <- islh_compare_reference(
    20,
    10000,
    20,
    10000,
    nested = FALSE,
    reference_name = "South Island",
    area_names = "official"
  )
  expect_equal(hsda_official$summary, "similar to South Vancouver Island")

  canada <- islh_compare_reference(
    20,
    10000,
    20,
    10000,
    nested = FALSE,
    reference_name = "Canada"
  )
  expect_equal(canada$summary, "similar to Canada")
})

test_that("islh_disparity_ratio() refuses every Island Health and BC alias", {
  aliases <- c(
    "B.C.",
    "Province of British Columbia",
    "Island Health Authority",
    "Vancouver Island Health Authority"
  )
  for (alias in aliases) {
    rates <- data.frame(
      area = c("Greater Victoria", "Oceanside", alias),
      rate = c(1, 2, 3)
    )
    expect_error(
      islh_disparity_ratio(rates, rate, area),
      "comparator",
      info = alias
    )
  }
})
