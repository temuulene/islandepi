test_that("an independent comparison matches poisson.test()", {
  out <- islh_compare_reference(205, 133395, 160, 258999, nested = FALSE)
  exact <- stats::poisson.test(c(205, 160), c(133395, 258999))
  expect_equal(c(out$ratio_lower, out$ratio_upper), as.numeric(exact$conf.int))
  expect_equal(out$ratio, (205 / 133395) / (160 / 258999))
  expect_equal(out$value, 205 / 133395 * 1e5)
  expect_equal(out$direction, "higher")
  expect_equal(out$summary, "2.5 times the British Columbia rate")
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
  expect_equal(out$summary, "19% higher than British Columbia")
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
    "7.9 percentage points higher than British Columbia"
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
  expect_equal(ind$summary, "similar to British Columbia")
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
    "one string"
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
