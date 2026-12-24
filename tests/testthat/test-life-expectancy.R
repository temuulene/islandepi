# The arithmetic is checked against PHEindicatormethods, against published
# Statistics Canada figures for BC, and against cases with a known answer.

bounds <- c(0, 1, seq(5, 90, by = 5))

# The example in PHEindicatormethods' own tests (version 2.1.2), with the
# results it expects, which come from Public Health England's life expectancy
# calculator.
phe <- data.frame(
  age = bounds,
  deaths = c(
    17,
    9,
    4,
    8,
    20,
    15,
    24,
    33,
    50,
    71,
    100,
    163,
    263,
    304,
    536,
    872,
    1390,
    1605,
    1936,
    1937
  ),
  population = c(
    7060,
    35059,
    46974,
    48489,
    43219,
    38561,
    46009,
    57208,
    61435,
    55601,
    50209,
    56416,
    46411,
    39820,
    37978,
    37039,
    33288,
    23306,
    11936,
    11936
  )
)

test_that("islh_life_expectancy() matches the PHE calculator at every age", {
  out <- islh_life_expectancy(
    phe,
    deaths,
    population,
    age,
    at_age = bounds
  )
  expect_equal(
    out$life_expectancy,
    c(
      80.16960813,
      79.36245674,
      75.44193645,
      70.47299936,
      65.52909542,
      60.67510088,
      55.78835987,
      50.92752727,
      46.06740425,
      41.24505636,
      36.49322717,
      31.83343842,
      27.26027992,
      22.9719144,
      18.76856852,
      14.95858336,
      11.51684445,
      8.618849241,
      6.163942934,
      6.16210635
    ),
    tolerance = 1e-9
  )
  # The calculator uses 1.96 for the normal quantile, so its limits differ in
  # the sixth decimal place.
  lower <- c(
    79.88268548,
    79.0898816,
    75.17407307,
    70.20675732,
    65.26548673,
    60.41876577,
    55.53801579,
    50.68279939,
    45.82666794,
    41.00842831,
    36.26223216,
    31.60996318,
    27.04337271,
    22.76653134,
    18.57570352,
    14.77985004,
    11.34831778,
    8.451134045,
    5.978358351,
    5.887683386
  )
  upper <- c(
    80.45653078,
    79.63503188,
    75.70979983,
    70.7392414,
    65.79270412,
    60.931436,
    56.03870395,
    51.17225516,
    46.30814055,
    41.48168441,
    36.72422219,
    32.05691365,
    27.47718713,
    23.17729746,
    18.96143352,
    15.13731667,
    11.68537112,
    8.786564437,
    6.349527517,
    6.436529314
  )
  expect_lt(max(abs(out$lower - lower)), 1e-5)
  expect_lt(max(abs(out$upper - upper)), 1e-5)
  expect_equal(out$life_expectancy - 1.96 * out$se, lower, tolerance = 1e-9)
  expect_true(all(is.na(out$flag)))
})

test_that("islh_life_expectancy() matches PHEindicatormethods when installed", {
  skip_if_not_installed("PHEindicatormethods")
  # Simulated areas from about 60,000 person-years to a few million.
  withr::local_seed(20)
  rate <- c(0.004, 0.0002, 0.0001 * exp(0.085 * pmax(bounds[-(1:2)] - 10, 0)))
  share <- c(1, 4, rep(6, 12), 5, 4, 3, 2, 1.2, 0.8)
  for (size in c(6e4, 5e5, 4e6)) {
    area <- data.frame(
      age = bounds,
      population = round(size * share / sum(share))
    )
    area$deaths <- stats::rpois(20, rate * area$population)
    mine <- islh_life_expectancy(
      area,
      deaths,
      population,
      age,
      at_age = bounds
    )
    theirs <- PHEindicatormethods::phe_life_expectancy(
      area,
      deaths,
      population,
      age
    )
    expect_equal(mine$life_expectancy, theirs$value, tolerance = 1e-8)
    expect_equal(mine$lower, theirs$lowercl, tolerance = 1e-8)
    expect_equal(mine$upper, theirs$uppercl, tolerance = 1e-8)
  }
})

test_that("islh_life_expectancy() agrees with published BC figures", {
  # Statistics Canada, 2007 to 2009, from three years of data and a slightly
  # different method: at birth 79.5 (males), 83.9 (females) and 81.7 (both);
  # at age 65, 19.2, 22.0 and 20.7. See fixtures/README.md.
  bc <- utils::read.csv(test_path("fixtures", "bc-deaths-2007-2009.csv"))
  by_sex <- islh_life_expectancy(
    bc,
    deaths,
    population,
    age_from,
    by = sex,
    at_age = c(0, 65)
  )
  expect_identical(by_sex$sex, rep(c("Male", "Female"), each = 2))
  published <- c(79.5, 19.2, 83.9, 22.0)
  expect_lt(max(abs(by_sex$life_expectancy - published)), 0.1)

  both <- dplyr::summarise(
    bc,
    deaths = sum(deaths),
    population = sum(population),
    .by = age_from
  ) |>
    islh_life_expectancy(deaths, population, age_from, at_age = c(0, 65))
  expect_lt(max(abs(both$life_expectancy - c(81.7, 20.7))), 0.1)
  expect_equal(both$deaths[1], sum(bc$deaths))
  expect_equal(both$population[2], sum(bc$population[bc$age_from >= 65]))
})

test_that("a constant death rate gives a life expectancy of one over the rate", {
  # With the same small rate at every age, life expectancy is 1 / rate at any
  # age. Chiang's formula is an approximation, close when the rate is small.
  flat <- data.frame(age = bounds, population = 1e6, deaths = 1e4)
  out <- islh_life_expectancy(
    flat,
    deaths,
    population,
    age,
    at_age = c(0, 40, 90)
  )
  expect_equal(out$life_expectancy, rep(100, 3), tolerance = 0.005)
  # In the open-ended band the estimate is population / deaths, and its
  # standard error is that over the square root of the deaths.
  expect_equal(out$life_expectancy[3], 100)
  expect_equal(out$se[3], 100 / sqrt(1e4))
})

test_that("the standard error matches the spread of simulated estimates", {
  withr::local_seed(8)
  draws <- 2000
  simulated <- vapply(
    seq_len(draws),
    function(i) {
      .islh_life_table(
        matrix(stats::rpois(20, phe$deaths)),
        matrix(phe$population),
        bounds
      )$estimate[1]
    },
    numeric(1)
  )
  se <- islh_life_expectancy(phe, deaths, population, age)$se
  # The Monte Carlo error of a standard deviation is about 1.6% here.
  expect_equal(stats::sd(simulated), se, tolerance = 0.06)
})

test_that("age bands can be labels, numbers or factors, in any order", {
  expected <- islh_life_expectancy(phe, deaths, population, age)
  labelled <- phe
  labelled$age <- islh_age_group(phe$age, breaks = bounds)
  expect_equal(
    islh_life_expectancy(labelled, deaths, population, age),
    expected
  )
  labelled$age <- sub("-", " \u2013 ", as.character(labelled$age))
  expect_equal(
    islh_life_expectancy(labelled[20:1, ], deaths, population, age),
    expected
  )
})

test_that("groups are calculated separately and keep their order and type", {
  two <- rbind(
    cbind(area = "B", year = 2020L, phe),
    cbind(area = "A", year = 2020L, transform(phe, deaths = deaths * 2))
  )
  two <- dplyr::as_tibble(two[sample(nrow(two)), ])
  two <- two[order(two$area != "B"), ]
  out <- islh_life_expectancy(
    two,
    deaths,
    population,
    age,
    by = c(area, year),
    at_age = c(65, 0),
    conf = 0.9
  )
  expect_identical(out$area, c("B", "B", "A", "A"))
  expect_identical(out$year, rep(2020L, 4))
  expect_identical(out$at_age, c(65, 0, 65, 0))
  alone <- islh_life_expectancy(
    phe,
    deaths,
    population,
    age,
    at_age = c(65, 0),
    conf = 0.9
  )
  expect_equal(out$life_expectancy[1:2], alone$life_expectancy)
  expect_equal(out$lower[1:2], alone$lower)
  expect_true(all(out$life_expectancy[3:4] < out$life_expectancy[1:2]))
  expect_equal(out$conf, rep(0.9, 4))
})

test_that("open_age closes the table earlier", {
  merged <- phe[1:19, ]
  merged$deaths[19] <- sum(phe$deaths[19:20])
  merged$population[19] <- sum(phe$population[19:20])
  out <- islh_life_expectancy(
    merged,
    deaths,
    population,
    age,
    at_age = 85,
    open_age = 85
  )
  expect_equal(
    out$life_expectancy,
    merged$population[19] / merged$deaths[19]
  )
  expect_equal(out$open_age, 85)
  # Data that stop at 85+ are not taken as a 90+ table.
  merged$age <- islh_age_group(merged$age, breaks = bounds[1:19])
  expect_error(
    islh_life_expectancy(merged, deaths, population, age),
    "85\\+",
    class = "islh_error"
  )
})

test_that("unstable and impossible estimates are flagged", {
  small <- phe
  small$population <- round(phe$population / 200)
  small$deaths <- c(rep(0, 13), 1, 2, 4, 7, 8, 9, 10)
  expect_message(
    out <- islh_life_expectancy(small, deaths, population, age),
    "problem named in",
    class = "islh_message"
  )
  expect_identical(out$flag, "small_population")
  expect_false(is.na(out$life_expectancy))

  # A band with nobody in it stops estimates at that age and younger only.
  gap <- transform(phe, population = replace(population, 3, 0))
  gap$deaths[3] <- 0
  out <- suppressMessages(
    islh_life_expectancy(gap, deaths, population, age, at_age = c(0, 5, 65))
  )
  expect_identical(out$flag, c("zero_population", "zero_population", NA))
  expect_identical(is.na(out$life_expectancy), c(TRUE, TRUE, FALSE))
  expect_identical(is.na(out$lower), c(TRUE, TRUE, FALSE))

  open <- transform(phe, deaths = replace(deaths, 20, 0))
  out <- suppressMessages(
    islh_life_expectancy(open, deaths, population, age, at_age = c(0, 90))
  )
  expect_identical(out$flag, rep("no_open_deaths", 2))
  expect_true(all(is.na(out$life_expectancy)))

  excess <- transform(phe, population = replace(population, 20, 1000))
  out <- suppressMessages(islh_life_expectancy(excess, deaths, population, age))
  expect_identical(out$flag, "deaths_exceed_population")
  expect_true(is.na(out$life_expectancy))

  # Two deaths in the open-ended band, and it carries most of the estimate.
  wide <- data.frame(
    age = bounds,
    population = 2000,
    deaths = c(rep(0, 19), 2)
  )
  out <- suppressMessages(islh_life_expectancy(wide, deaths, population, age))
  expect_identical(out$flag, "wide_interval")
  expect_gte(out$lower, 0)
})

test_that("bands with no deaths and certain death are handled", {
  none <- transform(phe, deaths = replace(deaths, 3:5, 0))
  out <- islh_life_expectancy(none, deaths, population, age)
  expect_true(is.finite(out$life_expectancy) && is.finite(out$se))

  # Everyone who reaches 85 dies before 90, so nobody reaches the last band.
  certain <- transform(phe, deaths = replace(deaths, 19, 11936 * 0.5))
  out <- islh_life_expectancy(
    certain,
    deaths,
    population,
    age,
    at_age = c(0, 85, 90)
  )
  expect_equal(out$life_expectancy[2], 2.5)
  expect_true(all(is.finite(out$life_expectancy)))
})

test_that("islh_life_expectancy() refuses data it would misread", {
  expect_error(
    islh_life_expectancy(phe[-4, ], deaths, population, age),
    "10-14",
    class = "islh_error"
  )
  years <- rbind(cbind(year = 1, phe), cbind(year = 2, phe))
  expect_error(
    islh_life_expectancy(years, deaths, population, age),
    "more than one row",
    class = "islh_error"
  )
  expect_error(
    islh_life_expectancy(years[-40, ], deaths, population, age, by = year),
    "year = 2",
    class = "islh_error"
  )
  expect_error(
    islh_life_expectancy(
      transform(phe, age = replace(age, 1, NA)),
      deaths,
      population,
      age
    ),
    "missing",
    class = "islh_error"
  )
  # A 0-4 band hides infant deaths, so it is not accepted as under 1.
  expect_error(
    islh_life_expectancy(
      transform(phe, age = c("0-4", as.character(age[-1]))),
      deaths,
      population,
      age
    ),
    "0-4",
    class = "islh_error"
  )
  expect_error(
    islh_life_expectancy(
      transform(phe, population = replace(population, 3, 0)),
      deaths,
      population,
      age
    ),
    "no population",
    class = "islh_error"
  )
  expect_error(
    islh_life_expectancy(
      transform(phe, deaths = deaths / 3),
      deaths,
      population,
      age
    ),
    "whole",
    class = "islh_error"
  )
  expect_error(
    islh_life_expectancy(phe, deaths, deaths, age),
    "different",
    class = "islh_error"
  )
  expect_error(
    islh_life_expectancy(phe, deaths, population, age, by = age),
    "both",
    class = "islh_error"
  )
  expect_error(
    islh_life_expectancy(phe, deaths, population, age, at_age = 67),
    "at_age",
    class = "islh_error"
  )
  expect_error(
    islh_life_expectancy(phe, deaths, population, age, open_age = 87),
    "open_age",
    class = "islh_error"
  )
  expect_error(
    islh_life_expectancy(phe[0, ], deaths, population, age),
    "at least one row",
    class = "islh_error"
  )
  expect_error(
    islh_life_expectancy(as.list(phe), deaths, population, age),
    "data frame",
    class = "islh_error"
  )
})
