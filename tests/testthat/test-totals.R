lha_table <- function() {
  roster <- islandepi:::.islh_lha_roster
  data.frame(
    year = rep(c(2024, 2025), each = 14),
    lha = rep(roster$lha_name, 2),
    cases = rep(1:14, 2) * c(rep(1, 14), rep(2, 14)),
    population = rep(seq(1000, 14000, by = 1000), 2),
    note = "dropped"
  )
}

test_that("islh_add_totals() rolls LHAs up to HSDAs and Island Health", {
  out <- islh_add_totals(
    lha_table(),
    area = lha,
    values = c(cases, population),
    by = year
  )
  expect_named(
    out,
    c("year", "lha", "area_code", "area_level", "hsda", "cases", "population")
  )
  expect_equal(nrow(out), 2 * (14 + 3 + 1))
  islh <- out[out$area_level == "Island Health", ]
  expect_equal(islh$cases, c(sum(1:14), 2 * sum(1:14)))
  expect_equal(islh$lha, c("Island Health", "Island Health"))
  expect_true(all(is.na(islh$hsda)))
  south <- out[out$lha == "South Vancouver Island" & out$year == 2024, ]
  expect_equal(south$cases, sum(1:4))
  expect_equal(south$area_code, "41")
  expect_equal(south$hsda, "South Vancouver Island")
  vic <- out[out$lha == "Greater Victoria" & out$year == 2024, ]
  expect_equal(vic$hsda, "South Vancouver Island")
  expect_equal(
    unique(out$area_level),
    c("LHA", "HSDA", "Island Health")
  )
})

test_that("islh_add_totals() accepts codes and adds BC rows", {
  data <- lha_table()
  data$lha <- islandepi:::.islh_lha_roster$lha_code[
    islandepi:::.islh_match_lha(data$lha)
  ]
  bc <- data.frame(year = c(2024, 2025), cases = c(500, 900), population = 1e6)
  out <- islh_add_totals(
    dplyr::as_tibble(data),
    area = lha,
    values = c(cases, population),
    by = year,
    levels = "island_health",
    bc = bc
  )
  expect_s3_class(out, "tbl_df")
  expect_equal(out$lha[1], "Greater Victoria")
  expect_equal(out$area_code[1], "411")
  expect_equal(out$hsda[1], "South Vancouver Island")
  expect_equal(
    out$cases[out$area_level == "British Columbia"],
    c(500, 900)
  )
  expect_true(all(is.na(out$hsda[out$area_level == "British Columbia"])))
  expect_false("HSDA" %in% out$area_level)
})

test_that("islh_add_totals() stops when an LHA is missing", {
  data <- lha_table()[-3, ]
  expect_error(
    islh_add_totals(data, area = lha, values = cases, by = year),
    "Saanich Peninsula"
  )
  out <- islh_add_totals(
    data,
    area = lha,
    values = cases,
    by = year,
    complete = FALSE
  )
  expect_equal(
    out$cases[out$area_level == "Island Health" & out$year == 2024],
    sum(1:14) - 3
  )
  # An HSDA total only needs that HSDA's LHAs.
  north <- lha_table()[
    lha_table()$lha %in%
      c(
        "Comox Valley",
        "Greater Campbell River",
        "Vancouver Island West",
        "Vancouver Island North"
      ),
  ]
  out <- islh_add_totals(
    north,
    area = lha,
    values = cases,
    by = year,
    levels = "hsda"
  )
  expect_equal(unique(out$area_level), c("LHA", "HSDA"))
})

test_that("islh_add_totals() keeps missing values and missing groups", {
  data <- lha_table()
  data$cases[1] <- NA
  data$sex <- NA_character_
  out <- islh_add_totals(
    data,
    area = lha,
    values = cases,
    by = c(year, sex)
  )
  expect_true(is.na(out$cases[
    out$area_level == "Island Health" & out$year == 2024
  ]))
  expect_equal(sum(out$area_level == "Island Health"), 2L)
})

test_that("islh_add_totals() refuses rows it would count twice", {
  data <- lha_table()
  expect_error(
    islh_add_totals(
      rbind(data, data[1, ]),
      area = lha,
      values = cases,
      by = year
    ),
    "more than one row"
  )
  data$lha[1] <- "Island Health"
  expect_error(
    islh_add_totals(data, area = lha, values = cases, by = year),
    "counted twice"
  )
  expect_error(
    islh_add_totals(lha_table(), area = lha, values = note),
    "numeric"
  )
  expect_error(
    islh_add_totals(lha_table(), area = lha, values = cases, levels = "bc"),
    "levels"
  )
  expect_error(
    islh_add_totals(
      lha_table(),
      area = lha,
      values = cases,
      by = year,
      bc = data.frame(year = 2024)
    ),
    "Missing"
  )
})

test_that("islh_add_totals() works without by, with and without BC", {
  data <- lha_table()[lha_table()$year == 2024, ]
  out <- islh_add_totals(data, area = lha, values = cases)
  expect_equal(nrow(out), 14L + 3L + 1L)
  expect_equal(out$cases[out$area_level == "Island Health"], sum(1:14))
  out <- islh_add_totals(
    data,
    area = lha,
    values = cases,
    bc = data.frame(cases = 500)
  )
  expect_equal(out$cases[out$area_level == "British Columbia"], 500)
  expect_error(
    islh_add_totals(
      data,
      area = lha,
      values = cases,
      bc = data.frame(cases = 1:2)
    ),
    "one row when there is no"
  )
})

test_that("LHAs are found by alias, case, spacing and number", {
  data <- lha_table()[lha_table()$year == 2024, ]
  data$lha[data$lha == "Alberni/Clayoquot"] <- " alberni-clayoquot "
  data$lha[data$lha == "Comox Valley"] <- "COMOX VALLEY"
  out <- islh_add_totals(data, area = lha, values = cases)
  expect_true(all(c("Alberni/Clayoquot", "Comox Valley") %in% out$lha))
  codes <- data.frame(lha = 411:424, cases = 1)
  codes <- rbind(codes, data.frame(lha = c(425, 426, 431:434), cases = 1))
  codes <- codes[
    codes$lha %in% as.integer(islandepi:::.islh_lha_roster$lha_code),
  ]
  out <- islh_add_totals(codes, area = lha, values = cases)
  expect_equal(out$area_code[1], "411")
})

test_that("an incomplete HSDA is caught, and long lists are cut short", {
  south <- lha_table()[
    lha_table()$lha %in%
      c(
        "Greater Victoria",
        "Western Communities",
        "Saanich Peninsula"
      ),
  ]
  expect_error(
    islh_add_totals(
      south,
      area = lha,
      values = cases,
      by = year,
      levels = "hsda"
    ),
    "Southern Gulf Islands"
  )
  many <- do.call(
    rbind,
    lapply(1:7, function(y) {
      d <- lha_table()[lha_table()$year == 2024, ][-1, ]
      d$year <- y
      d
    })
  )
  expect_error(
    islh_add_totals(many, area = lha, values = cases, by = year),
    "2 more groups"
  )
  braces <- lha_table()[lha_table()$year == 2024, ][-1, ]
  braces$year <- "{2024}"
  expect_error(
    islh_add_totals(braces, area = lha, values = cases, by = year),
    "{2024}",
    fixed = TRUE
  )
})

test_that("column names the result uses are refused, never overwritten", {
  data <- lha_table()
  names(data)[names(data) == "lha"] <- "area_code"
  expect_error(
    islh_add_totals(data, area = area_code, values = cases, by = year),
    "the result uses"
  )
  data <- lha_table()
  data$area_level <- 1
  expect_error(
    islh_add_totals(data, area = lha, values = c(cases, area_level), by = year),
    "the result uses"
  )
  data <- lha_table()
  data$hsda <- "x"
  expect_error(
    islh_add_totals(data, area = lha, values = cases, by = c(year, hsda)),
    "added automatically"
  )
  data <- lha_table()
  expect_error(
    islh_add_totals(data, area = lha, values = cases, by = c(year, lha)),
    "must not include"
  )
  # A column called `area` is the caller's and comes back as it was.
  data$area <- data$lha
  data$lha <- NULL
  out <- islh_add_totals(data, area = area, values = cases, by = year)
  expect_equal(sum(names(out) == "area"), 1L)
  expect_equal(out$area[1], "Greater Victoria")
})

test_that("bc rows are checked, aligned and kept numeric", {
  data <- lha_table()
  expect_error(
    islh_add_totals(
      data,
      area = lha,
      values = cases,
      by = year,
      bc = data.frame(year = 2024, cases = "5")
    ),
    "numeric"
  )
  expect_error(
    islh_add_totals(
      data,
      area = lha,
      values = cases,
      by = year,
      bc = data.frame(year = numeric(), cases = numeric())
    ),
    "at least one row"
  )
  expect_error(
    islh_add_totals(
      data,
      area = lha,
      values = cases,
      by = year,
      bc = data.frame(year = c(2024, 2024), cases = 1:2)
    ),
    "one row per"
  )
  expect_error(
    islh_add_totals(
      data,
      area = lha,
      values = cases,
      by = year,
      bc = data.frame(year = "2024", cases = 1)
    ),
    "same type"
  )
  expect_message(
    out <- islh_add_totals(
      data,
      area = lha,
      values = cases,
      by = year,
      bc = data.frame(year = c(2024, 2030), cases = c(5, 9))
    ),
    "left out"
  )
  expect_equal(out$cases[out$area_level == "British Columbia"], 5)
  expect_message(
    islh_add_totals(
      data,
      area = lha,
      values = cases,
      by = year,
      bc = data.frame(year = 2024, cases = 5)
    ),
    "no BC"
  )

  # An ordered factor keeps its levels, and an unknown level is an error.
  aged <- lha_table()
  aged$age_group <- factor("0-4", levels = c("0-4", "5-9"), ordered = TRUE)
  out <- islh_add_totals(
    aged,
    area = lha,
    values = cases,
    by = c(year, age_group),
    bc = data.frame(year = c(2024, 2025), age_group = "0-4", cases = 1)
  )
  expect_true(is.ordered(out$age_group))
  expect_false(anyNA(out$age_group))
  expect_error(
    islh_add_totals(
      aged,
      area = lha,
      values = cases,
      by = c(year, age_group),
      bc = data.frame(year = 2024, age_group = "0-3", cases = 1)
    ),
    "not levels"
  )
})

test_that("large integer sums do not overflow, and infinite values stop", {
  data <- lha_table()[lha_table()$year == 2024, ]
  data$days <- rep(.Machine$integer.max %/% 10L, 14)
  out <- islh_add_totals(data, area = lha, values = days)
  expect_equal(
    out$days[out$area_level == "Island Health"],
    14 * as.numeric(.Machine$integer.max %/% 10L)
  )
  data$days <- Inf
  expect_error(islh_add_totals(data, area = lha, values = days), "infinite")
  expect_error(
    islh_add_totals(data[0, ], area = lha, values = cases),
    "at least one row"
  )
})

test_that("a missing grouping value is a group, not a duplicate", {
  data <- lha_table()[lha_table()$year == 2024, ]
  both <- rbind(
    transform(data, site = NA_character_),
    transform(data, site = "NA")
  )
  out <- islh_add_totals(both, area = lha, values = cases, by = site)
  expect_equal(sum(out$area_level == "Island Health"), 2L)
})

test_that("bc by columns convert only within R's integer range", {
  data <- lha_table()
  data$year <- as.integer(data$year)
  out <- islh_add_totals(
    data,
    area = lha,
    values = cases,
    by = year,
    bc = data.frame(year = c(2024, 2025), cases = 1)
  )
  expect_type(out$year, "integer")
  expect_no_warning(
    suppressMessages(islh_add_totals(
      data,
      area = lha,
      values = cases,
      by = year,
      bc = data.frame(year = c(2024, 3e9), cases = 1)
    ))
  )
  expect_error(
    islh_add_totals(
      data,
      area = lha,
      values = cases,
      by = year,
      bc = data.frame(year = factor("2024"), cases = 1)
    ),
    "factor"
  )
})
