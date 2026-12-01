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
    c("year", "lha", "area_code", "area_level", "cases", "population")
  )
  expect_equal(nrow(out), 2 * (14 + 3 + 1))
  islh <- out[out$area_level == "Island Health", ]
  expect_equal(islh$cases, c(sum(1:14), 2 * sum(1:14)))
  expect_equal(islh$lha, c("Island Health", "Island Health"))
  south <- out[out$lha == "South Vancouver Island" & out$year == 2024, ]
  expect_equal(south$cases, sum(1:4))
  expect_equal(south$area_code, "41")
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
  expect_equal(
    out$cases[out$area_level == "British Columbia"],
    c(500, 900)
  )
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
