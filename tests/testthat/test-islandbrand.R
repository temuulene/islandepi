test_that("islh_add_totals() output works end to end with islandbrand slide figures", {
  skip_if_not_installed("islandbrand", minimum_version = "0.1.0.9000")
  skip_if_not_installed("ggplot2", minimum_version = "3.5.2")

  lha_2024 <- dplyr::summarise(
    islh_lha_population,
    population = sum(population),
    .by = geography_name
  )
  lha <- rbind(
    transform(
      lha_2024,
      year = 2024L,
      cases = round(population * seq(0.003, 0.008, length.out = nrow(lha_2024)))
    ),
    transform(
      lha_2024,
      year = 2025L,
      cases = round(population * seq(0.004, 0.009, length.out = nrow(lha_2024)))
    )
  )
  bc <- data.frame(
    year = c(2024L, 2025L),
    cases = c(24000, 26100),
    population = c(5600000, 5698430)
  )

  table <- lha |>
    islh_add_totals(
      area = geography_name,
      values = c(cases, population),
      by = year,
      bc = bc
    ) |>
    dplyr::rename(area = geography_name, period = year) |>
    dplyr::mutate(
      islh_crude_rate(cases, population) |>
        dplyr::select(value = rate, lower, upper)
    )

  # Per-HSDA disparity ratio matches the hsda_spotlight grouping.
  gap <- table |>
    dplyr::filter(area_level == "LHA") |>
    islh_disparity_ratio(value = value, area = area, by = c(period, hsda))
  expect_equal(nrow(gap), 6L)

  hsda_plot <- islandbrand::islh_trend_plot(
    table[table$area_level != "LHA", ],
    lower = lower,
    upper = upper
  )
  expect_s3_class(hsda_plot, "ggplot")
  expect_no_error(ggplot2::ggplot_build(hsda_plot))

  lha_plot <- suppressMessages(islandbrand::islh_trend_plot(
    table[table$area_level != "HSDA", ]
  ))
  expect_s3_class(lha_plot, "ggplot")
  expect_no_error(ggplot2::ggplot_build(lha_plot))

  bar_plot <- islandbrand::islh_bar_compare(
    table[table$period == 2025L & table$area_level != "LHA", ],
    lower = lower,
    upper = upper
  )
  expect_s3_class(bar_plot, "ggplot")
  expect_no_error(ggplot2::ggplot_build(bar_plot))

  # Passing mixed LHA and HSDA rows warns clearly.
  expect_warning(
    suppressMessages(islandbrand::islh_trend_plot(table)),
    "area_level"
  )
})

test_that("islh_compare_reference() and islh_pct_change() align with islandbrand", {
  skip_if_not_installed("islandbrand", minimum_version = "0.1.0.9000")
  skip_if_not_installed("ggplot2", minimum_version = "3.5.2")

  rate_cmp <- islh_compare_reference(
    4950,
    930000,
    reference_cases = 25600,
    reference_population = 5700000,
    nested = TRUE
  )
  tile <- islandbrand::islh_stat_callout(rate_cmp, label = "Island Health")
  expect_s3_class(tile, "ggplot")
  expect_no_error(ggplot2::ggplot_build(tile))
  expect_equal(rate_cmp$summary, "19% higher than BC")

  prop_cmp <- islh_compare_reference(
    7320,
    10000,
    reference_cases = 39180,
    reference_population = 60000,
    nested = TRUE,
    type = "proportion",
    per = 100
  )
  prop_tile <- islandbrand::islh_stat_callout(prop_cmp, label = "Island Health")
  expect_s3_class(prop_tile, "ggplot")
  expect_no_error(ggplot2::ggplot_build(prop_tile))

  change <- islh_pct_change(31, 22)
  expect_equal(
    islandbrand::islh_label_pct(change, scale = 1, sign = TRUE),
    "+41%"
  )
})
