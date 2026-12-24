# islandepi <a href="https://temuulene.github.io/islandepi/"><img src="man/figures/logo.png" align="right" height="139" alt="islandepi website" /></a>

<!-- badges: start -->
[![R-CMD-check](https://github.com/temuulene/islandepi/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/temuulene/islandepi/actions/workflows/R-CMD-check.yaml)
[![Test coverage](https://codecov.io/gh/temuulene/islandepi/graph/badge.svg)](https://app.codecov.io/gh/temuulene/islandepi)
<!-- badges: end -->

Tested epidemiological methods for Island Health analyses.

`islandepi` provides reusable mechanics for routine surveillance, rates,
standardization, disclosure control and BC population and geography data. It
does not choose case definitions, alert policy, suppression thresholds or the
public-health response to a signal.

Every rate and proportion comes with a confidence interval. See
[Why every estimate needs an interval](https://temuulene.github.io/islandepi/articles/intervals.html)
for worked examples of why PHASE products should report them.

Documentation: <https://temuulene.github.io/islandepi/>

New users should start with
[Getting started with islandepi](https://temuulene.github.io/islandepi/articles/islandepi.html).
For event-level reporting, see the evaluated
[routine surveillance guide](https://temuulene.github.io/islandepi/articles/surveillance.html).

## Installing

On Windows, restart R, then run:

```r
install.packages("remotes", type = "binary")
remotes::install_github(
  "temuulene/islandepi",
  type = "binary", upgrade = "always", build = FALSE
)
```

This installs the latest version from GitHub. Its CRAN packages arrive as
ready-made Windows binaries and `islandepi` has no code to compile, so you do
not need Rtools, Git, a GitHub account or a token. Run the same commands again
to update. A few functions need an optional package, such as `surveillance`
for `islh_farrington()`; if one is missing, the error gives the command that
installs it.

To install [`islandbrand`](https://github.com/temuulene/islandbrand) at the
same time, give both names:

```r
remotes::install_github(
  c("temuulene/islandepi", "temuulene/islandbrand"),
  type = "binary", upgrade = "always", build = FALSE
)
```

If GitHub answers "API rate limit exceeded", many people on the same network
have installed within the hour. Wait an hour, or use the release files below.

### A specific version, or no access to GitHub

To install a version your team has approved, add its tag from the
[Releases page](https://github.com/temuulene/islandepi/releases) to the name,
such as `"temuulene/islandepi@vX.Y.Z"`.

Each release also publishes the Windows ZIP, the standalone installer
`install-phase.R` and a manifest of the dependency versions it was built with.
Release files appear only after release checks pass and the ZIP has been
test-installed into an empty library. To install from them, without GitHub
access or with exact dependency versions, follow
[the release installation guide](inst/INSTALL.md).

Record both package versions and `sessionInfo()` with every report.

## Choose the function

| Task | Function |
|---|---|
| Find record-level event-data problems | `islh_check_events()` |
| Separate missing feeds from quiet days | `islh_check_coverage()` |
| Create complete daily or weekly counts | `islh_count_events()` |
| Label weeks, fiscal years and seasons | `islh_reporting_calendar()` |
| Choose matched reference weeks from earlier years | `islh_reference_periods()` |
| Calculate a historical reference | `islh_surveillance_baseline()` |
| Create a current-window reporting table | `islh_surveillance_snapshot()` |
| Compare with last week, last year or last season | `islh_compare_periods()` |
| Summarize reporting delays and recent completeness | `islh_reporting_delay()`, `islh_reporting_completeness()` |
| Model-based outbreak detection (needs surveillance) | `islh_farrington()` |
| Group ages | `islh_age_group()` |
| Attach denominators with checked keys | `islh_join_denominator()` |
| Crude or directly standardized rates | `islh_crude_rate()`, `islh_dsr_joined()`, `islh_dsr()` |
| Compare two rates as a ratio | `islh_rate_ratio()`, `islh_dsr_ratio()` |
| Add HSDA, Island Health and BC totals to LHA data | `islh_add_totals()` |
| Compare an area with a reference for a slide callout | `islh_compare_reference()` |
| Percent change, highest-to-lowest gap, years of life lost | `islh_pct_change()`, `islh_disparity_ratio()`, `islh_pyll()` |
| Life expectancy from an abridged life table | `islh_life_expectancy()` |
| Published standard populations | `islh_standard_population()` |
| See which strata drive a standardized rate | `islh_dsr_detail()` |
| Proportions and percentages | `islh_proportion()` |
| Poisson count intervals | `islh_ci_poisson()` |
| Suppression, including linked rates | `islh_suppress()`, `islh_suppress_table()` |
| Count rounding | `islh_round_base()` |
| BC population and boundaries | `islh_bc_population()`, `islh_bc_geography()` |
| Compare with a legacy report or dashboard | `islh_compare_outputs()` |

## Routine surveillance

`islh_outbreak`, a simulated line list bundled with the package, stands in
for real surveillance data in these examples.

```r
library(dplyr)
library(islandepi)

issues <- islh_outbreak |>
  islh_check_events(
    id = case_id,
    date = date_onset,
    required = c(hsda, case_type)
  )

daily <- islh_outbreak |>
  islh_count_events(
    date = date_onset,
    id = case_id,
    by = hsda,
    interval = "day",
    from = "2025-11-03",
    to = "2026-03-08",
    fill = TRUE
  )

snapshot <- daily |>
  islh_surveillance_snapshot(
    date = period_start,
    value = count,
    by = hsda,
    periods = 7
  )
```

When a baseline is supplied, it must describe the same duration as the
snapshot `total` (for example, historical weekly totals for seven daily
columns).

`islh_count_events()` supports ordinary weeks with a chosen start day, ISO
weeks and CDC epidemiological weeks. It constructs reporting periods from dates
instead of requiring hand-written corrections around New Year.

## Rates and disclosure control

The functions take vectors and return a data frame, so they work inside
`mutate()` and `summarise()`. `islh_lha_population` holds BC Stats' 2025
estimates for Island Health's local health areas, for examples like this one:

```r
hsda_population <- islh_lha_population |>
  summarise(population = sum(population), .by = hsda)

islh_outbreak |>
  count(hsda, name = "cases") |>
  islh_join_denominator(hsda_population, by = "hsda") |>
  mutate(
    islh_crude_rate(cases, population, per = 100000) |>
      select(rate, lower, upper)
  )

islh_age_group(c(0, 4, 18, 67, 91))
islh_suppress(c(0, 3, 42), threshold = 5)
```

To suppress a table of rates, use `islh_suppress_table()` with `linked`, so a
rate is hidden wherever its count is.

Counts may exceed population or person-time when events can recur. Suppression
thresholds and rounding bases must be supplied explicitly for each release.

## Population and geography data

`islandepi` uses permanent BC Data Catalogue identifiers instead of catalogue
search terms. This keeps the selected records stable while allowing the
Province to publish updated estimates and boundaries.

```r
library(dplyr)

population_extract <- islh_bc_population("lha", years = 2025, sex = "T")

population <- population_extract |>
  summarise(
    population = sum(population),
    .by = c(geography, geography_code, year, estimate_type)
  )

boundaries <- islh_bc_geography("lha")

map_data <- left_join(
  boundaries,
  population,
  by = join_by(geography, geography_code),
  relationship = "one-to-one",
  na_matches = "never"
)

if (anyNA(map_data$population)) {
  stop("One or more Island Health boundaries did not match population data.")
}
```

The default boundary filter uses the catalogue value `Vancouver Island`.
`health_authority = "Island Health"` is accepted as an alias, and `NULL`
returns all of BC. Population resources cover all of BC, so population rows
outside the filtered boundary object are expected to be discarded by the join.

Apart from `islh_lha_population`, a fixed copy for examples, catalogue data
are not bundled into releases. Save a dated extract in the analysis project
when the governing reproducibility or retention standard requires it.

Use [`islandbrand`](https://github.com/temuulene/islandbrand) for Island Health
figures, tables and Quarto reports. The packages can be loaded together.

## Maintenance

Temuulen Enebish, of the PHASE team, maintains `islandepi` and makes its
releases. Report a problem or ask for a change on the
[issue tracker](https://github.com/temuulene/islandepi/issues). The
[contributing guide](https://github.com/temuulene/islandepi/blob/main/.github/CONTRIBUTING.md)
describes how a release is made.

## Licence

`islandepi` is public so staff can install it without a GitHub account, but it
is licensed for Island Health work: employees, contractors and partners may
use, copy, modify and distribute it for that purpose. See [LICENSE](LICENSE).
