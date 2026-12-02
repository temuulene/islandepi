#' Potential years of life lost
#'
#' Potential years of life lost (PYLL) adds up, over every death before a
#' limit age, the years between the age at death and that limit. It weighs
#' deaths at younger ages more heavily, so it shows premature mortality where
#' a death count does not. Canadian health indicators usually use a limit of
#' 75, counting deaths from birth to age 74.
#'
#' Give either one age per death, or ages with a count of deaths at each. For
#' deaths counted in age groups, use each group's midpoint, such as 0.5 for
#' under 1 and 7.5 for 5 to 9.
#'
#' @section Ages in completed years:
#'
#' A death at age 74 in completed years happened somewhere between 74 and
#' 75, on average at 74.5. Some published figures count the years lost from
#' that midpoint: `75 - (74 + 0.5)`. With `age_offset = 0.5` this function
#' does the same; with the default of 0, it counts `75 - 74`, and its total
#' is higher by half a year for every death before the limit. Check the
#' method notes of any figures you compare with, use the same convention,
#' and say which you used.
#'
#' @section Rates and comparisons:
#'
#' The PYLL rate divides by the population younger than the limit, which is
#' the population at risk of a death that counts. Do not divide by the whole
#' population: with `islh_lha_population`, that is the age groups below
#' `"75-79"`.
#'
#' The rate is crude, with no confidence interval. Island Health's
#' population is older than BC's, so a crude PYLL rate compared between them
#' mixes differences in premature mortality with differences in age. Compare
#' age-specific rates, or standardize by age, before saying one is higher.
#'
#' The result is one row, so it works inside [dplyr::summarise()], with
#' `.by` for one row per group.
#'
#' @param age Age at death in years, or the midpoint of each age group.
#' @param deaths Optional whole counts of deaths at each `age`. `NULL` counts
#'   each `age` as one death.
#' @param limit Limit age. Deaths at or above it add no years.
#' @param population Optional population younger than `limit`, for a rate:
#'   one number. Inside [dplyr::summarise()], reduce the column to that
#'   number first: `sum(population)` when each row is an age group's
#'   population, but `unique(population)` when each death's row repeats its
#'   area's population, where a sum would count it once per death.
#' @param per Rate scale for `pyll_rate`.
#' @param age_offset Years added to each age before the years lost are
#'   counted: 0.5 for ages in completed years, to count from the middle of
#'   the year. See the section on ages in completed years.
#'
#' @return A one-row data frame with `deaths` (all deaths given),
#'   `deaths_before_limit`, `pyll` (years), `limit`, `age_offset`, and, when
#'   `population` is given, `population`, `pyll_rate` and `per`.
#' @export
#'
#' @examples
#' # Simulated ages at death.
#' islh_pyll(c(22, 47, 68, 81, 90))
#'
#' # Deaths counted in age groups, at each group's midpoint.
#' islh_pyll(
#'   age = c(2.5, 17.5, 44.5, 69.5, 82.5),
#'   deaths = c(1, 3, 12, 40, 95),
#'   population = 790000
#' )
#'
#' # One row per group.
#' library(dplyr)
#'
#' deaths <- tibble(
#'   hsda = rep(c("North Island", "South Island"), each = 4),
#'   age = c(31, 55, 70, 88, 45, 62, 79, 91)
#' )
#' deaths |>
#'   summarise(islh_pyll(age), .by = hsda)
islh_pyll <- function(
  age,
  deaths = NULL,
  limit = 75,
  population = NULL,
  per = 1000,
  age_offset = 0
) {
  limit <- .islh_check_scalar_positive(limit, "limit")
  per <- .islh_check_scalar_positive(per, "per")
  if (
    !is.numeric(age_offset) ||
      length(age_offset) != 1L ||
      is.na(age_offset) ||
      age_offset < 0 ||
      age_offset >= 1
  ) {
    .islh_abort(
      "{.arg age_offset} must be one number from 0 up to 1, such as 0.5."
    )
  }
  if (!is.numeric(age) || is.factor(age)) {
    .islh_abort("{.arg age} must be numeric ages in years.")
  }
  if (anyNA(age)) {
    .islh_abort(c(
      "{.arg age} must not contain missing values.",
      i = "A death with an unknown age adds an unknown number of years.
           Decide how to handle those deaths first, and report how many
           there were."
    ))
  }
  if (any(!is.finite(age)) || any(age < 0)) {
    .islh_abort("{.arg age} must be finite and not negative.")
  }
  if (is.null(deaths)) {
    deaths <- rep(1, length(age))
  } else {
    deaths <- .islh_check_counts(deaths, "deaths", allow_na = FALSE)
    if (length(deaths) != length(age)) {
      .islh_abort(
        "{.arg deaths} must be the same length as {.arg age}."
      )
    }
  }

  # Which deaths count is decided on the age as given, so a death at 74 in
  # completed years counts and one at 75 does not, whatever the offset.
  before <- age < limit
  lost <- pmax(limit - (age[before] + age_offset), 0)
  out <- data.frame(
    deaths = sum(deaths),
    deaths_before_limit = sum(deaths[before]),
    pyll = sum(deaths[before] * lost),
    limit = limit,
    age_offset = age_offset
  )
  if (!is.null(population)) {
    if (is.numeric(population) && length(population) > 1L) {
      .islh_abort(c(
        "{.arg population} must be one number: the population younger than
         {.arg limit}.",
        i = "Inside {.fn dplyr::summarise}, reduce it to one number first:
             {.code sum(population)} for age-group rows, or
             {.code unique(population)} when each death's row repeats its
             area's population."
      ))
    }
    population <- .islh_check_scalar_positive(population, "population")
    out$population <- population
    out$pyll_rate <- out$pyll / population * per
    out$per <- per
  }
  out
}
