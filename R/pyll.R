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
#' under 1 and 7.5 for 5 to 9. An age in completed years can be given as it
#' is, or plus 0.5 to stand for the middle of that year of age. Conventions
#' differ, so say which you used in the methods, and use the same one when
#' comparing with published figures.
#'
#' The PYLL rate divides by the population younger than the limit, which is
#' the population at risk of a death that counts. It is a crude rate. To
#' compare areas with different age structures, standardize it by age, or
#' compare the deaths and rates by age group.
#'
#' The result is one row, so it works inside [dplyr::summarise()], with
#' `.by` for one row per group.
#'
#' @param age Age at death in years, or the midpoint of each age group.
#' @param deaths Optional whole counts of deaths at each `age`. `NULL` counts
#'   each `age` as one death.
#' @param limit Limit age. Deaths at or above it add no years.
#' @param population Optional population younger than `limit`, for a rate.
#' @param per Rate scale for `pyll_rate`.
#'
#' @return A one-row data frame with `deaths` (all deaths given),
#'   `deaths_before_limit`, `pyll` (years), `limit`, and, when `population`
#'   is given, `population`, `pyll_rate` and `per`.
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
  per = 1000
) {
  limit <- .islh_check_scalar_positive(limit, "limit")
  per <- .islh_check_scalar_positive(per, "per")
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

  before <- age < limit
  out <- data.frame(
    deaths = sum(deaths),
    deaths_before_limit = sum(deaths[before]),
    pyll = sum(deaths[before] * (limit - age[before])),
    limit = limit
  )
  if (!is.null(population)) {
    population <- .islh_check_scalar_positive(population, "population")
    out$population <- population
    out$pyll_rate <- out$pyll / population * per
    out$per <- per
  }
  out
}
