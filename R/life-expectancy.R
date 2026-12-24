# Life expectancy from an abridged life table.

# Below this many person-years, standard errors stop being reliable (Eayres
# and Williams 2004).
.islh_le_min_person_years <- 5000

# A 95% interval wider than this many years is flagged. It is the width at
# which the English public health tools withhold the estimate.
.islh_le_max_width <- 20

#' Life expectancy from an abridged life table
#'
#' Calculates life expectancy, with a confidence interval, from deaths and
#' population in five-year age groups. It gives one row for each group in
#' `by`, such as an area, a sex or a period, and for each age in `at_age`.
#'
#' Period life expectancy at birth is the average number of years a newborn
#' would live if the death rates of the period applied for their whole life.
#' It summarizes the death rates of that period. It does not predict how long
#' people born then will live. Because it does not depend on the population's
#' age structure, areas can be compared without standardizing.
#'
#' @section Data:
#'
#' Each group needs one row for every age band: under 1, 1 to 4, five-year
#' bands from 5 to 9, and an open-ended last band starting at `open_age`.
#' [islh_age_group()] makes the bands, and [islh_bc_population()] takes the
#' same `breaks` as its `age_breaks`:
#'
#' ```r
#' bands <- c(0, 1, seq(5, 90, by = 5))
#' islh_age_group(age, breaks = bands)
#' ```
#'
#' * Keep bands with no deaths, as zeros. A missing band is an error.
#' * To pool years, sum the deaths and sum the populations over the same
#'   years. The summed population is person-years at risk. Do not average
#'   either one: the interval depends on the number of deaths.
#' * Leave out deaths with an unknown age or area only after counting them,
#'   and report how many there were. Each one left out raises life expectancy
#'   slightly.
#'
#' @section Method:
#'
#' The method is Chiang's abridged life table (Chiang 1984), known as Chiang
#' II. People who die in an age band are taken to live half of it on average,
#' or 0.1 of it for the first year of life, when most deaths come soon after
#' birth. In the open-ended band, life expectancy is the population divided by
#' the deaths.
#'
#' The interval is the estimate plus or minus a normal quantile times the
#' standard error. The variance is Chiang's, plus a term for the open-ended
#' band, whose length of life is also estimated (Silcocks and others 2001).
#' Leaving that term out makes the interval too narrow. The English public
#' health tools use the same method, so results agree with
#' `PHEindicatormethods::phe_life_expectancy()`.
#'
#' Published figures can differ slightly, because methods differ. For BC in
#' 2007 to 2009, this function agrees with Statistics Canada's life expectancy
#' at birth and at 65 to within 0.1 years. Compare areas using figures from
#' one method, and with the same `open_age`.
#'
#' @section Small areas:
#'
#' In small populations life expectancy tends to be overestimated, and the
#' interval is less reliable (Eayres and Williams 2004). Pool several years,
#' or combine areas. `flag` names the problems found:
#'
#' * `"small_population"`: fewer than 5,000 person-years at all ages, the
#'   smallest number Eayres and Williams consider reasonable. The estimate is
#'   given; treat it as unstable.
#' * `"wide_interval"`: the 95% interval is more than 20 years wide, whatever
#'   `conf` is. The estimate is given; do not publish it on its own.
#' * `"zero_population"`: an age band has nobody in it, so it has no death
#'   rate. The estimate is `NA`.
#' * `"no_open_deaths"`: the open-ended band has no deaths, so the length of
#'   life in it cannot be estimated. The estimate is `NA`.
#' * `"deaths_exceed_population"`: an age band has more deaths than
#'   person-years, which usually means the two do not cover the same area or
#'   period. The estimate is `NA`.
#'
#' Several flags are separated by `"; "`. Only problems at `at_age` and older
#' count, except `"small_population"`. No flag does not mean an estimate is
#' precise: read the interval. The flags are not a disclosure rule either.
#' Apply your release's suppression rule to the deaths.
#'
#' @param data A data frame with one row per age band in each `by` group.
#' @param deaths <[`tidy-select`][dplyr::dplyr_tidy_select]> Column of whole
#'   death counts.
#' @param population <[`tidy-select`][dplyr::dplyr_tidy_select]> Column of
#'   population or person-years at risk, for the same years as the deaths.
#' @param age <[`tidy-select`][dplyr::dplyr_tidy_select]> Column of age
#'   bands: labels as [islh_age_group()] writes them (`"0"`, `"1-4"`, `"5-9"`,
#'   up to `"90+"`), or the first age of each band as a number (0, 1, 5, up
#'   to 90).
#' @param by <[`tidy-select`][dplyr::dplyr_tidy_select]> Optional grouping
#'   columns, such as an area, a sex or a period.
#' @param at_age Ages to give life expectancy at, each the first age of a
#'   band. 0 is life expectancy at birth; 65 is the years still to live, on
#'   average, for someone who has reached 65.
#' @param open_age First age of the open-ended last band: a multiple of 5
#'   from 75 to 100. Use 85 for data that stop at `"85+"`.
#' @param conf Confidence level.
#'
#' @return A data frame with one row per `by` group and `at_age`: the `by`
#'   columns, then
#'   * `at_age`,
#'   * `life_expectancy`, `lower`, `upper` and `se` (standard error), all in
#'     years,
#'   * `deaths` and `population`, the totals at `at_age` and older,
#'   * `flag`, the problems found, or `NA`, and
#'   * `open_age` and `conf`, so a saved table says how it was calculated.
#' @export
#'
#' @references
#' Chiang CL (1984). *The Life Table and Its Applications*. Robert E. Krieger
#' Publishing.
#'
#' Eayres D, Williams ES (2004). Evaluation of methodologies for small area
#' life expectancy estimation. *Journal of Epidemiology and Community Health*
#' 58(3):243-249.
#'
#' Silcocks PBS, Jenner DA, Reza R (2001). Life expectancy as a summary of
#' mortality in a population: statistical considerations and suitability for
#' use by health authorities. *Journal of Epidemiology and Community Health*
#' 55(1):38-43.
#'
#' @examples
#' library(dplyr)
#'
#' # Simulated deaths and person-years, pooled over five years.
#' ages <- c(0, 1, seq(5, 90, by = 5))
#' areas <- tibble(
#'   area = rep(c("Larger area", "Smaller area"), each = 20),
#'   age_group = rep(islh_age_group(ages, breaks = ages), 2),
#'   deaths = c(
#'     9, 2, 1, 2, 9, 14, 17, 19, 24, 33,
#'     51, 82, 124, 178, 262, 371, 498, 640, 718, 905,
#'     0, 0, 0, 0, 0, 0, 1, 0, 0, 1,
#'     1, 1, 2, 2, 4, 4, 5, 5, 4, 4
#'   ),
#'   population = c(
#'     2400, 10100, 13900, 14600, 14900, 16800, 18200, 18700, 18500, 17600,
#'     17900, 19300, 21900, 22600, 20800, 17500, 12700, 8300, 4900, 4200,
#'     35, 155, 210, 220, 190, 175, 210, 240, 250, 255,
#'     280, 325, 395, 425, 380, 280, 170, 95, 45, 20
#'   )
#' )
#'
#' # The smaller area has fewer than 5,000 person-years, so it is flagged.
#' areas |>
#'   islh_life_expectancy(deaths, population, age_group, by = area)
#'
#' # At birth and at 65.
#' areas |>
#'   filter(area == "Larger area") |>
#'   islh_life_expectancy(deaths, population, age_group, at_age = c(0, 65))
islh_life_expectancy <- function(
  data,
  deaths,
  population,
  age,
  by = NULL,
  at_age = 0,
  open_age = 90,
  conf = 0.95
) {
  if (!is.data.frame(data)) {
    .islh_abort("{.arg data} must be a data frame.")
  }
  conf <- .islh_check_conf(conf)
  bounds <- .islh_le_bounds(open_age)
  if (
    !is.numeric(at_age) ||
      length(at_age) == 0L ||
      !all(at_age %in% bounds) ||
      anyDuplicated(at_age)
  ) {
    .islh_abort(
      "{.arg at_age} must be distinct first ages of the bands: 0, 1, 5, 10
       and so on up to {.arg open_age}."
    )
  }

  names_used <- c(
    deaths = .islh_surv_select(data, rlang::enquo(deaths), "deaths", 1L, 1L),
    population = .islh_surv_select(
      data,
      rlang::enquo(population),
      "population",
      1L,
      1L
    ),
    age = .islh_surv_select(data, rlang::enquo(age), "age", 1L, 1L)
  )
  by_names <- .islh_surv_select(data, rlang::enquo(by), "by")
  if (anyDuplicated(names_used)) {
    .islh_abort(
      "{.arg deaths}, {.arg population} and {.arg age} must be different
       columns."
    )
  }
  shared <- intersect(names_used, by_names)
  if (length(shared) > 0L) {
    .islh_abort(
      "{.field {shared}} cannot be both {.arg by} and {.arg deaths},
       {.arg population} or {.arg age}."
    )
  }
  .islh_surv_check_reserved(
    by_names,
    c(
      "at_age",
      "life_expectancy",
      "lower",
      "upper",
      "se",
      "deaths",
      "population",
      "flag",
      "open_age",
      "conf"
    )
  )
  work <- as.data.frame(data)
  if (nrow(work) == 0L) {
    .islh_abort("{.arg data} must contain at least one row.")
  }

  d <- .islh_check_counts(
    work[[names_used[["deaths"]]]],
    names_used[["deaths"]],
    allow_na = FALSE
  )
  p <- .islh_check_population(
    work[[names_used[["population"]]]],
    names_used[["population"]],
    allow_zero = TRUE
  )
  band <- .islh_le_band(work[[names_used[["age"]]]], bounds)

  # One column per group, in order of first appearance, and one row per band.
  ids <- .islh_key_ids(list(work), by_names)[[1]]
  group <- match(ids, unique(ids))
  first <- match(unique(ids), ids)
  n_groups <- length(first)
  .islh_le_check_bands(band, group, bounds, work[first, by_names, drop = FALSE])
  cell <- cbind(band, group)
  deaths_at <- population_at <- matrix(0, length(bounds), n_groups)
  deaths_at[cell] <- d
  population_at[cell] <- p

  nobody <- population_at == 0
  impossible <- nobody & deaths_at > 0
  if (any(impossible)) {
    .islh_abort(c(
      "{sum(impossible)} age band{?s} {?has/have} deaths but no population.",
      i = "Check that the deaths and the population cover the same areas,
           years and sexes."
    ))
  }

  table <- .islh_life_table(deaths_at, population_at, bounds)

  # Whether each problem occurs at or above each age.
  above <- function(x) apply(x, 2, function(v) rev(cumsum(rev(v))))
  no_open_deaths <- matrix(FALSE, length(bounds), n_groups)
  last <- length(bounds)
  no_open_deaths[last, ] <- deaths_at[last, ] == 0 & !nobody[last, ]
  exceeds <- deaths_at > population_at
  width <- 2 * stats::qnorm(0.975) * table$se
  problems <- list(
    small_population = matrix(
      colSums(population_at) < .islh_le_min_person_years,
      length(bounds),
      n_groups,
      byrow = TRUE
    ),
    zero_population = above(nobody) > 0,
    no_open_deaths = above(no_open_deaths) > 0,
    deaths_exceed_population = above(exceeds) > 0
  )
  unusable <- problems$zero_population |
    problems$no_open_deaths |
    problems$deaths_exceed_population
  problems$wide_interval <- !unusable & width > .islh_le_max_width
  table$estimate[unusable] <- NA_real_
  table$se[unusable] <- NA_real_

  # One row per group and age asked for, groups first.
  rows <- cbind(
    rep(match(at_age, bounds), times = n_groups),
    rep(seq_len(n_groups), each = length(at_age))
  )
  flags <- vapply(
    seq_len(nrow(rows)),
    function(i) {
      found <- vapply(
        problems,
        function(x) x[rows[i, , drop = FALSE]],
        logical(1)
      )
      if (any(found)) {
        paste(names(found)[found], collapse = "; ")
      } else {
        NA_character_
      }
    },
    character(1)
  )
  if (!all(is.na(flags))) {
    .islh_inform(c(
      "{sum(!is.na(flags))} of {length(flags)} estimate{?s} {?has/have} a
       problem named in {.field flag}.",
      i = if (anyNA(table$estimate[rows])) {
        "{sum(is.na(table$estimate[rows]))} could not be calculated and
         {?is/are} {.code NA}."
      }
    ))
  }

  estimate <- table$estimate[rows]
  se <- table$se[rows]
  z <- stats::qnorm(1 - (1 - conf) / 2)
  out <- work[first[rows[, 2]], by_names, drop = FALSE]
  out$at_age <- bounds[rows[, 1]]
  out$life_expectancy <- estimate
  out$lower <- pmax(estimate - z * se, 0)
  out$upper <- estimate + z * se
  out$se <- se
  out$deaths <- above(deaths_at)[rows]
  out$population <- above(population_at)[rows]
  out$flag <- flags
  out$open_age <- open_age
  out$conf <- conf
  rownames(out) <- NULL
  out
}

# Chiang's abridged life table, for a matrix with one row per age band and
# one column per group.
#
# Life expectancy is built from the oldest band down, as
# e[i] = n[i] * (p[i] + a[i] * q[i]) + p[i] * e[i + 1], rather than from the
# number surviving to each age. The two are the same algebraically, but this
# form does not divide by the number of survivors, which can be zero.
.islh_life_table <- function(deaths, population, bounds) {
  last <- length(bounds)
  width <- diff(bounds)
  lived <- ifelse(bounds == 0, 0.1, 0.5)
  rate <- deaths / population

  estimate <- variance <- matrix(NA_real_, last, ncol(deaths))
  # The open-ended band: length of life is 1 / rate. Its variance, by the
  # delta method with Poisson deaths, is 1 / (deaths * rate^2).
  estimate[last, ] <- 1 / rate[last, ]
  variance[last, ] <- 1 / (deaths[last, ] * rate[last, ]^2)

  for (i in rev(seq_len(last - 1L))) {
    n <- width[i]
    a <- lived[i]
    # Above a rate of 1 / (a * n) the formula passes 1, so everyone who
    # reaches the band dies in it.
    q <- pmin(n * rate[i, ] / (1 + n * (1 - a) * rate[i, ]), 1)
    p <- 1 - q
    # Written as q^2 (1 - q) / deaths by Chiang; zero when there are no
    # deaths.
    q_variance <- ifelse(deaths[i, ] > 0, q^2 * p / deaths[i, ], 0)
    estimate[i, ] <- n * (p + a * q) + p * estimate[i + 1L, ]
    variance[i, ] <- p^2 *
      variance[i + 1L, ] +
      q_variance * (n * (1 - a) + estimate[i + 1L, ])^2
  }
  list(estimate = estimate, se = sqrt(variance))
}

.islh_le_bounds <- function(open_age, call = rlang::caller_env()) {
  if (
    !is.numeric(open_age) ||
      length(open_age) != 1L ||
      !open_age %in% seq(75, 100, by = 5)
  ) {
    .islh_abort(
      "{.arg open_age} must be a multiple of 5 from 75 to 100.",
      call = call
    )
  }
  c(0, 1, seq(5, open_age, by = 5))
}

# The position in `bounds` of each row's age band.
.islh_le_band <- function(age, bounds, call = rlang::caller_env()) {
  if (is.numeric(age)) {
    shown <- age
    band <- match(age, bounds)
  } else if (is.character(age) || is.factor(age)) {
    shown <- as.character(age)
    # An en dash, as in published tables, reads the same as a hyphen.
    label <- gsub("\u2013", "-", gsub("[[:space:]]", "", shown), fixed = TRUE)
    band <- match(label, levels(islh_age_group(numeric(), breaks = bounds)))
  } else {
    .islh_abort(
      "{.arg age} must hold age-band labels or the first age of each band,
       not {.cls {class(age)[1]}}.",
      call = call
    )
  }
  if (anyNA(age)) {
    .islh_abort(
      c(
        "{.arg age} must not contain missing values.",
        i = "Decide how to handle deaths with an unknown age first, and report
             how many there were."
      ),
      call = call
    )
  }
  if (anyNA(band)) {
    unknown <- unique(shown[is.na(band)])
    open_age <- max(bounds)
    .islh_abort(
      c(
        "{.arg age} has {length(unknown)} value{?s} that {?is/are} not an age
         band of the life table: {.val {unknown}}.",
        i = "The bands are 0, 1-4, 5-9 and so on up to {open_age}+. Make them
             with {.code islh_age_group(age, breaks = c(0, 1, seq(5,
             {open_age}, by = 5)))}.",
        i = "If the last band starts at another age, set {.arg open_age}."
      ),
      call = call
    )
  }
  band
}

# Every group needs each band exactly once.
.islh_le_check_bands <- function(
  band,
  group,
  bounds,
  keys,
  call = rlang::caller_env()
) {
  rows <- table(
    factor(band, seq_along(bounds)),
    factor(group, seq_len(nrow(keys)))
  )
  labels <- levels(islh_age_group(numeric(), breaks = bounds))
  where <- function(j) {
    if (ncol(keys) > 0L) .islh_describe_keys(keys[j, , drop = FALSE])
  }
  repeated <- which(colSums(rows > 1L) > 0L)
  if (length(repeated) > 0L) {
    place <- where(repeated[1])
    .islh_abort(
      c(
        "{.arg data} has more than one row for some age bands.",
        x = if (!is.null(place)) "First in {place}.",
        i = "Name every grouping column in {.arg by}, or sum the deaths and
             the population over the other columns, such as year, first."
      ),
      call = call
    )
  }
  incomplete <- which(colSums(rows == 0L) > 0L)
  if (length(incomplete) > 0L) {
    place <- where(incomplete[1])
    absent <- labels[rows[, incomplete[1]] == 0L]
    .islh_abort(
      c(
        "{.arg data} is missing age bands.",
        x = if (is.null(place)) {
          "Missing: {.val {absent}}."
        } else {
          "{length(incomplete)} group{?s} {?is/are} incomplete. First: {place},
           missing {.val {absent}}."
        },
        i = "Keep bands with no deaths, with a count of 0 and their
             population."
      ),
      call = call
    )
  }
  invisible(NULL)
}
