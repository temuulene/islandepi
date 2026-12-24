#' Compare an area with a reference, ready for a slide callout
#'
#' Gives everything a slide needs to compare a rate or proportion with a
#' reference, such as Island Health with British Columbia, in one row: the
#' two values, their ratio with a confidence interval, the difference, and a
#' plain word for the direction. Writing callouts from this table, rather
#' than typing them, keeps every number on a slide in step with its figure.
#'
#' @section Nested comparisons:
#'
#' Island Health is part of British Columbia, and a local health area is part
#' of Island Health. Their counts are not independent, so the usual interval
#' for a ratio of two rates does not apply. `nested` has no default because
#' choosing wrongly gives the wrong interval.
#'
#' With `nested = TRUE`, the area is compared with the rest of the reference
#' (the reference minus the area), where the counts are independent. The
#' ratio to the whole reference is a fixed, increasing function of the ratio
#' to the rest of it: \eqn{R = R' / (wR' + 1 - w)}, where \eqn{w} is the
#' area's share of the reference population. So the interval for the ratio
#' to the rest converts exactly to an interval for the ratio to the whole,
#' and the reported ratio is the one readers expect: the area against the
#' whole reference, such as Island Health against all of BC. Because the area
#' pulls the reference towards itself, the ratio to the whole is always
#' closer to 1 than the ratio to the rest.
#'
#' Use `nested = FALSE` for areas that do not overlap, such as two HSDAs, or
#' one area in two separate periods.
#'
#' @section Intervals:
#'
#' * The area's own interval is from [islh_crude_rate()] for a rate, and the
#'   Wilson interval from [islh_proportion()] for a proportion.
#' * The rate ratio interval is the exact conditional interval of
#'   [islh_rate_ratio()]. Its assumptions apply: independent Poisson counts
#'   and fixed denominators.
#' * The proportion ratio interval is the Katz log interval. It is missing
#'   when either group has no events, since a ratio with a zero has no
#'   log-scale interval. Katz gives a group at 100% no variance, so when both
#'   proportions are 100% the interval is exactly 1 to 1; report the counts.
#'
#' `direction` is `"higher"` or `"lower"` when the ratio's interval excludes
#' 1, and `"similar"` when it includes 1. `"similar"` means the data do not
#' show a difference, not that the two are shown to be the same. A large
#' population can make a small difference `"higher"`; judge whether it
#' matters by its size as well.
#'
#' The comparison is of crude rates. When the area and the reference differ
#' in age structure, as Island Health and BC do, compare age-standardized
#' rates with [islh_dsr_ratio()] for a rate that could be affected by age.
#'
#' @param cases,population For a rate, the area's cases and population or
#'   person-time. For a proportion, the count with the outcome and the number
#'   eligible.
#' @param reference_cases,reference_population The same for the reference.
#'   With `nested = TRUE`, these include the area. Each argument may be
#'   length 1 or the common length.
#' @param nested `TRUE` when the area is part of the reference, as Island
#'   Health is part of BC. See the nested comparisons section. There is no
#'   default.
#' @param type `"rate"` or `"proportion"`.
#' @param per Scale of `value`, `reference_value` and `difference`. Defaults
#'   to 100,000 for a rate and 1 for a proportion.
#' @param conf Confidence level.
#' @param reference_name Name of the reference, used in `summary`.
#' @param area_names How recognized Island Health area and comparator names
#'   are written in `summary`: `"short"` (`"BC"`, `"South Island"`, matching
#'   `islandbrand::islh_stat_callout()`), `"official"` (`"British Columbia"`,
#'   `"South Vancouver Island"`), or `"as_is"` (exactly as given in
#'   `reference_name`). Unrecognized names, such as `"Canada"`, are always
#'   kept as written.
#'
#' @return A data frame with one row per comparison:
#'   * `cases`, `population`, `reference_cases`, `reference_population`: the
#'     inputs, recycled to one row each.
#'   * `value`, `lower`, `upper`: the area's rate or proportion and its
#'     interval.
#'   * `reference_value`: the reference's rate or proportion.
#'   * `ratio`, `ratio_lower`, `ratio_upper`: area over reference, with its
#'     interval.
#'   * `difference`: `value - reference_value`.
#'   * `pct_difference`: how much higher or lower the area is, as a percentage
#'     of the reference: `(ratio - 1) * 100`.
#'   * `direction`: `"higher"`, `"similar"` or `"lower"`.
#'   * `summary`: a phrase for a callout, such as `"28% higher than BC"`.
#'     Rates of twice the reference or more read `"2.1 times the BC rate"`.
#'     Proportions are compared in percentage points, such as `"7.9 percentage
#'     points higher than BC"`. Set `area_names = "official"` for formal
#'     report prose (`"British Columbia"`).
#'   * `reference_name`, `type`, `per`, `conf` and `nested`, so a saved table
#'     says how it was made.
#' @export
#'
#' @references
#' Katz D, Baptista J, Azen SP, Pike MC (1978). Obtaining confidence intervals
#' for the risk ratio in cohort studies. *Biometrics* 34(3):469-474.
#'
#' @examples
#' # Simulated counts: an area of 930,000 within a province of 5.7 million.
#' islh_compare_reference(
#'   cases = 4950,
#'   population = 930000,
#'   reference_cases = 25600,
#'   reference_population = 5700000,
#'   nested = TRUE
#' )
#'
#' # A proportion: 73.2% against 65.3% (73% and 65% on a slide tile).
#' islh_compare_reference(
#'   cases = 7320,
#'   population = 10000,
#'   reference_cases = 39180,
#'   reference_population = 60000,
#'   nested = TRUE,
#'   type = "proportion",
#'   per = 100
#' )
#'
#' # Two areas that do not overlap.
#' islh_compare_reference(
#'   cases = 205,
#'   population = 133395,
#'   reference_cases = 160,
#'   reference_population = 258999,
#'   nested = FALSE,
#'   reference_name = "Greater Victoria"
#' )$summary
islh_compare_reference <- function(
  cases,
  population,
  reference_cases,
  reference_population,
  nested,
  type = c("rate", "proportion"),
  per = NULL,
  conf = 0.95,
  reference_name = "British Columbia",
  area_names = c("short", "official", "as_is")
) {
  type <- match.arg(type)
  area_names <- match.arg(area_names)
  conf <- .islh_check_conf(conf)
  if (missing(nested)) {
    .islh_abort(c(
      "{.arg nested} must be supplied.",
      i = "Use {.code TRUE} when the area is part of the reference, as Island
           Health is part of BC, and {.code FALSE} when they do not overlap.
           The two need different intervals."
    ))
  }
  nested <- .islh_check_flag(nested, "nested")
  if (is.null(per)) {
    per <- if (type == "rate") 100000 else 1
  }
  per <- .islh_check_scalar_positive(per, "per")
  if (
    !is.character(reference_name) ||
      length(reference_name) != 1L ||
      is.na(reference_name) ||
      !nzchar(trimws(reference_name))
  ) {
    .islh_abort("{.arg reference_name} must be one non-empty string.")
  }

  inputs <- list(
    cases = cases,
    population = population,
    reference_cases = reference_cases,
    reference_population = reference_population
  )
  lengths <- lengths(inputs)
  n <- .islh_common_length(lengths)
  if (is.na(n)) {
    .islh_abort(c(
      "The counts and populations must have length 1 or a common length.",
      x = "Lengths are {lengths}."
    ))
  }
  x <- rep(.islh_check_counts(cases, "cases", allow_na = FALSE), length.out = n)
  y <- rep(
    .islh_check_counts(reference_cases, "reference_cases", allow_na = FALSE),
    length.out = n
  )
  if (type == "proportion") {
    px <- .islh_check_counts(population, "population", allow_na = FALSE)
    py <- .islh_check_counts(
      reference_population,
      "reference_population",
      allow_na = FALSE
    )
  } else {
    px <- .islh_check_population(population)
    py <- .islh_check_population(reference_population, "reference_population")
  }
  px <- rep(px, length.out = n)
  py <- rep(py, length.out = n)

  # A proportion's reference needs people in it, and no more events than
  # people. Nested, so does the rest of the reference.
  if (type == "proportion") {
    checks <- list(
      list(
        bad = py == 0,
        message = "{.arg reference_population} must be positive."
      ),
      list(
        bad = y > py,
        message = "{.arg reference_cases} must not be larger than
                   {.arg reference_population}."
      )
    )
    if (nested) {
      checks <- c(
        checks,
        list(list(
          bad = py > px & (y - x) > (py - px),
          message = "The rest of the reference, outside the area, has more
                     events than people."
        ))
      )
    }
    for (check in checks) {
      bad <- which(check$bad)
      if (length(bad) > 0L) {
        .islh_abort(c(
          check$message,
          x = "{cli::qty(length(bad))}Row{?s} {.val {bad}}.",
          i = "Check that the counts and denominators are in the right
               columns."
        ))
      }
    }
  }

  if (nested) {
    bad <- which(y < x | py <= px)
    if (length(bad) > 0L) {
      .islh_abort(c(
        "With {.code nested = TRUE}, the reference must contain the area.",
        x = "{cli::qty(length(bad))}Row{?s} {.val {bad}} {?has/have} fewer
             reference cases than area cases, or a reference population no
             larger than the area's.",
        i = "Check the columns, or use {.code nested = FALSE} if the two do
             not overlap."
      ))
    }
  }

  if (type == "rate") {
    own <- islh_crude_rate(x, px, per = per, conf = conf)
    value <- own$rate
    ratio <- .islh_reference_rate_ratio(x, px, y, py, nested, conf)
  } else {
    own <- islh_proportion(x, px, per = per, conf = conf)
    value <- own$proportion
    ratio <- .islh_reference_prop_ratio(x, px, y, py, nested, conf)
  }
  reference_value <- y / py * per

  direction <- ifelse(
    is.na(ratio$lower) | is.na(ratio$upper),
    NA_character_,
    ifelse(
      ratio$lower > 1,
      "higher",
      ifelse(ratio$upper < 1, "lower", "similar")
    )
  )
  pct_difference <- (ratio$ratio - 1) * 100
  difference <- value - reference_value

  data.frame(
    cases = x,
    population = px,
    reference_cases = y,
    reference_population = py,
    value = value,
    lower = own$lower,
    upper = own$upper,
    reference_value = reference_value,
    ratio = ratio$ratio,
    ratio_lower = ratio$lower,
    ratio_upper = ratio$upper,
    difference = difference,
    pct_difference = pct_difference,
    direction = direction,
    summary = .islh_reference_summary(
      direction,
      ratio = ratio$ratio,
      pct_difference = pct_difference,
      points = difference * 100 / per,
      type = type,
      reference_name = .islh_format_reference_name(reference_name, area_names)
    ),
    reference_name = rep(reference_name, n),
    type = rep(type, n),
    per = rep(per, n),
    conf = rep(conf, n),
    nested = rep(nested, n),
    stringsAsFactors = FALSE
  )
}

# Format recognized Island Health area and comparator names in `summary` the
# same way islandbrand's islh_area_name() does, leaving other names unchanged.
.islh_format_reference_name <- function(name, style) {
  if (style == "as_is") {
    return(name)
  }
  roster <- .islh_lha_roster
  hsda_names <- unique(roster$hsda_name)
  hsda_codes <- unique(roster$hsda_code)
  official <- c(
    stats::setNames(roster$lha_name, tolower(roster$lha_name)),
    stats::setNames(roster$lha_name, tolower(roster$lha_code)),
    stats::setNames(
      roster$lha_name[match(.islh_lha_aliases, roster$lha_code)],
      names(.islh_lha_aliases)
    ),
    stats::setNames(hsda_names, tolower(hsda_names)),
    stats::setNames(hsda_names, tolower(hsda_codes)),
    stats::setNames(names(.islh_hsda_short), tolower(.islh_hsda_short)),
    "island health" = "Island Health",
    "british columbia" = "British Columbia",
    .islh_comparator_aliases
  )
  key <- tolower(trimws(name))
  hit <- unname(official[key])
  if (is.na(hit)) {
    return(name)
  }
  if (style == "short") {
    short <- c(.islh_hsda_short, "British Columbia" = "BC")
    if (hit %in% names(short)) {
      return(unname(short[hit]))
    }
  }
  hit
}

# Rate ratio of the area to the whole reference. Nested: the exact
# conditional interval for the area against the rest of the reference,
# converted to the ratio to the whole. Given the total count x + z, x is
# binomial with p = R' / (R' + k), where R' is the ratio to the rest and
# k = rest population / area population = (1 - w) / w, with w the area's
# share of the reference population. So R' = pk / (1 - p), and
# R = R' / (wR' + 1 - w) = pk / (wpk + (1 - w)(1 - p)). Since wk = 1 - w,
# that is simply p / w: the area's share of the reference's cases over its
# share of the reference's population. p = 1 gives the finite limit 1 / w.
.islh_reference_rate_ratio <- function(x, px, y, py, nested, conf) {
  if (!nested) {
    return(.islh_poisson_ratio_limits(x, y, exposure_ratio = py / px, conf))
  }
  alpha <- 1 - conf
  z <- y - x
  w <- px / py
  usable <- y > 0
  p_lower <- ifelse(x == 0, 0, stats::qbeta(alpha / 2, pmax(x, 1), z + 1))
  p_upper <- ifelse(z == 0, 1, stats::qbeta(1 - alpha / 2, x + 1, pmax(z, 1)))
  to_ratio <- function(p) p / w
  list(
    ratio = ifelse(usable, (x / px) / (y / py), NA_real_),
    lower = ifelse(usable, to_ratio(p_lower), NA_real_),
    upper = ifelse(usable, to_ratio(p_upper), NA_real_)
  )
}

# Proportion ratio with the Katz log interval, against the rest of the
# reference when nested, converted to the ratio to the whole.
.islh_reference_prop_ratio <- function(x, nx, y, ny, nested, conf) {
  q <- stats::qnorm(1 - (1 - conf) / 2)
  if (nested) {
    other <- y - x
    n_other <- ny - nx
  } else {
    other <- y
    n_other <- ny
  }
  usable <- x > 0 & other > 0
  log_ratio <- log(pmax(x, 1) / nx) - log(pmax(other, 1) / n_other)
  # The variance is zero, not slightly negative, when both proportions are
  # 100%; floating-point rounding would otherwise make it NaN.
  se <- sqrt(pmax(
    1 / pmax(x, 1) - 1 / nx + 1 / pmax(other, 1) - 1 / n_other,
    0
  ))
  lower <- exp(log_ratio - q * se)
  upper <- exp(log_ratio + q * se)
  if (nested) {
    w <- nx / ny
    to_whole <- function(r) r / (w * r + 1 - w)
    lower <- to_whole(lower)
    upper <- to_whole(upper)
  }
  if (any(!usable)) {
    where <- if (nested) {
      "the area or in the rest of the reference outside it"
    } else {
      "the area or the reference"
    }
    .islh_inform(c(
      "Some comparisons have no events in {where}, so their ratio interval
       is {.code NA}.",
      i = "Report the two proportions instead."
    ))
  }
  list(
    ratio = ifelse(y > 0, (x / nx) / (y / ny), NA_real_),
    lower = ifelse(usable, lower, NA_real_),
    upper = ifelse(usable, upper, NA_real_)
  )
}

.islh_reference_summary <- function(
  direction,
  ratio,
  pct_difference,
  points,
  type,
  reference_name
) {
  out <- rep(NA_character_, length(direction))
  similar <- !is.na(direction) & direction == "similar"
  out[similar] <- paste("similar to", reference_name)
  differs <- !is.na(direction) & direction != "similar"
  if (type == "proportion") {
    out[differs] <- paste(
      .islh_format_change(abs(points[differs]), " percentage points"),
      direction[differs],
      "than",
      reference_name
    )
    return(out)
  }
  times <- differs & ratio >= 2
  out[times] <- paste0(
    .islh_format_fixed(ratio[times], 1L),
    " times the ",
    reference_name,
    " rate"
  )
  percent <- differs & !times
  out[percent] <- paste0(
    .islh_format_change(abs(pct_difference[percent]), "%"),
    " ",
    direction[percent],
    " than ",
    reference_name
  )
  out
}

# Rounds halves away from zero, as Excel does, so a number written here
# matches the same number typed from an Excel table. The allowance absorbs
# binary representation error, such as 1.005 * 100 stored as
# 100.49999999999999, and is far too small to move a real value such as
# 0.49999999.
.islh_round_half_up <- function(x, digits) {
  m <- 10^digits
  scaled <- abs(x) * m
  allowance <- 1e-12 * pmax(1, scaled)
  out <- sign(x) * floor(scaled + 0.5 + allowance) / m
  out[!is.na(out) & out == 0] <- 0
  out
}

.islh_format_fixed <- function(x, digits) {
  out <- rep(NA_character_, length(x))
  ok <- !is.na(x)
  out[ok] <- formatC(
    .islh_round_half_up(x[ok], digits),
    format = "f",
    digits = digits,
    big.mark = ","
  )
  out
}

# Whole numbers, or one decimal place below 10, as islandbrand writes
# percentages, followed by `unit`. A difference that rounds to zero but is
# not zero reads "less than 0.1", rather than a "0.0% higher" that
# contradicts itself. Keep this rule in step with islandbrand's
# islh_label_pct().
.islh_format_change <- function(x, unit = "") {
  digits <- ifelse(abs(.islh_round_half_up(x, 1)) < 10, 1L, 0L)
  out <- rep(NA_character_, length(x))
  for (d in unique(digits[!is.na(x)])) {
    at <- !is.na(x) & digits == d
    out[at] <- .islh_format_fixed(x[at], d)
  }
  tiny <- !is.na(x) & x != 0 & .islh_round_half_up(abs(x), 1) == 0
  out[!is.na(out)] <- paste0(out[!is.na(out)], unit)
  out[tiny] <- paste0("less than 0.1", unit)
  out
}

#' Percent change between two values
#'
#' How much `value` changed from `reference`, as a percentage of `reference`:
#' `(value - reference) / reference * 100`. A rise from 22 to 31 is `40.9`,
#' written `"+41%"` on a slide with
#' `islandbrand::islh_label_pct(change, scale = 1, sign = TRUE)` (`scale = 1`
#' because the result is already a percentage, where 40.9 means 40.9%, not a
#' proportion). For `"1.3 times"`, divide the values instead.
#'
#' The change is missing where `reference` is zero, negative or missing: a
#' rise from zero has no size as a percentage. Report the values.
#'
#' This is arithmetic, not inference. For a change in a rate with an
#' interval, use [islh_rate_ratio()], or [islh_compare_periods()] for
#' surveillance counts.
#'
#' @param value The later or compared values.
#' @param reference The earlier or reference values. Each argument may be
#'   length 1 or the common length.
#'
#' @return A numeric vector of percent changes.
#' @export
#'
#' @examples
#' islh_pct_change(31, 22)
#'
#' # Change from the first year, in a table.
#' rates <- data.frame(year = 2021:2024, rate = c(410.2, 432.8, 455.1, 501.9))
#' rates$change <- islh_pct_change(rates$rate, rates$rate[1])
#' rates
islh_pct_change <- function(value, reference) {
  # Both arguments are forced here, so a missing one is an error rather than
  # a variable of the same name found elsewhere.
  inputs <- list(value = value, reference = reference)
  for (arg in names(inputs)) {
    x <- inputs[[arg]]
    if (!is.numeric(x) || is.factor(x)) {
      .islh_abort("{.arg {arg}} must be numeric.")
    }
    if (any(is.infinite(x))) {
      .islh_abort("{.arg {arg}} must be finite.")
    }
  }
  # Empty in, empty out, as in a mutate() on a table with no rows.
  if (length(value) == 0L && length(reference) == 0L) {
    return(numeric(0))
  }
  n <- max(length(value), length(reference))
  if (
    length(value) == 0L ||
      length(reference) == 0L ||
      !length(value) %in% c(1L, n) ||
      !length(reference) %in% c(1L, n)
  ) {
    .islh_abort(
      "{.arg value} and {.arg reference} must have length 1 or a common
       length."
    )
  }
  value <- rep(value, length.out = n)
  reference <- rep(reference, length.out = n)
  ifelse(
    !is.na(reference) & reference > 0,
    (value - reference) / reference * 100,
    NA_real_
  )
}

#' Ratio of the highest to the lowest area
#'
#' The gap between the areas with the highest and lowest values, such as the
#' local health areas with the highest and lowest rates, as a ratio and a
#' difference. "The rate in Vancouver Island West is 2.0 times the rate in
#' Saanich Peninsula."
#'
#' @section Interpretation:
#'
#' The highest and lowest of several estimates are the ones most likely to be
#' extreme by chance, so the ratio overstates the real gap, and more so when
#' areas are small. Prefer rates pooled over several years, and
#' age-standardized rates when the areas differ in age structure. Report the
#' two areas' intervals with the ratio. The ratio uses only the two
#' extremes; it does not describe the areas in between.
#'
#' @param data A data frame with one row per area (and `by` group).
#' @param value <[`tidy-select`][dplyr::dplyr_tidy_select]> The value column,
#'   such as a rate.
#' @param area <[`tidy-select`][dplyr::dplyr_tidy_select]> The area column.
#' @param by <[`tidy-select`][dplyr::dplyr_tidy_select]> Optional grouping
#'   columns, such as a year.
#'
#' @return A data frame with one row per `by` group: the `by` columns,
#'   `highest_area`, `highest`, `lowest_area`, `lowest`, `ratio`
#'   (`highest / lowest`), `difference` (`highest - lowest`) and `n_areas`,
#'   the number of areas with a value. Tied areas are listed together,
#'   separated by commas. `ratio` is missing when the lowest value is zero.
#' @export
#'
#' @examples
#' # Simulated rates per 100,000.
#' rates <- data.frame(
#'   area = c("Saanich Peninsula", "Greater Victoria", "Vancouver Island West"),
#'   rate = c(384.8, 502.8, 773.6)
#' )
#' islh_disparity_ratio(rates, value = rate, area = area)
islh_disparity_ratio <- function(data, value, area, by = NULL) {
  if (!is.data.frame(data)) {
    .islh_abort("{.arg data} must be a data frame.")
  }
  value_name <- .islh_surv_select(data, rlang::enquo(value), "value", 1L, 1L)
  area_name <- .islh_surv_select(data, rlang::enquo(area), "area", 1L, 1L)
  by_names <- .islh_surv_select(data, rlang::enquo(by), "by")
  if (identical(value_name, area_name)) {
    .islh_abort("{.arg value} and {.arg area} must be different columns.")
  }
  shared <- intersect(c(value_name, area_name), by_names)
  if (length(shared) > 0L) {
    .islh_abort(
      "{.field {shared}} cannot be both {.arg by} and {.arg value} or
       {.arg area}."
    )
  }
  .islh_surv_check_reserved(
    by_names,
    c(
      "highest_area",
      "highest",
      "lowest_area",
      "lowest",
      "ratio",
      "difference",
      "n_areas"
    )
  )
  work <- as.data.frame(data)
  if (nrow(work) == 0L) {
    .islh_abort("{.arg data} must contain at least one row.")
  }
  x <- work[[value_name]]
  if (!is.numeric(x) || any(is.infinite(x))) {
    .islh_abort("{.field {value_name}} must be numeric and finite.")
  }
  if (any(x < 0, na.rm = TRUE)) {
    .islh_abort("{.field {value_name}} must not be negative.")
  }
  areas <- as.character(work[[area_name]])
  if (anyNA(areas) || any(!nzchar(trimws(areas)))) {
    .islh_abort(
      "{.field {area_name}} must name every area; some are missing or blank."
    )
  }
  totals <- c(
    "island health",
    "british columbia",
    names(.islh_comparator_aliases)
  )
  found <- unique(areas[tolower(trimws(areas)) %in% totals])
  if (length(found) > 0L) {
    .islh_abort(c(
      "{.arg data} includes {.val {found}}.",
      i = "The gap ratio compares areas with each other. Remove comparator
           rows first."
    ))
  }
  # Areas of different sizes make a meaningless gap: an HSDA against an LHA.
  # The check is made within each group, so `by = area_level` can compare
  # LHAs with LHAs and HSDAs with HSDAs in one call. HSDAs are recognized by
  # name, short name or two-digit code.
  key <- tolower(trimws(areas))
  hsda_keys <- tolower(c(
    .islh_lha_roster$hsda_name,
    sub(" Vancouver ", " ", .islh_lha_roster$hsda_name),
    .islh_lha_roster$hsda_code
  ))
  is_hsda <- key %in% hsda_keys
  is_lha <- !is.na(.islh_match_lha(areas))
  group <- .islh_key_ids(list(work), by_names)[[1]]
  level <- if ("area_level" %in% names(work)) {
    as.character(work$area_level)
  } else {
    rep(NA_character_, nrow(work))
  }
  mixed <- vapply(
    split(seq_len(nrow(work)), group),
    function(rows) {
      length(unique(stats::na.omit(level[rows]))) > 1L ||
        (any(is_hsda[rows]) && any(is_lha[rows]))
    },
    logical(1)
  )
  if (any(mixed)) {
    .islh_abort(c(
      "{.arg data} mixes areas of different levels, such as HSDAs and local
       health areas.",
      i = "Keep one level, for example with
           {.code dplyr::filter(data, area_level == \"LHA\")}."
    ))
  }
  if (any(.islh_key_duplicated(work, c(by_names, area_name)))) {
    .islh_abort(
      "{.arg data} has more than one row for some areas within a group."
    )
  }

  # The inputs are copied to `.islh_` columns, so an input named like an
  # output, such as `highest`, cannot be read back mid-summary.
  work$.islh_value <- as.numeric(x)
  work$.islh_area <- areas
  if (anyNA(x)) {
    .islh_inform(
      "{sum(is.na(x))} area{?s} with a missing value {?is/are} left out."
    )
  }
  extreme_areas <- function(value, area, pick) {
    ok <- !is.na(value)
    if (!any(ok)) {
      return(NA_character_)
    }
    target <- pick(value[ok])
    paste(area[ok][value[ok] == target], collapse = ", ")
  }
  extreme <- function(value, pick) {
    if (all(is.na(value))) NA_real_ else pick(value, na.rm = TRUE)
  }
  out <- dplyr::summarise(
    work,
    highest_area = extreme_areas(.data$.islh_value, .data$.islh_area, max),
    highest = extreme(.data$.islh_value, max),
    lowest_area = extreme_areas(.data$.islh_value, .data$.islh_area, min),
    lowest = extreme(.data$.islh_value, min),
    n_areas = sum(!is.na(.data$.islh_value)),
    .by = tidyselect::all_of(by_names)
  )
  # A gap needs two areas. With fewer, or a lowest value of zero, there is
  # no ratio to report.
  enough <- out$n_areas >= 2L
  out$ratio <- ifelse(
    enough & out$lowest > 0,
    out$highest / out$lowest,
    NA_real_
  )
  out$difference <- ifelse(enough, out$highest - out$lowest, NA_real_)
  if (any(!enough)) {
    .islh_inform(c(
      "{sum(!enough)} group{?s} {?has/have} fewer than two areas with a
       value, so {?its/their} ratio and difference are {.code NA}.",
      i = "Pool years or areas so each group has values to compare."
    ))
  }
  if (any(enough & out$lowest == 0, na.rm = TRUE)) {
    .islh_inform(c(
      "The lowest value is zero in some groups, so their ratio is
       {.code NA}.",
      i = "Report the difference, or pool years so every area has events."
    ))
  }
  out <- as.data.frame(out)[c(
    by_names,
    "highest_area",
    "highest",
    "lowest_area",
    "lowest",
    "ratio",
    "difference",
    "n_areas"
  )]
  if (inherits(data, "tbl_df")) {
    out <- dplyr::as_tibble(out)
  }
  out
}
