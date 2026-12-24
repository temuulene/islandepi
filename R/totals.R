# Island Health's local health areas and their HSDAs, with the codes and
# names of the BC Data Catalogue's Local Health Area boundaries. They match
# geography_code and geography_name from islh_bc_population().
.islh_lha_roster <- data.frame(
  lha_code = c(
    "411",
    "412",
    "413",
    "414",
    "421",
    "422",
    "423",
    "424",
    "425",
    "426",
    "431",
    "432",
    "433",
    "434"
  ),
  lha_name = c(
    "Greater Victoria",
    "Western Communities",
    "Saanich Peninsula",
    "Southern Gulf Islands",
    "Cowichan Valley South",
    "Cowichan Valley West",
    "Cowichan Valley North",
    "Greater Nanaimo",
    "Oceanside",
    "Alberni/Clayoquot",
    "Comox Valley",
    "Greater Campbell River",
    "Vancouver Island West",
    "Vancouver Island North"
  ),
  hsda_code = rep(c("41", "42", "43"), times = c(4, 6, 4)),
  hsda_name = rep(
    c(
      "South Vancouver Island",
      "Central Vancouver Island",
      "North Vancouver Island"
    ),
    times = c(4, 6, 4)
  ),
  stringsAsFactors = FALSE
)

# Spellings seen in other sources, matched as well as the official names.
.islh_lha_aliases <- c(
  "alberni-clayoquot" = "426",
  "alberni clayoquot" = "426"
)

# Short HSDA names and comparator aliases, kept in step with islandbrand's
# islh_area_name().
.islh_hsda_short <- c(
  "South Vancouver Island" = "South Island",
  "Central Vancouver Island" = "Central Island",
  "North Vancouver Island" = "North Island"
)

.islh_comparator_aliases <- c(
  "vancouver island health authority" = "Island Health",
  "island health authority" = "Island Health",
  "bc" = "British Columbia",
  "b.c." = "British Columbia",
  "province of british columbia" = "British Columbia"
)

# Which roster row each value names, by code, name or alias, ignoring case.
.islh_match_lha <- function(x) {
  key <- tolower(trimws(as.character(x)))
  roster <- .islh_lha_roster
  at <- match(key, roster$lha_code)
  by_name <- match(key, tolower(roster$lha_name))
  at[is.na(at)] <- by_name[is.na(at)]
  by_alias <- match(.islh_lha_aliases[key], roster$lha_code)
  at[is.na(at)] <- by_alias[is.na(at)]
  at
}

#' Add HSDA, Island Health and BC totals to local health area data
#'
#' Rolls a table of local health areas (LHAs) up to their health service
#' delivery areas (HSDAs) and to Island Health, and adds British Columbia rows
#' when you supply them. The result is the long table the slide figures in
#' islandbrand expect: every level in one `area` column, marked by
#' `area_level`. Filter on `area_level` to one level plus the comparators
#' (for example `area_level != "LHA"` for HSDAs, or `area_level != "HSDA"` for
#' LHAs) before passing the table to `islandbrand::islh_trend_plot()` or
#' `islandbrand::islh_bar_compare()`.
#'
#' Only columns that add up should be summed: counts, populations,
#' person-time. Calculate rates and proportions afterwards, from the summed
#' numerators and denominators, so an HSDA rate is its cases over its
#' population rather than an average of LHA rates.
#'
#' @section Completeness:
#'
#' An HSDA total needs every one of its LHAs, and the Island Health total
#' needs all 14, in every group of `by`. A missing LHA would make the total
#' look complete and be too small. With `complete = TRUE`, the default, a
#' missing LHA stops with a message naming it. Keep LHAs with no cases as
#' rows with a count of zero. With `complete = FALSE`, totals add up the LHAs
#' that are present.
#'
#' A missing value in a summed column makes its totals missing too.
#'
#' Add totals before suppressing small cells: a total built from suppressed
#' cells is wrong, and suppressing a total needs its own review.
#'
#' @param data A data frame with one row per LHA and `by` group.
#' @param area The LHA column, holding codes such as `"424"` or names such as
#'   `"Greater Nanaimo"`.
#' @param values <[`tidy-select`][dplyr::dplyr_tidy_select]> Columns to add
#'   up, such as `c(cases, population)`.
#' @param by <[`tidy-select`][dplyr::dplyr_tidy_select]> Optional grouping
#'   columns, such as `c(year, sex)`. Totals are made within each group.
#' @param levels Which totals to add: `"hsda"`, `"island_health"` or both.
#' @param bc Optional data frame of British Columbia totals, with the `by`
#'   and `values` columns, one row per `by` group. Other columns are dropped.
#' @param complete Require every LHA in every group. See the completeness
#'   section.
#'
#' @return A data frame with the `by` columns, then the column selected by
#'   `area`, under its own name, holding area names for every row,
#'   `area_code` (the LHA or HSDA code, or missing for Island Health and
#'   BC), `area_level` (`"LHA"`, `"HSDA"`, `"Island Health"` or
#'   `"British Columbia"`), `hsda` (the parent HSDA name for LHA rows, the
#'   HSDA's own name for HSDA rows, or missing for Island Health and BC),
#'   and the `values` columns.
#'   Rows run LHAs, then HSDAs, then Island Health, then BC. Other columns are
#'   dropped, because they cannot be added up.
#' @export
#'
#' @examples
#' library(dplyr)
#'
#' # BC Stats' 2025 population of each LHA, with simulated case counts.
#' lha <- islh_lha_population |>
#'   summarise(population = sum(population), .by = c(geography_name, year)) |>
#'   mutate(cases = round(population * 0.004))
#'
#' totals <- islh_add_totals(
#'   lha,
#'   area = geography_name,
#'   values = c(cases, population),
#'   by = year
#' )
#' totals |>
#'   filter(area_level != "LHA") |>
#'   mutate(islh_crude_rate(cases, population) |> select(rate, lower, upper))
islh_add_totals <- function(
  data,
  area,
  values,
  by = NULL,
  levels = c("hsda", "island_health"),
  bc = NULL,
  complete = TRUE
) {
  if (!is.data.frame(data)) {
    .islh_abort("{.arg data} must be a data frame.")
  }
  if (nrow(data) == 0L) {
    .islh_abort("{.arg data} must contain at least one row.")
  }
  complete <- .islh_check_flag(complete, "complete")
  if (
    !is.character(levels) ||
      length(levels) == 0L ||
      anyNA(levels) ||
      !all(levels %in% c("hsda", "island_health"))
  ) {
    .islh_abort(
      "{.arg levels} must be one or both of {.val hsda} and
       {.val island_health}."
    )
  }

  area_name <- .islh_surv_select(data, rlang::enquo(area), "area", 1L, 1L)
  value_names <- .islh_surv_select(data, rlang::enquo(values), "values", 1L)
  by_names <- .islh_surv_select(data, rlang::enquo(by), "by")
  overlap <- intersect(c(area_name, by_names), value_names)
  if (length(overlap) > 0L) {
    .islh_abort(
      "{.field {overlap}} cannot be both summed and used to group."
    )
  }
  if (area_name %in% by_names) {
    .islh_abort("{.arg by} must not include the {.arg area} column.")
  }
  # The result adds `area_code`, `area_level` and `hsda`, and the work below
  # uses `.islh_` columns, so no selected column may already have those names.
  selected <- c(area_name, by_names, value_names)
  clash <- selected[
    selected %in%
      c("area_code", "area_level", "hsda") |
      startsWith(selected, ".islh_")
  ]
  if (length(clash) > 0L) {
    .islh_abort(c(
      "{.field {clash}} {?is a name/are names} the result uses.",
      i = "The result adds {.field area_code}, {.field area_level} and
           {.field hsda}. Rename {cli::qty(clash)}{?this column/these columns}
           first, for example with {.code dplyr::rename()}.",
      if ("hsda" %in% by_names) {
        c(
          i = "{.field hsda} is added automatically for every row, so leave it
               out of {.arg by} unless it holds a different grouping."
        )
      }
    ))
  }
  for (col in value_names) {
    .islh_check_total_values(data[[col]], col)
  }

  work <- as.data.frame(data)[c(by_names, area_name, value_names)]
  row <- .islh_match_lha(work[[area_name]])
  if (anyNA(row)) {
    unknown <- unique(work[[area_name]][is.na(row)])
    .islh_abort(c(
      "{.arg area} must hold Island Health local health area codes or
       names.",
      x = "Not recognized: {.val {unknown}}.",
      i = "HSDA, Island Health or BC rows already in {.arg data} would be
           counted twice. Remove them first."
    ))
  }
  roster <- .islh_lha_roster[row, , drop = FALSE]
  work$.islh_lha <- roster$lha_code
  work$.islh_hsda <- roster$hsda_code
  if (any(.islh_key_duplicated(work, c(by_names, ".islh_lha")))) {
    .islh_abort(c(
      "{.arg data} has more than one row for some LHAs within a {.arg by}
       group.",
      i = "Summarise to one row per LHA first, or add the column that
           separates them to {.arg by}."
    ))
  }

  if (complete) {
    .islh_check_complete_lhas(work, by_names, levels)
  }

  # Sums within each `by` group, keeping groups in order of appearance and a
  # missing grouping value as a group of its own. Values are added as
  # doubles: large integer sums, such as person-days over several years,
  # overflow R's 32-bit integers to NA.
  sum_rows <- function(rows) {
    as.data.frame(dplyr::summarise(
      rows,
      dplyr::across(
        tidyselect::all_of(value_names),
        function(x) sum(as.numeric(x))
      ),
      .by = tidyselect::all_of(by_names)
    ))
  }

  # Areas are staged in `.islh_` columns and renamed at the end, so no
  # caller's column is overwritten on the way.
  lha_out <- work[c(by_names, value_names)]
  for (col in value_names) {
    lha_out[[col]] <- as.numeric(lha_out[[col]])
  }
  lha_out$.islh_area <- roster$lha_name
  lha_out$.islh_area_code <- roster$lha_code
  lha_out$.islh_area_level <- "LHA"
  lha_out$.islh_hsda_col <- roster$hsda_name
  pieces <- list(lha_out)

  if ("hsda" %in% levels) {
    hsda_out <- do.call(
      rbind,
      lapply(split(work, work$.islh_hsda), function(rows) {
        summed <- sum_rows(rows)
        code <- rows$.islh_hsda[1]
        hsda_name <- .islh_lha_roster$hsda_name[
          match(code, .islh_lha_roster$hsda_code)
        ]
        summed$.islh_area <- hsda_name
        summed$.islh_area_code <- code
        summed$.islh_area_level <- "HSDA"
        summed$.islh_hsda_col <- hsda_name
        summed
      })
    )
    pieces <- c(pieces, list(hsda_out))
  }
  if ("island_health" %in% levels) {
    islh_out <- sum_rows(work)
    islh_out$.islh_area <- "Island Health"
    islh_out$.islh_area_code <- NA_character_
    islh_out$.islh_area_level <- "Island Health"
    islh_out$.islh_hsda_col <- NA_character_
    pieces <- c(pieces, list(islh_out))
  }
  if (!is.null(bc)) {
    pieces <- c(
      pieces,
      list(.islh_bc_totals(bc, work, by_names, value_names))
    )
  }

  staged <- c(
    ".islh_area",
    ".islh_area_code",
    ".islh_area_level",
    ".islh_hsda_col"
  )
  out <- dplyr::bind_rows(lapply(pieces, function(piece) {
    as.data.frame(piece)[c(by_names, staged, value_names)]
  }))
  names(out)[match(staged, names(out))] <- c(
    area_name,
    "area_code",
    "area_level",
    "hsda"
  )
  out <- as.data.frame(out)
  rownames(out) <- NULL
  if (inherits(data, "tbl_df")) {
    out <- dplyr::as_tibble(out)
  }
  out
}

# A column to add up: numeric and finite. Missing values are allowed and
# make their totals missing.
.islh_check_total_values <- function(
  x,
  col,
  arg = "data",
  call = rlang::caller_env()
) {
  if (!is.numeric(x)) {
    .islh_abort(
      "{.field {col}} in {.arg {arg}} must be numeric to be added up, not
       {.cls {class(x)[1]}}.",
      call = call
    )
  }
  if (any(is.infinite(x))) {
    .islh_abort(
      "{.field {col}} in {.arg {arg}} must not contain infinite values.",
      call = call
    )
  }
  invisible(x)
}

.islh_check_complete_lhas <- function(
  work,
  by_names,
  levels,
  call = rlang::caller_env()
) {
  roster <- .islh_lha_roster
  group_id <- .islh_key_ids(list(work), by_names)[[1]]
  problems <- character()
  # In order of appearance, so the first problems listed are the first rows.
  for (rows in split(seq_along(group_id), factor(group_id, unique(group_id)))) {
    have <- work$.islh_lha[rows]
    # Island Health needs all 14; an HSDA total needs its own LHAs.
    want <- if ("island_health" %in% levels) {
      roster$lha_code
    } else {
      roster$lha_code[roster$hsda_code %in% work$.islh_hsda[rows]]
    }
    missing <- setdiff(want, have)
    if (length(missing) > 0L) {
      label <- if (length(by_names) == 0L) {
        "The data"
      } else {
        .islh_key_labels(work[rows[1], , drop = FALSE], by_names)
      }
      names_missing <- roster$lha_name[match(missing, roster$lha_code)]
      line <- paste0(label, ": ", paste(names_missing, collapse = ", "))
      # Shown as cli text, so braces in a group value must be escaped.
      line <- gsub("}", "}}", gsub("{", "{{", line, fixed = TRUE), fixed = TRUE)
      problems <- c(problems, line)
    }
  }
  if (length(problems) > 0L) {
    shown <- utils::head(problems, 5L)
    more <- length(problems) - 5L
    .islh_abort(
      c(
        "Some groups are missing local health areas, so their totals would
         be too small.",
        stats::setNames(shown, rep("x", length(shown))),
        if (more > 0L) {
          c(i = "And {more} more group{?s}.")
        },
        i = "Add the missing LHAs with a count of zero, or use
             {.code complete = FALSE} to add up the LHAs present."
      ),
      call = call
    )
  }
  invisible(TRUE)
}

# The BC rows, checked against `data`: the same columns, numeric finite
# values, one row per group, `by` values of the same types, and groups that
# match the data's. BC rows for groups the data do not have are left out,
# and a data group with no BC row is reported, so a figure is never quietly
# missing its comparator.
.islh_bc_totals <- function(
  bc,
  work,
  by_names,
  value_names,
  call = rlang::caller_env()
) {
  if (!is.data.frame(bc)) {
    .islh_abort("{.arg bc} must be a data frame.", call = call)
  }
  if (nrow(bc) == 0L) {
    .islh_abort("{.arg bc} must contain at least one row.", call = call)
  }
  missing <- setdiff(c(by_names, value_names), names(bc))
  if (length(missing) > 0L) {
    .islh_abort(
      c(
        "{.arg bc} must have the {.arg by} and {.arg values} columns.",
        x = "Missing: {.field {missing}}."
      ),
      call = call
    )
  }
  bc <- as.data.frame(bc)[c(by_names, value_names)]
  for (col in value_names) {
    .islh_check_total_values(bc[[col]], col, arg = "bc", call = call)
    bc[[col]] <- as.numeric(bc[[col]])
  }
  if (length(by_names) == 0L) {
    if (nrow(bc) != 1L) {
      .islh_abort(
        "{.arg bc} must have one row when there is no {.arg by}.",
        call = call
      )
    }
  } else {
    for (col in by_names) {
      bc[[col]] <- .islh_match_by_type(bc[[col]], work[[col]], col, call)
    }
    if (any(.islh_key_duplicated(bc, by_names))) {
      .islh_abort(
        "{.arg bc} must have one row per {.arg by} group.",
        call = call
      )
    }
    in_data <- !is.na(.islh_key_match(bc, work, by_names))
    if (any(!in_data)) {
      .islh_inform(
        "{sum(!in_data)} row{?s} of {.arg bc} match{?es/} no {.arg by} group
         in {.arg data} and {?is/are} left out."
      )
      bc <- bc[in_data, , drop = FALSE]
    }
    groups <- work[
      !.islh_key_duplicated(work, by_names),
      by_names,
      drop = FALSE
    ]
    without <- is.na(.islh_key_match(groups, bc, by_names))
    if (any(without)) {
      labels <- .islh_key_labels(groups[without, , drop = FALSE], by_names)
      shown <- paste(utils::head(labels, 3L), collapse = "; ")
      if (length(labels) > 3L) {
        shown <- paste0(shown, "; ...")
      }
      # Shown as cli text, so braces in a group value must be escaped.
      shown <- gsub(
        "}",
        "}}",
        gsub("{", "{{", shown, fixed = TRUE),
        fixed = TRUE
      )
      .islh_inform(c(
        "{sum(without)} {.arg by} group{?s} in {.arg data} {?has/have} no BC
         row, so {?it has/they have} no BC total.",
        i = shown
      ))
    }
  }
  bc$.islh_area <- rep("British Columbia", nrow(bc))
  bc$.islh_area_code <- rep(NA_character_, nrow(bc))
  bc$.islh_area_level <- rep("British Columbia", nrow(bc))
  bc$.islh_hsda_col <- rep(NA_character_, nrow(bc))
  bc
}

# A `by` column in `bc` made the same type as in `data`, so rows bind
# without turning values missing. A factor keeps the data's levels, and a
# value outside them is an error rather than a quiet NA.
.islh_match_by_type <- function(x, template, col, call) {
  # Named before any conversion, so a message reports the type as given.
  given <- class(x)[1]
  if (is.factor(template)) {
    labels <- as.character(x)
    out <- factor(
      labels,
      levels = levels(template),
      ordered = is.ordered(template)
    )
    bad <- unique(labels[!is.na(labels) & is.na(out)])
    if (length(bad) > 0L) {
      .islh_abort(
        c(
          "{.field {col}} in {.arg bc} has values that are not levels of
           {.field {col}} in {.arg data}.",
          x = "Not found: {.val {bad}}."
        ),
        call = call
      )
    }
    return(out)
  }
  if (is.factor(x)) {
    x <- as.character(x)
  }
  same <- (is.numeric(template) && is.numeric(x)) ||
    (is.character(template) && is.character(x)) ||
    (is.logical(template) && is.logical(x)) ||
    identical(class(template), class(x))
  if (!same) {
    .islh_abort(
      c(
        "{.field {col}} in {.arg bc} must be the same type as in
         {.arg data}.",
        x = "It is {.cls {given}} in {.arg bc} and
             {.cls {class(template)[1]}} in {.arg data}."
      ),
      call = call
    )
  }
  # Whole numbers such as years keep the data's integer type, so the column
  # does not change type when the BC rows are added.
  # Only values that fit R's integer range are converted; anything else
  # stays double rather than turning into NA with a warning.
  fits <- is.finite(x) & x == round(x) & abs(x) <= .Machine$integer.max
  if (is.integer(template) && is.double(x) && all(fits | is.na(x))) {
    x <- as.integer(x)
  }
  x
}
