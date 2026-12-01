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
#' `area_level`.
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
#' @return A data frame with the `by` columns, then the `area` column
#'   holding area names for every row, `area_code` (the LHA or HSDA code, or
#'   missing for Island Health and BC), `area_level` (`"LHA"`, `"HSDA"`,
#'   `"Island Health"` or `"British Columbia"`), and the `values` columns.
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
  .islh_surv_check_reserved(by_names, c("area_code", "area_level"))
  for (col in value_names) {
    if (!is.numeric(data[[col]])) {
      .islh_abort(
        "{.field {col}} must be numeric to be added up, not
         {.cls {class(data[[col]])[1]}}."
      )
    }
  }

  work <- as.data.frame(data)[c(by_names, area_name, value_names)]
  row <- .islh_match_lha(work[[area_name]])
  if (anyNA(row)) {
    unknown <- unique(work[[area_name]][is.na(row)])
    .islh_abort(c(
      "{.arg area} must hold Island Health local health area codes or
       names.",
      x = "{cli::qty(unknown)}Not recognized: {.val {unknown}}.",
      i = "HSDA, Island Health or BC rows already in {.arg data} would be
           counted twice. Remove them first."
    ))
  }
  roster <- .islh_lha_roster[row, , drop = FALSE]
  work$.islh_lha <- roster$lha_code
  work$.islh_hsda <- roster$hsda_code
  if (anyDuplicated(work[c(by_names, ".islh_lha")])) {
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
  # missing grouping value as a group of its own.
  sum_rows <- function(rows) {
    as.data.frame(dplyr::summarise(
      rows,
      dplyr::across(tidyselect::all_of(value_names), sum),
      .by = tidyselect::all_of(by_names)
    ))
  }

  lha_out <- work[c(by_names, value_names)]
  lha_out$area <- roster$lha_name
  lha_out$area_code <- roster$lha_code
  lha_out$area_level <- "LHA"
  pieces <- list(lha_out)

  if ("hsda" %in% levels) {
    hsda_out <- do.call(
      rbind,
      lapply(split(work, work$.islh_hsda), function(rows) {
        summed <- sum_rows(rows)
        code <- rows$.islh_hsda[1]
        summed$area <- .islh_lha_roster$hsda_name[
          match(code, .islh_lha_roster$hsda_code)
        ]
        summed$area_code <- code
        summed$area_level <- "HSDA"
        summed
      })
    )
    pieces <- c(pieces, list(hsda_out))
  }
  if ("island_health" %in% levels) {
    islh_out <- sum_rows(work)
    islh_out$area <- "Island Health"
    islh_out$area_code <- NA_character_
    islh_out$area_level <- "Island Health"
    pieces <- c(pieces, list(islh_out))
  }
  if (!is.null(bc)) {
    pieces <- c(pieces, list(.islh_bc_totals(bc, by_names, value_names)))
  }

  out <- do.call(
    rbind,
    lapply(pieces, function(piece) {
      piece <- as.data.frame(piece)
      piece[c(by_names, "area", "area_code", "area_level", value_names)]
    })
  )
  names(out)[names(out) == "area"] <- area_name
  rownames(out) <- NULL
  if (inherits(data, "tbl_df")) {
    out <- dplyr::as_tibble(out)
  }
  out
}

.islh_check_complete_lhas <- function(
  work,
  by_names,
  levels,
  call = rlang::caller_env()
) {
  roster <- .islh_lha_roster
  group_id <- if (length(by_names) == 0L) {
    rep(1L, nrow(work))
  } else {
    dplyr::group_indices(dplyr::group_by(
      work,
      dplyr::across(tidyselect::all_of(by_names))
    ))
  }
  problems <- character()
  for (g in unique(group_id)) {
    have <- work$.islh_lha[group_id == g]
    # Island Health needs all 14; an HSDA total needs its own LHAs.
    want <- if ("island_health" %in% levels) {
      roster$lha_code
    } else {
      present <- work$.islh_hsda[group_id == g]
      roster$lha_code[roster$hsda_code %in% present]
    }
    missing <- setdiff(want, have)
    if (length(missing) > 0L) {
      label <- if (length(by_names) == 0L) {
        "The data"
      } else {
        first <- which(group_id == g)[1]
        paste(
          paste0(
            by_names,
            " = ",
            vapply(
              by_names,
              function(col) as.character(work[[col]][first]),
              character(1)
            )
          ),
          collapse = ", "
        )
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
    .islh_abort(
      c(
        "Some groups are missing local health areas, so their totals would
         be too small.",
        stats::setNames(shown, rep("x", length(shown))),
        if (length(problems) > 5L) {
          c(i = "And {length(problems) - 5} more group{?s}.")
        },
        i = "Add the missing LHAs with a count of zero, or use
             {.code complete = FALSE} to add up the LHAs present."
      ),
      call = call
    )
  }
  invisible(TRUE)
}

.islh_bc_totals <- function(
  bc,
  by_names,
  value_names,
  call = rlang::caller_env()
) {
  if (!is.data.frame(bc)) {
    .islh_abort("{.arg bc} must be a data frame.", call = call)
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
  if (length(by_names) > 0L && anyDuplicated(bc[by_names])) {
    .islh_abort(
      "{.arg bc} must have one row per {.arg by} group.",
      call = call
    )
  }
  if (length(by_names) == 0L && nrow(bc) != 1L) {
    .islh_abort(
      "{.arg bc} must have one row when there is no {.arg by}.",
      call = call
    )
  }
  bc$area <- "British Columbia"
  bc$area_code <- NA_character_
  bc$area_level <- "British Columbia"
  bc
}
