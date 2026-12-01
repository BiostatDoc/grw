#' Read REDCap dates
#'
#' Converts REDCap API dates (`"2026-06-08"`), date-times (`"2026-06-08 14:30"`),
#' `Date` and `POSIXct` values to `Date`. Blank and missing values become `NA`.
#' Any other text becomes `NA` with one warning that says how many values failed.
#'
#' @param x A character, `Date` or date-time vector.
#'
#' @return A `Date` vector the same length as `x`.
#' @export
#' @examples
#' parse_redcap_date(c("2026-06-08", "2026-06-09 14:30", ""))
parse_redcap_date <- function(x) {
  if (inherits(x, "Date")) {
    return(x)
  }
  if (inherits(x, "POSIXt")) {
    return(as.Date(x, tz = time_zone(x)))
  }
  if (is.logical(x) && all(is.na(x))) {
    return(as.Date(rep(NA_character_, length(x))))
  }
  if (!is.character(x)) {
    cli::cli_abort(
      "{.arg x} must be text, a {.cls Date} or a date-time, not {.obj_type_friendly {x}}."
    )
  }

  text <- trimws(x)
  blank <- is.na(text) | text == ""
  time <- "( ([01][0-9]|2[0-3]):[0-5][0-9](:[0-5][0-9])?)?"
  well_formed <- grepl(paste0("^[0-9]{4}-[0-9]{2}-[0-9]{2}", time, "$"), text)
  dates <- as.Date(ifelse(well_formed, substr(text, 1, 10), NA_character_), format = "%Y-%m-%d")

  failed <- !blank & is.na(dates)
  if (any(failed)) {
    cli::cli_warn(c(
      "{sum(failed)} value{?s} could not be read as {?a date/dates}.",
      "i" = "Expected YYYY-MM-DD, as the REDCap API exports.",
      "i" = "First at position {which(failed)[1]}."
    ))
  }
  dates
}

#' Test whether dates fall in a reporting window
#'
#' @param dates Dates in any form [parse_redcap_date()] accepts.
#' @param period A `grw_period` from [report_period()].
#' @param window `"cumulative"` for dates on or before the period's last day, or
#'   `"month"` for dates inside the period.
#'
#' @return A logical vector, `FALSE` where a date is missing.
#' @export
#' @examples
#' in_period(c("2026-05-31", "2026-06-15"), report_period(2026, 6), "month")
in_period <- function(dates, period, window = c("cumulative", "month")) {
  window <- rlang::arg_match(window)
  check_period(period)

  dates <- parse_redcap_date(dates)
  inside <- !is.na(dates) & dates <= period$end
  if (window == "month") {
    inside <- inside & dates >= period$start
  }
  inside
}

#' Count rows whose date falls in a reporting window
#'
#' @param data A data frame.
#' @param date_col The date column, unquoted (tidy evaluation).
#' @inheritParams in_period
#'
#' @return A single integer.
#' @export
#' @examples
#' enrolled <- data.frame(date = c("2026-05-02", "2026-06-03", ""))
#' count_in_period(enrolled, date, report_period(2026, 6), "month")
count_in_period <- function(data, date_col, period, window = c("cumulative", "month")) {
  column <- rlang::enquo(date_col)
  if (rlang::quo_is_symbol(column) && !rlang::as_name(column) %in% names(data)) {
    cli::cli_abort("{.arg data} has no column {.field {rlang::as_name(column)}}.")
  }
  dates <- rlang::eval_tidy(column, data = data)
  if (length(dates) != nrow(data)) {
    cli::cli_abort("{.arg date_col} must give one date per row of {.arg data}.")
  }
  as.integer(sum(in_period(dates, period, window)))
}

#' Earliest and latest dates
#'
#' @param dates Dates in any form [parse_redcap_date()] accepts.
#'
#' @return A single `Date`, or `NA` when there are no dates.
#' @export
#' @examples
#' first_date(c("2026-06-03", "", "2026-01-15"))
#' last_date(c("2026-06-03", "", "2026-01-15"))
first_date <- function(dates) {
  extreme_date(dates, min)
}

#' @rdname first_date
#' @export
last_date <- function(dates) {
  extreme_date(dates, max)
}

#' Test REDCap checkbox fields
#'
#' REDCap exports a checkbox field `x` as one column per choice, `x___1`,
#' `x___2` and so on, holding 1 (or "Checked" in label exports) when checked.
#'
#' @param data A data frame of REDCap records.
#' @param field The checkbox field name, such as `"race"`.
#' @param codes The choice codes to test.
#'
#' @return A logical vector, `TRUE` where any of the codes is checked.
#' @export
#' @examples
#' records <- data.frame(race___1 = c(1, 0), race___2 = c(0, 0))
#' checkbox_any(records, "race", c(1, 2))
checkbox_any <- function(data, field, codes) {
  if (!rlang::is_string(field)) {
    cli::cli_abort("{.arg field} must be a single field name.")
  }
  if (length(codes) == 0) {
    cli::cli_abort("{.arg codes} must hold at least one choice code.")
  }
  columns <- paste0(field, "___", codes)
  missing <- setdiff(columns, names(data))
  if (length(missing) > 0) {
    cli::cli_abort("{.arg data} has no {cli::qty(length(missing))}column{?s} {.field {missing}}.")
  }

  checked <- purrr::map(columns, \(column) is_checked(data[[column]]))
  purrr::reduce(checked, `|`, .init = logical(nrow(data)))
}

extreme_date <- function(dates, pick) {
  dates <- parse_redcap_date(dates)
  dates <- dates[!is.na(dates)]
  if (length(dates) == 0) {
    return(as.Date(NA_character_))
  }
  pick(dates)
}

is_checked <- function(value) {
  !is.na(value) & as.character(value) %in% c("1", "Checked", "TRUE")
}
