#' Reporting period for a calendar month
#'
#' @param year A single whole number, such as `2026`.
#' @param month A single whole number from 1 to 12.
#'
#' @return A list of class `grw_period` with `start` and `end` (the first and last
#'   day of the month, as `Date`), `label` (such as `"June 2026"`) and `id`
#'   (such as `"2026-06"`).
#' @export
#' @examples
#' report_period(2026, 6)
report_period <- function(year, month) {
  check_whole_number(year, min = 1, max = 9999)
  check_whole_number(month, min = 1, max = 12)

  start <- as.Date(sprintf("%04d-%02d-01", as.integer(year), as.integer(month)))
  next_start <- seq(start, by = "month", length.out = 2)[[2]]

  structure(
    list(
      start = start,
      end = next_start - 1,
      label = paste(month.name[[month]], year),
      id = sprintf("%04d-%02d", as.integer(year), as.integer(month))
    ),
    class = "grw_period"
  )
}

#' Reporting period for the month before
#'
#' @param period A `grw_period` from [report_period()].
#'
#' @return The `grw_period` for the previous calendar month.
#' @export
#' @examples
#' previous_period(report_period(2026, 1))
previous_period <- function(period) {
  if (!inherits(period, "grw_period")) {
    cli::cli_abort("{.arg period} must be a {.cls grw_period} from {.fn report_period}.")
  }

  last_month_end <- period$start - 1
  report_period(
    as.integer(format(last_month_end, "%Y")),
    as.integer(format(last_month_end, "%m"))
  )
}
