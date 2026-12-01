#' Format values as report text
#'
#' Turns values of any common type into the text written into the report.
#' Dates use `date_format`, `TRUE` and `FALSE` become checked and unchecked boxes,
#' whole numbers print without decimals, and missing values become empty text.
#'
#' @param x A vector of values, or `NULL`.
#' @param date_format A [strftime()] format for dates.
#'
#' @return A character vector the same length as `x`.
#' @export
#' @examples
#' format_value(as.Date("2026-06-08"))
#' format_value(c(TRUE, FALSE))
#' format_value(3)
format_value <- function(x, date_format = "%d %b %Y") {
  if (is.null(x)) {
    return(character(0))
  }

  text <- if (inherits(x, "POSIXt")) {
    format(as.Date(x, tz = time_zone(x)), date_format)
  } else if (inherits(x, "Date")) {
    format(x, date_format)
  } else if (is.logical(x)) {
    ifelse(x, intToUtf8(0x2612L), intToUtf8(0x2610L))
  } else if (is.numeric(x)) {
    format_number(x)
  } else {
    as.character(x)
  }

  text[is.na(x)] <- ""
  unname(text)
}

time_zone <- function(x) {
  tz <- attr(x, "tzone")[1]
  if (is.null(tz) || is.na(tz)) "" else tz
}

format_number <- function(x) {
  whole <- !is.na(x) & is.finite(x) & x == round(x)
  text <- as.character(x)
  text[whole] <- sprintf("%.0f", x[whole] + 0)
  text
}
