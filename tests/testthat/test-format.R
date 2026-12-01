checked <- intToUtf8(0x2612L)
unchecked <- intToUtf8(0x2610L)

test_that("format_value formats each type", {
  withr::local_locale(c(LC_TIME = "C"))
  no_zone <- as.POSIXct("2026-06-08 10:30:00", tz = "UTC")
  attr(no_zone, "tzone") <- NULL
  cases <- list(
    list(label = "Date", input = as.Date("2026-06-08"), expected = "08 Jun 2026"),
    list(
      label = "POSIXct",
      input = as.POSIXct("2026-06-08 10:30:00", tz = "UTC"),
      expected = "08 Jun 2026"
    ),
    list(
      label = "POSIXct late evening in its own time zone",
      input = as.POSIXct("2026-06-08 23:30:00", tz = "America/New_York"),
      expected = "08 Jun 2026"
    ),
    list(
      label = "POSIXct without a time zone",
      input = no_zone,
      expected = format(as.Date(no_zone, tz = ""), "%d %b %Y")
    ),
    list(
      label = "POSIXlt",
      input = as.POSIXlt("2026-06-08 23:30:00", tz = "America/New_York"),
      expected = "08 Jun 2026"
    ),
    list(label = "TRUE", input = TRUE, expected = checked),
    list(label = "FALSE", input = FALSE, expected = unchecked),
    list(label = "whole number", input = 3, expected = "3"),
    list(label = "large whole number", input = 1e15, expected = "1000000000000000"),
    list(label = "negative zero", input = -0, expected = "0"),
    list(label = "negative whole number", input = -4, expected = "-4"),
    list(label = "integer", input = 7L, expected = "7"),
    list(label = "fraction", input = 2.5, expected = "2.5"),
    list(label = "NaN", input = NaN, expected = ""),
    list(label = "character", input = "text", expected = "text"),
    list(label = "factor", input = factor("level a"), expected = "level a"),
    list(label = "NA logical", input = NA, expected = ""),
    list(label = "NA character", input = NA_character_, expected = ""),
    list(label = "NA real", input = NA_real_, expected = ""),
    list(label = "NA Date", input = as.Date(NA), expected = ""),
    list(label = "NULL", input = NULL, expected = character(0)),
    list(label = "empty character", input = character(0), expected = character(0))
  )

  for (case in cases) {
    expect_identical(format_value(case$input), case$expected, info = case$label)
  }
})

test_that("format_value keeps the length of vectors with missing values", {
  withr::local_locale(c(LC_TIME = "C"))
  cases <- list(
    list(input = c(1, NA, 2.25), expected = c("1", "", "2.25")),
    list(input = c(TRUE, NA, FALSE), expected = c(checked, "", unchecked)),
    list(input = as.Date(c("2026-01-02", NA)), expected = c("02 Jan 2026", "")),
    list(input = c(a = 1, b = 2), expected = c("1", "2"))
  )

  for (case in cases) {
    expect_identical(format_value(case$input), case$expected)
  }
})

test_that("format_value honours date_format", {
  cases <- list(
    list(input = as.Date("2026-06-08"), date_format = "%Y-%m-%d", expected = "2026-06-08"),
    list(
      input = as.POSIXct("2026-06-08", tz = "UTC"),
      date_format = "%Y-%m-%d",
      expected = "2026-06-08"
    ),
    list(input = as.Date("2026-06-08"), date_format = "%m/%d/%Y", expected = "06/08/2026")
  )

  for (case in cases) {
    expect_identical(
      format_value(case$input, date_format = case$date_format),
      case$expected,
      info = case$date_format
    )
  }
})
