june <- report_period(2026, 6)

test_that("parse_redcap_date parses each input type", {
  cases <- list(
    list(label = "ISO text", input = "2026-06-08", expected = as.Date("2026-06-08")),
    list(
      label = "date-time text",
      input = "2026-06-08 14:30",
      expected = as.Date("2026-06-08")
    ),
    list(
      label = "date-time text with seconds",
      input = "2026-06-08 23:59:59",
      expected = as.Date("2026-06-08")
    ),
    list(label = "Date", input = as.Date("2026-06-08"), expected = as.Date("2026-06-08")),
    list(
      label = "POSIXct late in its own zone",
      input = as.POSIXct("2026-06-08 23:30", tz = "America/New_York"),
      expected = as.Date("2026-06-08")
    ),
    list(label = "blank", input = "", expected = as.Date(NA)),
    list(label = "spaces", input = "  ", expected = as.Date(NA)),
    list(label = "padded", input = " 2026-06-08 ", expected = as.Date("2026-06-08")),
    list(
      label = "POSIXct without a time zone",
      input = structure(1780920000, class = c("POSIXct", "POSIXt")),
      expected = as.Date(structure(1780920000, class = c("POSIXct", "POSIXt")), tz = "")
    ),
    list(label = "NA", input = NA, expected = as.Date(NA)),
    list(label = "NA character", input = NA_character_, expected = as.Date(NA)),
    list(label = "empty", input = character(0), expected = as.Date(character(0))),
    list(
      label = "vector with blanks",
      input = c("2026-01-31", "", NA),
      expected = as.Date(c("2026-01-31", NA, NA))
    )
  )

  for (case in cases) {
    expect_identical(parse_redcap_date(case$input), case$expected, info = case$label)
  }
})

test_that("parse_redcap_date warns once on unparseable values", {
  cases <- list(
    list(input = c("06/08/2026", "2026-06-08", "soon"), expected_na = c(TRUE, FALSE, TRUE)),
    list(input = "2026-02-30", expected_na = TRUE),
    list(input = "2026-6-8x", expected_na = TRUE),
    list(input = "2026-06-08 25:99", expected_na = TRUE),
    list(input = "2026-06-08T14:30", expected_na = TRUE)
  )

  for (case in cases) {
    warnings <- list()
    result <- withCallingHandlers(
      parse_redcap_date(case$input),
      warning = function(w) {
        warnings[[length(warnings) + 1]] <<- w
        invokeRestart("muffleWarning")
      }
    )

    label <- paste(case$input, collapse = ", ")
    expect_length(warnings, 1)
    expect_s3_class(warnings[[1]], "rlang_warning")
    expect_match(conditionMessage(warnings[[1]]), paste(sum(case$expected_na), "value"))
    expect_identical(is.na(result), case$expected_na, info = label)
  }
})

test_that("parse_redcap_date names positions, not values, in its warning", {
  expect_warning(
    parse_redcap_date(c("2026-06-08", "Jane Example", "also bad")),
    regexp = "position 2",
    class = "rlang_warning"
  )
  warning_text <- tryCatch(
    parse_redcap_date(c("2026-06-08", "Jane Example")),
    warning = conditionMessage
  )
  expect_false(grepl("Jane Example", warning_text, fixed = TRUE))
})

test_that("parse_redcap_date rejects numbers and factors", {
  for (input in list(46181, 46181L, factor("2026-06-08"))) {
    expect_error(parse_redcap_date(input), regexp = "x", class = "rlang_error")
  }
})

test_that("in_period applies cumulative and month windows", {
  dates <- c("2026-05-31", "2026-06-01", "2026-06-15", "2026-06-30", "2026-07-01", NA, "")
  cases <- list(
    list(window = "cumulative", expected = c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE)),
    list(window = "month", expected = c(FALSE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE))
  )

  for (case in cases) {
    expect_identical(in_period(dates, june, case$window), case$expected, info = case$window)
  }
})

test_that("in_period defaults to cumulative and checks its arguments", {
  expect_identical(in_period("2020-01-01", june), TRUE)
  expect_error(in_period("2026-06-01", june, "year"), class = "rlang_error")
  expect_error(
    in_period("2026-06-01", list(start = Sys.Date())),
    regexp = "grw_period",
    class = "rlang_error"
  )
})

test_that("count_in_period counts rows in the window", {
  data <- tibble::tibble(
    enrolled = c("2026-05-02", "2026-06-03", "2026-06-30", "2026-07-01", ""),
    site = c("A", "A", "B", "B", "A")
  )
  cases <- list(
    list(window = "cumulative", expected = 3L),
    list(window = "month", expected = 2L)
  )

  for (case in cases) {
    expect_identical(count_in_period(data, enrolled, june, case$window), case$expected)
  }

  column <- "enrolled"
  expect_identical(count_in_period(data, .data[[column]], june, "month"), 2L)
  expect_identical(count_in_period(data[0, ], enrolled, june), 0L)
})

test_that("count_in_period errors on a column that is not in data", {
  data <- tibble::tibble(enrolled = c("2026-06-03", "2026-06-04"))
  enroled <- c("2026-06-01", "2026-06-02")

  expect_error(
    count_in_period(data, enroled, june),
    regexp = "enroled",
    class = "rlang_error"
  )
  expect_error(
    count_in_period(data, "2026-06-01", june),
    regexp = "one date per row",
    class = "rlang_error"
  )
})

test_that("first_date and last_date ignore NA and handle all-NA input", {
  cases <- list(
    list(
      input = c("2026-06-03", NA, "2026-01-15", ""),
      first = as.Date("2026-01-15"),
      last = as.Date("2026-06-03")
    ),
    list(input = c(NA, ""), first = as.Date(NA), last = as.Date(NA)),
    list(input = character(0), first = as.Date(NA), last = as.Date(NA)),
    list(input = as.Date("2026-02-01"), first = as.Date("2026-02-01"), last = as.Date("2026-02-01"))
  )

  for (case in cases) {
    expect_no_warning(first <- first_date(case$input))
    expect_no_warning(last <- last_date(case$input))
    expect_identical(first, case$first)
    expect_identical(last, case$last)
  }
})

test_that("checkbox_any combines codes and errors on missing columns", {
  data <- tibble::tibble(
    race___1 = c(1, 0, 0, NA),
    race___2 = c(0, 1, 0, 0),
    race___98 = c("0", "0", "1", "0"),
    race___4 = c(TRUE, FALSE, FALSE, NA),
    race___5 = c("Unchecked", "Checked", "Unchecked", "Unchecked")
  )
  cases <- list(
    list(codes = 1, expected = c(TRUE, FALSE, FALSE, FALSE)),
    list(codes = c(1, 2), expected = c(TRUE, TRUE, FALSE, FALSE)),
    list(codes = "98", expected = c(FALSE, FALSE, TRUE, FALSE)),
    list(codes = c(2, 98), expected = c(FALSE, TRUE, TRUE, FALSE)),
    list(codes = 4, expected = c(TRUE, FALSE, FALSE, FALSE)),
    list(codes = 5, expected = c(FALSE, TRUE, FALSE, FALSE))
  )

  for (case in cases) {
    expect_identical(
      checkbox_any(data, "race", case$codes),
      case$expected,
      info = paste(case$codes, collapse = ",")
    )
  }

  expect_identical(checkbox_any(data[0, ], "race", 1), logical(0))
})

test_that("checkbox_any rejects bad arguments", {
  data <- tibble::tibble(race___1 = c(1, 0))
  cases <- list(
    list(field = "race", codes = c(1, 3), message = "column .*race___3"),
    list(field = "race", codes = c(3, 7), message = "columns .*race___3.*race___7"),
    list(field = "race", codes = character(0), message = "codes"),
    list(field = c("race", "sex"), codes = 1, message = "field")
  )

  for (case in cases) {
    expect_error(
      checkbox_any(data, case$field, case$codes),
      regexp = case$message,
      class = "rlang_error",
      info = case$message
    )
  }
})
