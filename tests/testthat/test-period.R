test_that("report_period returns start, end, label and id", {
  period <- report_period(2026, 6)

  expect_s3_class(period, "grw_period")
  expect_identical(period$start, as.Date("2026-06-01"))
  expect_identical(period$end, as.Date("2026-06-30"))
  expect_identical(period$label, "June 2026")
  expect_identical(period$id, "2026-06")
})

test_that("report_period handles February in a leap year", {
  cases <- list(
    list(year = 2028, month = 2, end = "2028-02-29", id = "2028-02"),
    list(year = 2027, month = 2, end = "2027-02-28", id = "2027-02"),
    list(year = 2026, month = 12, end = "2026-12-31", id = "2026-12"),
    list(year = 2026, month = 1, end = "2026-01-31", id = "2026-01")
  )

  for (case in cases) {
    period <- report_period(case$year, case$month)
    expect_identical(period$end, as.Date(case$end), info = case$id)
    expect_identical(period$id, case$id, info = case$id)
  }
})

test_that("report_period rejects invalid input", {
  cases <- list(
    list(year = 2026, month = 0, message = "between 1 and 12, not 0"),
    list(year = 2026, month = 13, message = "between 1 and 12, not 13"),
    list(year = 2026, month = 1.5, message = "month"),
    list(year = 2026, month = NA, message = "month"),
    list(year = 2026, month = c(1, 2), message = "month"),
    list(year = 2026, month = "6", message = "month"),
    list(year = 2026, month = Inf, message = "month"),
    list(year = NA, month = 6, message = "year"),
    list(year = 2026.5, month = 6, message = "year"),
    list(year = c(2026, 2027), month = 6, message = "year"),
    list(year = Inf, month = 6, message = "year"),
    list(year = -5, month = 6, message = "between 1 and 9999"),
    list(year = 1e10, month = 6, message = "between 1 and 9999")
  )

  for (case in cases) {
    expect_error(
      report_period(case$year, case$month),
      regexp = case$message,
      class = "rlang_error",
      info = paste(deparse(case[c("year", "month")]), collapse = "")
    )
  }
})

test_that("previous_period crosses the year boundary", {
  cases <- list(
    list(from = c(2026, 1), to = c(2025, 12)),
    list(from = c(2026, 6), to = c(2026, 5)),
    list(from = c(2028, 3), to = c(2028, 2))
  )

  for (case in cases) {
    expect_identical(
      previous_period(report_period(case$from[[1]], case$from[[2]])),
      report_period(case$to[[1]], case$to[[2]])
    )
  }
})

test_that("previous_period rejects a non-period", {
  expect_error(
    previous_period(list(start = Sys.Date())),
    regexp = "grw_period",
    class = "rlang_error"
  )
})
