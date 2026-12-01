fixture <- function(name) test_path("fixtures", name)

test_that("read_study_workbook reads values with their types", {
  workbook <- read_study_workbook(fixture("workbook-valid.xlsx"))
  values <- workbook$values

  expect_named(
    values,
    c(
      "STUDY_NAME", "START_DATE", "LATE_TIME", "TARGET", "RATE", "PI_NAMES",
      "AMEND_YES", "AMEND_NO", "TREND_TEXT"
    )
  )
  cases <- list(
    list(key = "STUDY_NAME", expected = "Example Trial"),
    list(key = "START_DATE", expected = as.Date("2026-06-08")),
    list(key = "LATE_TIME", expected = as.Date("2026-06-08")),
    list(key = "TARGET", expected = 130),
    list(key = "RATE", expected = "2.5"),
    list(key = "PI_NAMES", expected = "Ann Example, PhD\nBen Sample, MD"),
    list(key = "AMEND_YES", expected = TRUE),
    list(key = "AMEND_NO", expected = FALSE),
    list(key = "TREND_TEXT", expected = NA)
  )

  for (case in cases) {
    expect_identical(values[[case$key]], case$expected, info = case$key)
  }
})

test_that("read_study_workbook reads colors", {
  workbook <- read_study_workbook(fixture("workbook-valid.xlsx"))

  expect_identical(
    workbook$colors,
    c(AMEND_YES = "never", AMEND_NO = "never", TREND_TEXT = "always")
  )
})

test_that("read_study_workbook returns no colors when the column is missing", {
  workbook <- read_study_workbook(fixture("workbook-minimal.xlsx"))

  expect_identical(workbook$colors, purrr::set_names(character(0), character(0)))
})

test_that("read_study_workbook reads repeating tables and ignores underscore sheets", {
  workbook <- read_study_workbook(fixture("workbook-valid.xlsx"))
  tables <- workbook$tables

  expect_named(tables, c("AMEND", "SITES"))
  expect_s3_class(tables$AMEND, "tbl_df")
  expect_identical(tables$AMEND$.key, c("v1", "v2"))
  expect_identical(tables$AMEND$version, c("Version 1.0", "Version 2.0\nCurrent"))
  expect_identical(tables$AMEND$approved, as.Date(c("2025-10-01", "2026-03-20")))
  expect_identical(tables$SITES$.key, c("1", "2"))
})

test_that("read_study_workbook reads ae_body_system", {
  workbook <- read_study_workbook(fixture("workbook-valid.xlsx"))

  expect_identical(
    workbook$ae_body_system,
    tibble::tibble(
      ae_key = "EX-001-1",
      body_system = "Neurological Disorders",
      preferred_term = "Headache"
    )
  )
})

test_that("read_study_workbook returns an empty ae_body_system when the sheet is missing", {
  workbook <- read_study_workbook(fixture("workbook-minimal.xlsx"))

  expect_identical(
    workbook$ae_body_system,
    tibble::tibble(
      ae_key = character(0),
      body_system = character(0),
      preferred_term = character(0)
    )
  )
  expect_identical(workbook$tables, purrr::set_names(list(), character(0)))
})

test_that("read_study_workbook rejects invalid workbooks", {
  cases <- list(
    list(file = "workbook-bad-no-values.xlsx", message = "values"),
    list(file = "workbook-bad-values-columns.xlsx", message = "values.*key"),
    list(file = "workbook-bad-blank-key.xlsx", message = "values.*rows 3 and 4"),
    list(file = "workbook-bad-duplicate-key.xlsx", message = "values.*STUDY_NAME"),
    list(file = "workbook-bad-color.xlsx", message = "values.*STUDY_NAME"),
    list(file = "workbook-bad-table-no-key.xlsx", message = "AMEND.*\\.key"),
    list(file = "workbook-bad-table-duplicate-key.xlsx", message = "AMEND.*v1"),
    list(file = "workbook-bad-table-blank-key.xlsx", message = "AMEND.*row 3"),
    list(file = "workbook-bad-ae-columns.xlsx", message = "ae_body_system.*preferred_term")
  )

  for (case in cases) {
    expect_error(
      read_study_workbook(fixture(case$file)),
      regexp = case$message,
      class = "rlang_error",
      info = case$file
    )
    condition <- rlang::catch_cnd(read_study_workbook(fixture(case$file)))
    expect_identical(
      rlang::call_name(condition$call),
      "read_study_workbook",
      info = case$file
    )
  }
})

test_that("read_study_workbook errors when the file does not exist", {
  expect_error(
    read_study_workbook(fixture("no-such-workbook.xlsx")),
    regexp = "no-such-workbook\\.xlsx",
    class = "rlang_error"
  )
})

test_that("read_study_workbook reads sheets that hold only a header row", {
  workbook <- read_study_workbook(fixture("workbook-headers-only.xlsx"))

  expect_identical(workbook$values, purrr::set_names(list(), character(0)))
  expect_identical(workbook$colors, purrr::set_names(character(0), character(0)))
  expect_identical(nrow(workbook$ae_body_system), 0L)
  expect_named(workbook$ae_body_system, c("ae_key", "body_system", "preferred_term"))
})
