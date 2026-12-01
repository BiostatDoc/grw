test_that("example study workbook reads without error", {
  workbook <- read_study_workbook(example_file("study.xlsx"))

  expect_identical(workbook$values$STUDY_NAME, "Example Trial")
  expect_identical(workbook$values$PI_NAMES, "Ann Example, PhD\nBen Sample, MD")
  expect_identical(workbook$values$AMEND_YES, TRUE)
  expect_identical(workbook$values$AMEND_NO, FALSE)
  expect_identical(workbook$values$date_format, "%d %b %Y")
  expect_identical(workbook$colors, c(AMEND_YES = "never", AMEND_NO = "never"))
  expect_named(workbook$tables, "AMEND")
  expect_identical(workbook$tables$AMEND$.key, c("v1", "v2"))
  expect_identical(workbook$tables$AMEND$version, c("Version 1.0", "Version 2.0"))
  expect_identical(
    workbook$tables$AMEND$approved,
    as.Date(c("2025-10-01", "2026-03-20"))
  )
})

test_that("example study template has the expected tags", {
  tags <- find_tags(officer::read_docx(example_file("template.docx")))

  expect_identical(
    tags$tag,
    c(
      "STUDY_NAME", "PERIOD_LABEL", "AMEND_YES", "AMEND_NO", "PI_NAMES",
      "ENROLLED_CUM", "ENROLLED_MONTH", "FIRST_ENROLLED",
      "AE.site", "AE.participant", "AE.event", "AE.onset",
      "AMEND.version", "AMEND.approved"
    )
  )
})

test_that("example study files contain only made-up names", {
  redcap <- example_redcap()

  expect_identical(nrow(redcap), 8L)
  expect_true(all(grepl("^EX-[0-9]{3}$", redcap$record_id)))
  expect_setequal(unique(redcap$site), c("USC", "MUSC"))
})

test_that("example study metrics give the expected counts and tables", {
  cases <- list(
    list(
      month = 5,
      label = "May 2026",
      cumulative = 5L,
      this_month = 1L,
      ae_keys = "EX-005",
      ae_onsets = as.Date("2026-05-24")
    ),
    list(
      month = 6,
      label = "June 2026",
      cumulative = 7L,
      this_month = 2L,
      ae_keys = c("EX-002", "EX-005"),
      ae_onsets = as.Date(c("2026-06-10", "2026-05-24"))
    )
  )

  for (case in cases) {
    result <- example_metrics(example_redcap(), report_period(2026, case$month))
    ae <- result$tables$AE

    expect_identical(result$values$PERIOD_LABEL, case$label)
    expect_identical(result$values$ENROLLED_CUM, case$cumulative, info = case$label)
    expect_identical(result$values$ENROLLED_MONTH, case$this_month, info = case$label)
    expect_identical(result$values$FIRST_ENROLLED, as.Date("2026-01-15"))
    expect_named(ae, c(".key", "site", "participant", "event", "onset"))
    expect_identical(ae$.key, case$ae_keys, info = case$label)
    expect_identical(ae$participant, case$ae_keys)
    expect_identical(ae$onset, case$ae_onsets)
  }
})

test_that("example study metrics read text and missing values alike", {
  as_text <- readr::read_csv(
    example_file("redcap-2026-06.csv"),
    col_types = readr::cols(.default = readr::col_character()),
    na = character(),
    progress = FALSE
  )
  june <- report_period(2026, 6)

  from_text <- example_metrics(as_text, june)
  from_default <- example_metrics(example_redcap(), june)

  expect_identical(from_text$values, from_default$values)
  expect_identical(from_text$tables$AE$.key, from_default$tables$AE$.key)
  expect_identical(from_default$tables$AE$event, c("Headache", "Mild skin redness"))
  expect_identical(from_default$tables$AE$site, c("MUSC", "USC"))
})
