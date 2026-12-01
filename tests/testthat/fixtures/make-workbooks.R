fixture_dir <- file.path("tests", "testthat", "fixtures")

write_sheet_cells <- function(wb, sheet, rows) {
  openxlsx::addWorksheet(wb, sheet)
  for (i in seq_along(rows)) {
    for (j in seq_along(rows[[i]])) {
      value <- rows[[i]][[j]]
      if (!is.null(value)) {
        openxlsx::writeData(wb, sheet, value, startRow = i, startCol = j, colNames = FALSE)
      }
    }
  }
}

write_workbook <- function(name, sheets) {
  wb <- openxlsx::createWorkbook()
  for (sheet in names(sheets)) {
    content <- sheets[[sheet]]
    if (is.data.frame(content)) {
      openxlsx::addWorksheet(wb, sheet)
      openxlsx::writeData(wb, sheet, content)
    } else {
      write_sheet_cells(wb, sheet, content)
    }
  }
  openxlsx::saveWorkbook(wb, file.path(fixture_dir, name), overwrite = TRUE)
}

values_rows <- list(
  list("key", "value", "color"),
  list("STUDY_NAME", "Example Trial", NULL),
  list("START_DATE", as.Date("2026-06-08"), NULL),
  list("LATE_TIME", as.POSIXct("2026-06-08 23:30:00", tz = "UTC"), NULL),
  list("TARGET", 130, NULL),
  list("RATE", 2.5, NULL),
  list("PI_NAMES", "Ann Example, PhD\\nBen Sample, MD", NULL),
  list("AMEND_YES", TRUE, "never"),
  list("AMEND_NO", FALSE, "never"),
  list("TREND_TEXT", NULL, "always")
)

amend_table <- data.frame(
  .key = c("v1", "v2"),
  version = c("Version 1.0", "Version 2.0\\nCurrent"),
  approved = as.Date(c("2025-10-01", "2026-03-20")),
  check.names = FALSE
)

numbered_table <- data.frame(
  .key = c(1, 2),
  site = c("North", "South"),
  check.names = FALSE
)

ae_body_system <- data.frame(
  ae_key = "EX-001-1",
  body_system = "Neurological Disorders",
  preferred_term = "Headache"
)

notes <- data.frame(note = "Made-up data for tests.")

write_workbook("workbook-valid.xlsx", list(
  values = values_rows,
  AMEND = amend_table,
  SITES = numbered_table,
  ae_body_system = ae_body_system,
  `_notes` = notes
))

write_workbook("workbook-minimal.xlsx", list(
  values = list(list("key", "value"), list("STUDY_NAME", "Example Trial"))
))

write_workbook("workbook-bad-no-values.xlsx", list(AMEND = amend_table))

write_workbook("workbook-bad-blank-key.xlsx", list(
  values = list(
    list("key", "value"),
    list("STUDY_NAME", "Example"),
    list(NULL, "orphan"),
    list("   ", "spaces only")
  )
))

write_workbook("workbook-bad-duplicate-key.xlsx", list(
  values = list(list("key", "value"), list("STUDY_NAME", "A"), list("STUDY_NAME ", "B"))
))

write_workbook("workbook-bad-color.xlsx", list(
  values = list(list("key", "value", "color"), list("STUDY_NAME", "A", "red"))
))

write_workbook("workbook-bad-table-no-key.xlsx", list(
  values = list(list("key", "value"), list("STUDY_NAME", "A")),
  AMEND = amend_table[, c("version", "approved")]
))

write_workbook("workbook-bad-table-duplicate-key.xlsx", list(
  values = list(list("key", "value"), list("STUDY_NAME", "A")),
  AMEND = transform(amend_table, .key = c("v1", "v1"))
))

write_workbook("workbook-bad-table-blank-key.xlsx", list(
  values = list(list("key", "value"), list("STUDY_NAME", "A")),
  AMEND = transform(amend_table, .key = c("v1", NA))
))

write_workbook("workbook-bad-ae-columns.xlsx", list(
  values = list(list("key", "value"), list("STUDY_NAME", "A")),
  ae_body_system = data.frame(ae_key = "EX-001-1", system = "Neurological Disorders")
))

write_workbook("workbook-headers-only.xlsx", list(
  values = list(list("key", "value", "color")),
  ae_body_system = ae_body_system[0, ]
))

write_workbook("workbook-bad-values-columns.xlsx", list(
  values = list(list("name", "value"), list("STUDY_NAME", "A"))
))
