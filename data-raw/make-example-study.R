study_dir <- file.path("inst", "example-study")
dir.create(study_dir, recursive = TRUE, showWarnings = FALSE)

write_template <- function(path) {
  doc <- officer::read_docx()
  doc <- officer::body_add_par(doc, "Example Monthly Report", style = "heading 1")
  doc <- officer::body_add_par(doc, "Study: {{STUDY_NAME}}")
  doc <- officer::body_add_par(doc, "Reporting period: {{PERIOD_LABEL}}")
  doc <- officer::body_add_par(doc, "Amendment in progress: {{AMEND_YES}} Yes {{AMEND_NO}} No")
  doc <- officer::body_add_par(doc, "Principal investigators: {{PI_NAMES}}")

  doc <- officer::body_add_par(doc, "Enrollment", style = "heading 2")
  enrollment <- data.frame(
    Metric = c("Enrolled to date", "Enrolled this month", "First enrolled"),
    Value = c("{{ENROLLED_CUM}}", "{{ENROLLED_MONTH}}", "{{FIRST_ENROLLED}}")
  )
  doc <- officer::body_add_table(doc, enrollment)

  doc <- officer::body_add_par(doc, "Adverse events", style = "heading 2")
  adverse_events <- data.frame(
    Site = "{{AE.site}}",
    Participant = "{{AE.participant}}",
    Event = "{{AE.event}}",
    Onset = "{{AE.onset}}"
  )
  doc <- officer::body_add_table(doc, adverse_events)

  doc <- officer::body_add_par(doc, "Amendments", style = "heading 2")
  amendments <- data.frame(Version = "{{AMEND.version}}", Approved = "{{AMEND.approved}}")
  doc <- officer::body_add_table(doc, amendments)

  print(doc, target = path)
}

write_cells <- function(wb, sheet, rows) {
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

write_workbook <- function(path) {
  wb <- openxlsx::createWorkbook(creator = "grw")
  write_cells(wb, "values", list(
    list("key", "value", "color"),
    list("STUDY_NAME", "Example Trial", NULL),
    list("PI_NAMES", "Ann Example, PhD\\nBen Sample, MD", NULL),
    list("AMEND_YES", TRUE, "never"),
    list("AMEND_NO", FALSE, "never"),
    list("date_format", "%d %b %Y", NULL)
  ))

  openxlsx::addWorksheet(wb, "AMEND")
  openxlsx::writeData(wb, "AMEND", data.frame(
    .key = c("v1", "v2"),
    version = c("Version 1.0", "Version 2.0"),
    approved = as.Date(c("2025-10-01", "2026-03-20")),
    check.names = FALSE
  ))

  openxlsx::addWorksheet(wb, "_notes")
  openxlsx::writeData(wb, "_notes", data.frame(note = "Made-up example study for grw."))

  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
}

write_redcap <- function(path) {
  records <- data.frame(
    record_id = sprintf("EX-%03d", 1:8),
    site = rep(c("USC", "MUSC"), 4),
    enroll_date = c(
      "2026-01-15", "2026-02-03", "2026-03-12", "2026-04-08",
      "2026-05-21", "2026-06-04", "2026-06-18", ""
    ),
    ae_event = c("", "Headache", "", "", "Mild skin redness", "", "", ""),
    ae_onset = c("", "2026-06-10", "", "", "2026-05-24", "", "", "")
  )
  utils::write.csv(records, path, row.names = FALSE, na = "")
}

write_template(file.path(study_dir, "template.docx"))
write_workbook(file.path(study_dir, "study.xlsx"))
write_redcap(file.path(study_dir, "redcap-2026-06.csv"))
