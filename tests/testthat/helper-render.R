render_quietly <- function(study_dir, month, ...) {
  suppressMessages(grw_render(study_dir, 2026, month, redcap_data = example_redcap(), ...))
}

report_texts <- function(path) {
  summary <- officer::docx_summary(officer::read_docx(path))
  summary$text[!is.na(summary$text) & nzchar(summary$text)]
}

red_texts <- function(path) {
  body <- officer::docx_body_xml(officer::read_docx(path))
  runs <- xml2::xml_find_all(body, ".//w:r[w:rPr/w:color[@w:val='FF0000']]")
  vapply(
    runs,
    \(run) paste(xml2::xml_text(xml2::xml_find_all(run, "w:t")), collapse = "\n"),
    character(1)
  )
}

table_body_rows <- function(path, header) {
  body <- officer::docx_body_xml(officer::read_docx(path))
  table <- xml2::xml_find_first(body, sprintf(".//w:tbl[.//w:t[. = '%s']]", header))
  rows <- xml2::xml_find_all(table, "w:tr")[-1]
  lapply(rows, \(row) {
    cells <- xml2::xml_find_all(row, "w:tc")
    vapply(
      cells,
      \(cell) paste(xml2::xml_text(xml2::xml_find_all(cell, ".//w:t")), collapse = ""),
      character(1)
    )
  })
}

add_template_paragraph <- function(study_dir, text) {
  path <- file.path(study_dir, "template.docx")
  doc <- officer::body_add_par(officer::read_docx(path), text)
  print(doc, target = path)
  invisible(path)
}

add_workbook_values <- function(study_dir, rows) {
  path <- file.path(study_dir, "study.xlsx")
  wb <- openxlsx::loadWorkbook(path)
  first_row <- nrow(openxlsx::read.xlsx(wb, sheet = "values")) + 2
  for (i in seq_along(rows)) {
    for (j in seq_along(rows[[i]])) {
      value <- rows[[i]][[j]]
      if (!is.null(value)) {
        openxlsx::writeData(
          wb,
          "values",
          value,
          startRow = first_row + i - 1,
          startCol = j,
          colNames = FALSE
        )
      }
    }
  }
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}

replace_metrics_line <- function(study_dir, old, new) {
  path <- file.path(study_dir, "metrics.R")
  text <- paste(readLines(path), collapse = "\n")
  writeLines(sub(old, new, text, fixed = TRUE), path)
  invisible(path)
}

set_workbook_value <- function(study_dir, key, value) {
  path <- file.path(study_dir, "study.xlsx")
  wb <- openxlsx::loadWorkbook(path)
  keys <- openxlsx::read.xlsx(wb, sheet = "values")$key
  openxlsx::writeData(wb, "values", value, startRow = which(keys == key) + 1, startCol = 2)
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}
