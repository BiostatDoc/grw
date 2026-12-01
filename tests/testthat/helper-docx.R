make_test_docx <- function(paragraphs = character(0), bold = character(0)) {
  doc <- officer::read_docx()
  for (text in paragraphs) {
    doc <- officer::body_add_par(doc, text)
  }
  for (text in bold) {
    run <- officer::ftext(text, officer::fp_text(bold = TRUE))
    doc <- officer::body_add_fpar(doc, officer::fpar(run))
  }
  doc
}

make_test_table_docx <- function(header, row) {
  table <- as.data.frame(as.list(row), stringsAsFactors = FALSE)
  names(table) <- header
  officer::body_add_table(officer::read_docx(), table)
}

split_runs <- function(doc, text, pieces) {
  body <- officer::docx_body_xml(doc)
  run <- xml2::xml_find_first(body, sprintf(".//w:r[w:t[contains(., '%s')]]", text))
  run_text <- xml2::xml_text(xml2::xml_find_first(run, "w:t"))
  start <- regexpr(text, run_text, fixed = TRUE)
  before <- substr(run_text, 1, start - 1)
  after <- substr(run_text, start + nchar(text), nchar(run_text))
  parts <- c(before, pieces, after)
  parts <- parts[nzchar(parts)]

  for (part in rev(parts)) {
    copy <- xml2::xml_add_sibling(run, run, .where = "after", .copy = TRUE)
    t_node <- xml2::xml_find_first(copy, "w:t")
    xml2::xml_text(t_node) <- part
    xml2::xml_set_attr(t_node, "xml:space", "preserve")
  }
  xml2::xml_remove(run)
  invisible(doc)
}

paragraph_runs <- function(doc, contains) {
  body <- officer::docx_body_xml(doc)
  paragraph <- xml2::xml_find_first(body, sprintf(".//w:p[contains(., '%s')]", contains))
  vapply(
    xml2::xml_find_all(paragraph, "w:r"),
    \(run) paste(xml2::xml_text(xml2::xml_find_all(run, "w:t")), collapse = ""),
    character(1)
  )
}

replace_paragraph_runs <- function(doc, contains, runs_xml) {
  body <- officer::docx_body_xml(doc)
  paragraph <- xml2::xml_find_first(body, sprintf(".//w:p[contains(., '%s')]", contains))
  xml2::xml_remove(xml2::xml_find_all(paragraph, "w:r"))
  w <- "http://schemas.openxmlformats.org/wordprocessingml/2006/main"
  fragment <- xml2::read_xml(sprintf('<root xmlns:w="%s">%s</root>', w, runs_xml))
  for (child in xml2::xml_children(fragment)) {
    xml2::xml_add_child(paragraph, child)
  }
  invisible(doc)
}

table_rows <- function(doc) {
  body <- officer::docx_body_xml(doc)
  rows <- xml2::xml_find_all(body, ".//w:tr")
  lapply(rows, \(row) {
    cells <- xml2::xml_find_all(row, "w:tc")
    vapply(
      cells,
      \(cell) paste(xml2::xml_text(xml2::xml_find_all(cell, ".//w:t")), collapse = ""),
      character(1)
    )
  })
}

add_cell_formatting <- function(row) {
  w <- "http://schemas.openxmlformats.org/wordprocessingml/2006/main"
  for (cell in xml2::xml_find_all(row, "w:tc")) {
    xml2::xml_remove(xml2::xml_find_all(cell, "w:tcPr"))
    shading <- xml2::read_xml(sprintf('<w:tcPr xmlns:w="%s"><w:shd w:fill="DDDDDD"/></w:tcPr>', w))
    xml2::xml_add_child(cell, shading, .where = 0)
    for (run in xml2::xml_find_all(cell, ".//w:r")) {
      xml2::xml_remove(xml2::xml_find_all(run, "w:rPr"))
      bold <- xml2::read_xml(sprintf('<w:rPr xmlns:w="%s"><w:b/></w:rPr>', w))
      xml2::xml_add_child(run, bold, .where = 0)
    }
  }
  invisible(row)
}
