ae_table <- function(keys = c("ae-1", "ae-2", "ae-3")) {
  tibble::tibble(
    .key = keys,
    site = c("North", "South", "East")[seq_along(keys)],
    onset = as.Date(c("2026-06-01", "2026-06-15", "2026-05-02"))[seq_along(keys)]
  )
}

ae_doc <- function() {
  make_test_table_docx(c("Site", "Onset"), c("{{AE.site}}", "{{ AE.onset }}"))
}

test_that("expand_repeating_rows creates one row per data row in order", {
  doc <- ae_doc()

  expand_repeating_rows(officer::docx_body_xml(doc), list(AE = ae_table()))

  rows <- table_rows(doc)
  expect_length(rows, 4)
  expect_identical(rows[[1]], c("Site", "Onset"))
  expect_identical(
    vapply(rows[-1], `[[`, "", 1),
    c("{{AE[ae-1].site}}", "{{AE[ae-2].site}}", "{{AE[ae-3].site}}")
  )
})

test_that("expand_repeating_rows rewrites tags with the row key", {
  doc <- ae_doc()

  expand_repeating_rows(officer::docx_body_xml(doc), list(AE = ae_table("only")))

  expect_identical(table_rows(doc)[[2]], c("{{AE[only].site}}", "{{AE[only].onset}}"))
})

test_that("expand_repeating_rows leaves one blank row for an empty table", {
  doc <- ae_doc()

  values <- expand_repeating_rows(officer::docx_body_xml(doc), list(AE = ae_table()[0, ]))

  rows <- table_rows(doc)
  expect_length(rows, 2)
  expect_identical(rows[[2]], c("", ""))
  expect_identical(values, purrr::set_names(character(0), character(0)))
})

test_that("expand_repeating_rows keeps the header row and cell formatting", {
  for (n_rows in c(3, 0)) {
    doc <- ae_doc()
    body <- officer::docx_body_xml(doc)
    template <- xml2::xml_find_all(body, ".//w:tr")[[2]]
    add_cell_formatting(template)
    template_cell_properties <- as.character(xml2::xml_find_all(template, "w:tc/w:tcPr"))
    template_run_properties <- as.character(xml2::xml_find_all(template, ".//w:rPr"))
    header_before <- as.character(xml2::xml_find_all(body, ".//w:tr")[[1]])

    expand_repeating_rows(body, list(AE = ae_table()[seq_len(n_rows), ]))

    rows <- xml2::xml_find_all(body, ".//w:tr")
    expect_length(rows, max(n_rows, 1) + 1)
    expect_identical(as.character(rows[[1]]), header_before)
    for (row in rows[-1]) {
      cell_properties <- as.character(xml2::xml_find_all(row, "w:tc/w:tcPr"))
      expect_identical(cell_properties, template_cell_properties, info = n_rows)
      expect_identical(as.character(xml2::xml_find_all(row, ".//w:rPr")), template_run_properties)
    }
    expect_length(template_cell_properties, 2)
    expect_length(template_run_properties, 2)
  }
})

test_that("expand_repeating_rows errors on a missing table, column, mixed tables or bad key", {
  cases <- list(
    list(
      label = "missing table",
      header = c("Site", "Onset"),
      row = c("{{AE.site}}", "{{AE.onset}}"),
      tables = list(OTHER = ae_table()),
      message = "AE"
    ),
    list(
      label = "missing column",
      header = c("Site", "Grade"),
      row = c("{{AE.site}}", "{{AE.grade}}"),
      tables = list(AE = ae_table()),
      message = "AE.*grade"
    ),
    list(
      label = "mixed tables",
      header = c("Site", "Version"),
      row = c("{{AE.site}}", "{{AMEND.version}}"),
      tables = list(AE = ae_table(), AMEND = tibble::tibble(.key = "v1", version = "1.0")),
      message = "AE[.]site.*AMEND[.]version"
    ),
    list(
      label = "key with a bracket",
      header = c("Site", "Onset"),
      row = c("{{AE.site}}", "{{AE.onset}}"),
      tables = list(AE = ae_table(c("ok", "bad]key", "fine"))),
      message = "AE.*bad\\]key"
    ),
    list(
      label = "key with a brace",
      header = c("Site", "Onset"),
      row = c("{{AE.site}}", "{{AE.onset}}"),
      tables = list(AE = ae_table(c("bad{key", "ok", "bad}key"))),
      message = "AE.*bad\\{key.*bad\\}key"
    ),
    list(
      label = "duplicate keys",
      header = c("Site", "Onset"),
      row = c("{{AE.site}}", "{{AE.onset}}"),
      tables = list(AE = ae_table(c("one", "two", "one"))),
      message = "AE.*duplicate.*one"
    ),
    list(
      label = "missing key",
      header = c("Site", "Onset"),
      row = c("{{AE.site}}", "{{AE.onset}}"),
      tables = list(AE = ae_table(c("one", NA, ""))),
      message = "AE.*blank.*2"
    ),
    list(
      label = "no key column",
      header = c("Site", "Onset"),
      row = c("{{AE.site}}", "{{AE.onset}}"),
      tables = list(AE = ae_table()[c("site", "onset")]),
      message = "AE.*\\.key"
    )
  )

  for (case in cases) {
    doc <- make_test_table_docx(case$header, case$row)
    expect_error(
      expand_repeating_rows(officer::docx_body_xml(doc), case$tables),
      regexp = case$message,
      class = "rlang_error",
      info = case$label
    )
  }
})

test_that("expand_repeating_rows returns the expanded tag values", {
  doc <- ae_doc()

  values <- expand_repeating_rows(
    officer::docx_body_xml(doc),
    list(AE = ae_table(c("ae-1", "ae-2")))
  )

  expect_identical(
    values,
    c(
      "AE[ae-1].site" = "North",
      "AE[ae-1].onset" = "01 Jun 2026",
      "AE[ae-2].site" = "South",
      "AE[ae-2].onset" = "15 Jun 2026"
    )
  )
})

test_that("expand_repeating_rows formats dates with date_format", {
  doc <- ae_doc()

  values <- expand_repeating_rows(
    officer::docx_body_xml(doc),
    list(AE = ae_table("ae-1")),
    date_format = "%Y-%m-%d"
  )

  expect_identical(values[["AE[ae-1].onset"]], "2026-06-01")
})

test_that("expand_repeating_rows leaves scalar tags and other tables alone", {
  doc <- make_test_table_docx(c("Site", "Note"), c("{{AE.site}}", "{{NOTE}}"))
  doc <- officer::body_add_par(doc, "Outside {{AE.site}} stays")

  expand_repeating_rows(officer::docx_body_xml(doc), list(AE = ae_table("only")))

  expect_identical(table_rows(doc)[[2]], c("{{AE[only].site}}", "{{NOTE}}"))
  summary <- officer::docx_summary(doc)
  expect_true("Outside {{AE.site}} stays" %in% summary$text)
})

test_that("expand_repeating_rows explains which characters a key can't hold", {
  doc <- ae_doc()

  message <- tryCatch(
    expand_repeating_rows(officer::docx_body_xml(doc), list(AE = ae_table(c("a]b", "c", "d")))),
    error = \(e) cli::ansi_strip(conditionMessage(e))
  )

  expect_match(message, "can't contain \"]\", \"{\", and \"}\"", fixed = TRUE)
})

test_that("expand_repeating_rows writes numeric keys in full", {
  doc <- ae_doc()
  table <- ae_table(c("a", "b"))
  table$.key <- c(100000, 2)

  values <- expand_repeating_rows(officer::docx_body_xml(doc), list(AE = table))

  expect_identical(
    names(values),
    c("AE[100000].site", "AE[100000].onset", "AE[2].site", "AE[2].onset")
  )
})

test_that("expand_repeating_rows formats every kind of cell value", {
  doc <- make_test_table_docx(
    c("Serious", "Grade", "Site"),
    c("{{AE.serious}}", "{{AE.grade}}", "{{AE.site}}")
  )
  table <- tibble::tibble(
    .key = c("a", "b"),
    serious = c(TRUE, NA),
    grade = c(3, NA),
    site = c("N", NA)
  )

  values <- expand_repeating_rows(officer::docx_body_xml(doc), list(AE = table))

  expect_identical(
    unname(values),
    c(intToUtf8(0x2612L), "3", "N", "", "", "")
  )
})

test_that("expand_repeating_rows handles split tags and repeated fields", {
  doc <- make_test_table_docx(c("Site", "Again"), c("{{AE.site}}", "{{AE.site}} / {{AE.onset}}"))
  split_runs(doc, "{{AE.site}} / {{AE.onset}}", c("{{AE.si", "te}} / {{AE.on", "set}}"))

  values <- expand_repeating_rows(officer::docx_body_xml(doc), list(AE = ae_table("k")))

  expect_identical(table_rows(doc)[[2]], c("{{AE[k].site}}", "{{AE[k].site}} / {{AE[k].onset}}"))
  expect_identical(names(values), c("AE[k].site", "AE[k].onset"))
})

test_that("expand_repeating_rows expands several tables and template rows", {
  doc <- make_test_table_docx(c("Site", "Onset"), c("{{AE.site}}", "{{AE.onset}}"))
  doc <- officer::body_add_par(doc, "between")
  doc <- officer::body_add_table(doc, data.frame(Version = "{{AMEND.version}}"))
  doc <- officer::body_add_table(doc, data.frame(Note = "{{EMPTY.note}}"))

  values <- expand_repeating_rows(
    officer::docx_body_xml(doc),
    list(
      AE = ae_table(c("a", "b")),
      AMEND = tibble::tibble(.key = "v1", version = "1.0"),
      EMPTY = tibble::tibble(.key = character(0), note = character(0))
    )
  )

  expect_identical(
    names(values),
    c("AE[a].site", "AE[a].onset", "AE[b].site", "AE[b].onset", "AMEND[v1].version")
  )
  rows <- table_rows(doc)
  expect_identical(rows[[length(rows)]], "")
})

test_that("expand_repeating_rows expands template rows inside nested tables", {
  doc <- ae_doc()
  body <- officer::docx_body_xml(doc)
  cell <- xml2::xml_find_all(body, ".//w:tr")[[2]] |> xml2::xml_find_first("w:tc")
  nested <- officer::docx_body_xml(
    make_test_table_docx(c("Version"), c("{{AMEND.version}}"))
  ) |> xml2::xml_find_first(".//w:tbl")
  xml2::xml_add_child(cell, nested, .where = 1)

  values <- expand_repeating_rows(
    body,
    list(
      AE = ae_table(c("a", "b")),
      AMEND = tibble::tibble(.key = c("v1", "v2"), version = c("1", "2"))
    )
  )

  texts <- xml2::xml_text(xml2::xml_find_all(body, ".//w:t"))
  expect_false(any(grepl("{{AMEND.version}}", texts, fixed = TRUE)))
  expect_identical(sum(grepl("{{AMEND[v1].version}}", texts, fixed = TRUE)), 2L)
  expect_true(all(c("AMEND[v1].version", "AMEND[v2].version") %in% names(values)))
  expect_false(anyDuplicated(names(values)) > 0)
})

test_that("expand_repeating_rows output is filled by fill_tags", {
  doc <- ae_doc()
  body <- officer::docx_body_xml(doc)

  values <- expand_repeating_rows(body, list(AE = ae_table(c("a", "b"))))
  fill_tags(body, values, purrr::set_names(rep(FALSE, length(values)), names(values)))

  expect_identical(
    table_rows(doc),
    list(c("Site", "Onset"), c("North", "01 Jun 2026"), c("South", "15 Jun 2026"))
  )
})
