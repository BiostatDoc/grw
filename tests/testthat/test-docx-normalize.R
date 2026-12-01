normalize_doc <- function(doc) {
  normalize_split_tags(officer::docx_body_xml(doc))
  doc
}

test_that("normalize_split_tags joins a tag split over three runs", {
  doc <- make_test_docx("{{INFO_TXT_001}}")
  split_runs(doc, "{{INFO_TXT_001}}", c("{{", "INFO_TXT", "_001}}"))
  expect_identical(paragraph_runs(doc, "INFO_TXT"), c("{{", "INFO_TXT", "_001}}"))

  normalize_doc(doc)

  expect_identical(paragraph_runs(doc, "INFO_TXT"), "{{INFO_TXT_001}}")
})

test_that("normalize_split_tags keeps text around the tag", {
  cases <- list(
    list(
      label = "text in its own runs",
      split = "{{INFO_TXT_001}}",
      pieces = c("{{INFO", "_TXT_001}}"),
      expected = c("Grant ", "{{INFO_TXT_001}}", " awarded")
    ),
    list(
      label = "text sharing the tag's runs",
      split = "Grant {{INFO_TXT_001}} awarded",
      pieces = c("Grant {{INFO", "_TXT_001}} awarded"),
      expected = c("Grant {{INFO_TXT_001}}", " awarded")
    )
  )

  for (case in cases) {
    doc <- make_test_docx("Grant {{INFO_TXT_001}} awarded")
    split_runs(doc, case$split, case$pieces)

    normalize_doc(doc)

    expect_identical(paragraph_runs(doc, "Grant"), case$expected, info = case$label)
  }
})

test_that("normalize_split_tags keeps the first run's formatting", {
  doc <- make_test_docx(bold = "{{BOLD_TAG}}")
  split_runs(doc, "{{BOLD_TAG}}", c("{{BO", "LD_", "TAG}}"))

  normalize_doc(doc)

  body <- officer::docx_body_xml(doc)
  runs <- xml2::xml_find_all(body, ".//w:p[contains(., 'BOLD_TAG')]/w:r")
  expect_length(runs, 1)
  expect_length(xml2::xml_find_all(runs[[1]], "w:rPr/w:b"), 1)
  t_node <- xml2::xml_find_first(runs[[1]], "w:t")
  expect_identical(xml2::xml_attr(t_node, "space"), "preserve")
})

test_that("normalize_split_tags leaves paragraphs without split tags unchanged", {
  doc <- make_test_docx(c("{{WHOLE_TAG}} stays", "No tags here", "{not a tag}"))
  body <- officer::docx_body_xml(doc)
  before <- as.character(body)

  normalize_split_tags(body)

  expect_identical(as.character(body), before)
})

test_that("normalize_split_tags handles two split tags in one paragraph", {
  doc <- make_test_docx("{{FIRST}} and {{SECOND.field}}")
  split_runs(doc, "{{FIRST}} and {{SECOND.field}}", c("{{FI", "RST}} and {{SEC", "OND.fi", "eld}}"))

  normalize_doc(doc)

  expect_identical(paragraph_runs(doc, "FIRST"), c("{{FIRST}}", " and {{SECOND.field}}"))
})

test_that("normalize_split_tags returns the document invisibly", {
  body <- officer::docx_body_xml(make_test_docx("text"))

  expect_invisible(result <- normalize_split_tags(body))
  expect_identical(result, body)
})

test_that("normalize_split_tags keeps breaks and tabs in place", {
  cases <- list(
    list(
      label = "text-free run between the pieces",
      runs = paste0(
        "<w:r><w:t>{{IN</w:t></w:r>",
        "<w:r><w:lastRenderedPageBreak/></w:r>",
        "<w:r><w:t>FO}}</w:t></w:r>"
      ),
      expected = "{{INFO}}"
    ),
    list(
      label = "break before the tag in the same run",
      runs = "<w:r><w:t>A</w:t><w:br/><w:t>{{X</w:t></w:r><w:r><w:t>Y}}</w:t></w:r>",
      expected = c("A", "<br>", "{{XY}}")
    ),
    list(
      label = "tab after the tag in the same run",
      runs = "<w:r><w:t>{{X</w:t></w:r><w:r><w:t>Y}}</w:t><w:tab/><w:t>after</w:t></w:r>",
      expected = c("{{XY}}", "<tab>", "after")
    ),
    list(
      label = "tag split across two text pieces in one run",
      runs = "<w:r><w:t>{{X</w:t><w:t>Y}} end</w:t></w:r>",
      expected = c("{{XY}}", " end")
    ),
    list(
      label = "tag split inside a hyperlink",
      runs = paste0(
        "<w:hyperlink><w:r><w:t>{{LI</w:t></w:r>",
        "<w:r><w:t>NK}}</w:t></w:r></w:hyperlink>"
      ),
      expected = "{{LINK}}"
    )
  )

  for (case in cases) {
    doc <- make_test_docx("placeholder")
    replace_paragraph_runs(doc, "placeholder", case$runs)

    normalize_doc(doc)

    body <- officer::docx_body_xml(doc)
    paragraph <- xml2::xml_find_all(body, ".//w:p")
    paragraph <- paragraph[grepl("}}", xml2::xml_text(paragraph), fixed = TRUE)][[1]]
    nodes <- xml2::xml_find_all(paragraph, ".//w:t | .//w:br | .//w:tab")
    sequence <- ifelse(
      xml2::xml_name(nodes) == "t",
      xml2::xml_text(nodes),
      paste0("<", xml2::xml_name(nodes), ">")
    )
    expect_identical(sequence, case$expected, info = case$label)
  }
})

test_that("normalize_split_tags handles text around tags in any script", {
  doc <- make_test_docx("Café über {{NAME}} naïve")
  split_runs(doc, "{{NAME}}", c("{{NA", "ME}}"))

  normalize_doc(doc)

  expect_identical(
    paragraph_runs(doc, "NAME"),
    c("Café über ", "{{NAME}}", " naïve")
  )
})

test_that("normalize_split_tags changes only paragraphs with split tags", {
  doc <- make_test_docx(c("Plain paragraph", "{{SPLIT_ME}}"))
  split_runs(doc, "{{SPLIT_ME}}", c("{{SPLIT", "_ME}}"))
  body <- officer::docx_body_xml(doc)
  plain <- xml2::xml_find_first(body, ".//w:p[contains(., 'Plain paragraph')]")
  before <- as.character(plain)

  normalize_split_tags(body)

  expect_identical(as.character(plain), before)
  expect_identical(paragraph_runs(doc, "SPLIT"), "{{SPLIT_ME}}")
})
