test_that("find_tags returns scalar and row tags in order", {
  doc <- make_test_docx(c(
    "Grant {{INFO_TXT_001}} and {{INFO_DAT_001}}",
    "{{SAES.site}} {{SAES.grade}}",
    "Again {{INFO_TXT_001}}"
  ))

  tags <- find_tags(doc)

  expect_identical(
    tags,
    tibble::tibble(
      tag = c("INFO_TXT_001", "INFO_DAT_001", "SAES.site", "SAES.grade"),
      table = c(NA, NA, "SAES", "SAES"),
      field = c(NA, NA, "site", "grade")
    )
  )
})

test_that("find_tags ignores whitespace inside braces", {
  doc <- make_test_docx("{{ INFO_TXT_001 }} and {{  SAES.site}}")

  expect_identical(find_tags(doc)$tag, c("INFO_TXT_001", "SAES.site"))
})

test_that("find_tags ignores non-tag braces", {
  cases <- list(
    list(text = "{{1abc}}", expected = character(0)),
    list(text = "{single}", expected = character(0)),
    list(text = "{{has space}}", expected = character(0)),
    list(text = "{{A.b.c}}", expected = character(0)),
    list(text = "{{.field}}", expected = character(0)),
    list(text = "{{}}", expected = character(0)),
    list(text = "{{_x}}", expected = character(0)),
    list(text = "{{{EXTRA_OPEN}}", expected = "EXTRA_OPEN"),
    list(text = "{{EXTRA_CLOSE}}}", expected = "EXTRA_CLOSE")
  )

  for (case in cases) {
    expect_identical(find_tags(make_test_docx(case$text))$tag, case$expected, info = case$text)
  }
})

test_that("find_tags does not join a tag split across two paragraphs", {
  doc <- make_test_docx(c("{{BROKEN", "_TAG}}"))

  expect_identical(find_tags(doc)$tag, character(0))
})

test_that("find_tags finds tags inside table cells", {
  doc <- make_test_table_docx(c("Site", "Event"), c("{{AE.site}}", "{{AE.event}}"))

  expect_identical(find_tags(doc)$tag, c("AE.site", "AE.event"))
})

test_that("find_tags finds tags split across runs", {
  doc <- make_test_docx("Before {{SPLIT_TAG}} after")
  split_runs(doc, "{{SPLIT_TAG}}", c("{", "{SPLIT", "_TAG}", "}"))

  expect_identical(find_tags(doc)$tag, "SPLIT_TAG")
})

test_that("find_tags returns an empty tibble when there are no tags", {
  tags <- find_tags(make_test_docx("No tags"))

  expect_identical(
    tags,
    tibble::tibble(tag = character(0), table = character(0), field = character(0))
  )
})
