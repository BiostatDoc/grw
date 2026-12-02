fill_and_reload <- function(doc, values, red = NULL) {
  red <- rlang::`%||%`(red, purrr::set_names(rep(FALSE, length(values)), names(values)))
  fill_tags(officer::docx_body_xml(doc), values, red)
  path <- withr::local_tempfile(fileext = ".docx", .local_envir = parent.frame())
  print(doc, target = path)
  officer::read_docx(path)
}

body_paragraphs <- function(doc) {
  summary <- officer::docx_summary(doc)
  summary$text[summary$content_type == "paragraph" & nzchar(summary$text)]
}

runs_with_text <- function(doc, text) {
  body <- officer::docx_body_xml(doc)
  runs <- xml2::xml_find_all(body, ".//w:r")
  runs[vapply(runs, \(run) grepl(text, xml2::xml_text(run), fixed = TRUE), logical(1))]
}

paragraph_sequence <- function(doc, contains) {
  body <- officer::docx_body_xml(doc)
  paragraph <- xml2::xml_find_first(body, sprintf(".//w:p[contains(., '%s')]", contains))
  nodes <- xml2::xml_find_all(paragraph, ".//w:t | .//w:br | .//w:tab")
  ifelse(
    xml2::xml_name(nodes) == "t",
    xml2::xml_text(nodes),
    paste0("<", xml2::xml_name(nodes), ">")
  )
}

run_color <- function(run) {
  xml2::xml_attr(xml2::xml_find_first(run, "w:rPr/w:color"), "val")
}

test_that("fill_tags replaces a tag and keeps surrounding text", {
  cases <- list(
    list(text = "Grant {{GRANT}} awarded", expected = "Grant U01 DC 0000 awarded"),
    list(text = "{{ GRANT }}", expected = "U01 DC 0000"),
    list(text = "Row {{AE[ex-001-1].site}}", expected = "Row North")
  )
  values <- c(GRANT = "U01 DC 0000", "AE[ex-001-1].site" = "North")

  for (case in cases) {
    doc <- fill_and_reload(make_test_docx(case$text), values)

    expect_identical(body_paragraphs(doc), case$expected, info = case$text)
  }
})

test_that("fill_tags colors red values FF0000 and leaves others unchanged", {
  doc <- make_test_docx("{{NEW}} and {{OLD}}")

  doc <- fill_and_reload(doc, c(NEW = "fresh", OLD = "stale"), c(NEW = TRUE, OLD = FALSE))

  expect_identical(run_color(runs_with_text(doc, "fresh")[[1]]), "FF0000")
  expect_true(is.na(run_color(runs_with_text(doc, "stale")[[1]])))
  expect_true(is.na(run_color(runs_with_text(doc, " and ")[[1]])))
})

test_that("fill_tags replaces an existing color on a red value", {
  doc <- officer::read_docx()
  blue <- officer::ftext("{{TAG}}", officer::fp_text(color = "blue", bold = TRUE))
  doc <- officer::body_add_fpar(doc, officer::fpar(blue))

  doc <- fill_and_reload(doc, c(TAG = "value"), c(TAG = TRUE))

  run <- runs_with_text(doc, "value")[[1]]
  expect_length(xml2::xml_find_all(run, "w:rPr/w:color"), 1)
  expect_identical(run_color(run), "FF0000")
  expect_length(xml2::xml_find_all(run, "w:rPr/w:b"), 1)
})

test_that("fill_tags converts newlines to line breaks", {
  cases <- list(
    list(value = "a\nb\nc", breaks = 2, texts = c("a", "b", "c")),
    list(value = "a\r\nb", breaks = 1, texts = c("a", "b")),
    list(value = "trailing\n", breaks = 1, texts = "trailing")
  )

  for (case in cases) {
    doc <- fill_and_reload(make_test_docx("Lines: {{MULTI}}"), c(MULTI = case$value))

    run <- runs_with_text(doc, case$texts[[1]])[[1]]
    expect_length(xml2::xml_find_all(run, "w:br"), case$breaks)
    expect_identical(xml2::xml_text(xml2::xml_find_all(run, "w:t")), case$texts)
  }
})

test_that("fill_tags removes tags with empty values", {
  doc <- fill_and_reload(make_test_docx("A {{EMPTY}} B"), c(EMPTY = ""))

  expect_identical(body_paragraphs(doc), "A  B")
  body <- officer::docx_body_xml(doc)
  expect_length(xml2::xml_find_all(body, ".//w:r[not(w:t) and not(w:br)]"), 0)
})

test_that("fill_tags escapes special characters", {
  doc <- fill_and_reload(make_test_docx("{{SPECIAL}}"), c(SPECIAL = "A & B < C > D \"E\""))

  expect_identical(body_paragraphs(doc), "A & B < C > D \"E\"")
})

test_that("fill_tags keeps the original run formatting", {
  doc <- fill_and_reload(make_test_docx(bold = "Bold {{TAG}} text"), c(TAG = "value"))

  for (text in c("Bold ", "value", " text")) {
    run <- runs_with_text(doc, text)[[1]]
    expect_length(xml2::xml_find_all(run, "w:rPr/w:b"), 1)
  }
})

test_that("fill_tags leaves unknown tags in place", {
  doc <- fill_and_reload(make_test_docx("{{KNOWN}} {{UNKNOWN}}"), c(KNOWN = "yes"))

  expect_identical(body_paragraphs(doc), "yes {{UNKNOWN}}")
})

test_that("fill_tags handles several tags in one run", {
  doc <- make_test_docx("{{A}}-{{B}}-{{A}}")

  doc <- fill_and_reload(doc, c(A = "1", B = "2"), c(A = TRUE, B = FALSE))

  expect_identical(body_paragraphs(doc), "1-2-1")
  expect_length(runs_with_text(doc, "1"), 2)
  for (run in runs_with_text(doc, "1")) {
    expect_identical(run_color(run), "FF0000")
  }
})

test_that("fill_tags fills tags split across runs", {
  doc <- make_test_docx("Before {{SPLIT_TAG}} after")
  split_runs(doc, "{{SPLIT_TAG}}", c("{{SPL", "IT_TAG}}"))

  doc <- fill_and_reload(doc, c(SPLIT_TAG = "joined"))

  expect_identical(body_paragraphs(doc), "Before joined after")
})

test_that("fill_tags keeps breaks and tabs in the same run in place", {
  doc <- make_test_docx("placeholder")
  replace_paragraph_runs(
    doc,
    "placeholder",
    "<w:r><w:t>A</w:t><w:br/><w:t>{{X}}</w:t><w:tab/><w:t>B</w:t></w:r>"
  )

  fill_tags(officer::docx_body_xml(doc), c(X = "value"), c(X = TRUE))

  expect_identical(paragraph_sequence(doc, "value"), c("A", "<br>", "value", "<tab>", "B"))
})

test_that("fill_tags fills every tag in a run with several text pieces", {
  doc <- make_test_docx("placeholder")
  replace_paragraph_runs(
    doc,
    "placeholder",
    "<w:r><w:t>{{A}}</w:t><w:br/><w:t>{{B}} and {{A}}</w:t></w:r>"
  )

  fill_tags(officer::docx_body_xml(doc), c(A = "1", B = "2"), c(A = FALSE, B = TRUE))

  expect_identical(paragraph_sequence(doc, "and"), c("1", "<br>", "2", " and ", "1"))
  expect_identical(run_color(runs_with_text(doc, "2")[[1]]), "FF0000")
})

test_that("fill_tags fills expanded row tags split across runs", {
  doc <- make_test_docx("Site: {{AE[ex-001-1].site}}")
  split_runs(doc, "{{AE[ex-001-1].site}}", c("{{AE[", "ex-001-1].si", "te}}"))

  doc <- fill_and_reload(doc, c("AE[ex-001-1].site" = "North"))

  expect_identical(body_paragraphs(doc), "Site: North")
})

test_that("fill_tags does not fill tag-like text inside values", {
  doc <- fill_and_reload(make_test_docx("{{A}} {{B}}"), c(A = "{{B}}", B = "2"))

  expect_identical(body_paragraphs(doc), "{{B}} 2")
})

test_that("fill_tags treats missing values and red flags as blank and black", {
  doc <- make_test_docx("[{{NA_VALUE}}] [{{NO_FLAG}}] [{{NA_FLAG}}]")

  fill_tags(
    officer::docx_body_xml(doc),
    c(NA_VALUE = NA, NO_FLAG = "x", NA_FLAG = "y"),
    c(NA_VALUE = TRUE, NA_FLAG = NA)
  )

  expect_identical(paragraph_sequence(doc, "["), c("[", "] [", "x", "] [", "y", "]"))
  expect_true(is.na(run_color(runs_with_text(doc, "x")[[1]])))
  expect_true(is.na(run_color(runs_with_text(doc, "y")[[1]])))
})

test_that("fill_tags leaves expanded tags with brackets or braces in the key", {
  cases <- c("{{AE[a]b].site}}", "{{AE[a}b].site}}")

  for (text in cases) {
    doc <- make_test_docx(text)
    fill_tags(officer::docx_body_xml(doc), c("AE[a]b].site" = "x", "AE[a}b].site" = "x"), NULL)

    expect_identical(paragraph_sequence(doc, "AE["), text, info = text)
  }
})

test_that("fill_tags places red in schema order and creates run properties", {
  doc <- officer::read_docx()
  styled <- officer::ftext(
    "{{STYLED}}",
    officer::fp_text(font.size = 14, underlined = TRUE, italic = TRUE)
  )
  doc <- officer::body_add_fpar(doc, officer::fpar(styled))
  doc <- officer::body_add_par(doc, "placeholder")
  replace_paragraph_runs(doc, "placeholder", "<w:r><w:t>{{PLAIN}}</w:t></w:r>")

  fill_tags(
    officer::docx_body_xml(doc),
    c(STYLED = "styled", PLAIN = "plain"),
    c(STYLED = TRUE, PLAIN = TRUE)
  )

  styled_names <- xml2::xml_name(xml2::xml_children(
    xml2::xml_find_first(runs_with_text(doc, "styled")[[1]], "w:rPr")
  ))
  expect_lt(which(styled_names == "i"), which(styled_names == "color"))
  expect_lt(which(styled_names == "color"), which(styled_names == "sz"))
  expect_lt(which(styled_names == "color"), which(styled_names == "u"))
  expect_identical(run_color(runs_with_text(doc, "plain")[[1]]), "FF0000")
})

test_that("fill_tags writes a lone newline as a single break", {
  doc <- make_test_docx("A{{BREAK}}B")

  fill_tags(officer::docx_body_xml(doc), c(BREAK = "\n"), c(BREAK = FALSE))

  expect_identical(paragraph_sequence(doc, "A"), c("A", "<br>", "B"))
})

test_that("fill_tags fills tags in table cells", {
  doc <- make_test_table_docx(c("Site", "Event"), c("{{AE.site}}", "{{AE.event}}"))

  doc <- fill_and_reload(doc, c(AE.site = "North", AE.event = "Headache"))

  summary <- officer::docx_summary(doc)
  expect_setequal(
    summary$text[summary$content_type == "table cell"],
    c("Site", "Event", "North", "Headache")
  )
})

test_that("fill_tags sets MS Gothic on check box values", {
  on <- intToUtf8(0x2612L)
  off <- intToUtf8(0x2610L)
  arial <- '<w:rFonts w:ascii="Arial" w:hAnsi="Arial" w:cs="Arial"/><w:sz w:val="20"/>'
  cases <- list(
    list(
      label = "no run properties",
      run = "<w:r><w:t>{{BOX}}</w:t></w:r>",
      value = on,
      red = FALSE,
      gothic = TRUE,
      first = "rFonts"
    ),
    list(
      label = "arial replaced",
      run = sprintf("<w:r><w:rPr>%s</w:rPr><w:t>{{BOX}}</w:t></w:r>", arial),
      value = off,
      red = FALSE,
      gothic = TRUE,
      first = "rFonts"
    ),
    list(
      label = "after style",
      run = sprintf(
        '<w:r><w:rPr><w:rStyle w:val="Strong"/>%s</w:rPr><w:t>{{BOX}}</w:t></w:r>',
        arial
      ),
      value = on,
      red = FALSE,
      gothic = TRUE,
      first = "rStyle"
    ),
    list(
      label = "red",
      run = sprintf("<w:r><w:rPr>%s</w:rPr><w:t>{{BOX}}</w:t></w:r>", arial),
      value = on,
      red = TRUE,
      gothic = TRUE,
      first = "rFonts"
    ),
    list(
      label = "box with text",
      run = sprintf("<w:r><w:rPr>%s</w:rPr><w:t>{{BOX}}</w:t></w:r>", arial),
      value = paste(on, "Yes"),
      red = FALSE,
      gothic = FALSE,
      first = "rFonts"
    )
  )

  for (case in cases) {
    doc <- officer::body_add_par(officer::read_docx(), "placeholder")
    replace_paragraph_runs(doc, "placeholder", case$run)

    fill_tags(officer::docx_body_xml(doc), c(BOX = case$value), c(BOX = case$red))

    properties <- xml2::xml_find_first(runs_with_text(doc, case$value)[[1]], "w:rPr")
    fonts <- xml2::xml_find_all(properties, "w:rFonts")
    font_attrs <- xml2::xml_attrs(fonts[[1]])
    expected_font <- if (case$gothic) "MS Gothic" else "Arial"
    expect_length(fonts, 1)
    expect_identical(unname(font_attrs[["ascii"]]), expected_font, info = case$label)
    expect_identical(unname(font_attrs[["hAnsi"]]), expected_font, info = case$label)
    expect_identical(
      xml2::xml_name(xml2::xml_children(properties))[[1]],
      case$first,
      info = case$label
    )
    if (case$gothic) {
      expect_identical(unname(font_attrs[["eastAsia"]]), "MS Gothic", info = case$label)
      expect_identical(unname(font_attrs[["cs"]]), "MS Gothic", info = case$label)
      expect_identical(unname(font_attrs[["hint"]]), "eastAsia", info = case$label)
    }
    if (case$label == "after style") {
      expect_identical(
        xml2::xml_name(xml2::xml_children(properties))[[2]],
        "rFonts",
        info = case$label
      )
    }
    if (grepl("Arial", case$run, fixed = TRUE)) {
      size <- xml2::xml_attr(xml2::xml_find_first(properties, "w:sz"), "val")
      expect_identical(size, "20", info = case$label)
    }
    expected_color <- if (case$red) "FF0000" else NA_character_
    expect_identical(
      run_color(runs_with_text(doc, case$value)[[1]]),
      expected_color,
      info = case$label
    )
  }
})

test_that("fill_tags keeps the template font on text around a check box", {
  arial <- '<w:rFonts w:ascii="Arial" w:hAnsi="Arial" w:cs="Arial"/>'
  doc <- officer::body_add_par(officer::read_docx(), "placeholder")
  replace_paragraph_runs(
    doc,
    "placeholder",
    sprintf("<w:r><w:rPr>%s</w:rPr><w:t>Before {{BOX}} after</w:t></w:r>", arial)
  )

  fill_tags(officer::docx_body_xml(doc), c(BOX = intToUtf8(0x2612L)), c(BOX = FALSE))

  run_font <- function(text) {
    run <- runs_with_text(doc, text)[[1]]
    xml2::xml_attr(xml2::xml_find_first(run, "w:rPr/w:rFonts"), "ascii")
  }
  expect_identical(run_font("Before"), "Arial")
  expect_identical(run_font(intToUtf8(0x2612L)), "MS Gothic")
  expect_identical(run_font("after"), "Arial")
})
