test_that("grw_render writes the report with every tag filled", {
  withr::local_locale(c(LC_TIME = "C"))
  study <- local_example_study()

  path <- render_quietly(study, 6)

  expect_identical(path, file.path(study, "output", paste0(basename(study), "_2026-06.docx")))
  expect_true(file.exists(path))
  expect_false(any(grepl("{{", report_texts(path), fixed = TRUE)))
})

test_that("grw_render fills scalar values", {
  withr::local_locale(c(LC_TIME = "C"))
  study <- local_example_study()

  texts <- report_texts(render_quietly(study, 6))

  expected <- c(
    "Study: Example Trial",
    "Reporting period: June 2026",
    paste("Amendment in progress:", intToUtf8(0x2612L), "Yes", intToUtf8(0x2610L), "No"),
    "Enrolled to date", "7",
    "Enrolled this month", "2",
    "First enrolled", "15 Jan 2026"
  )
  for (text in expected) {
    expect_true(text %in% texts, info = text)
  }
  expect_true(any(grepl("Principal investigators: Ann Example, PhD", texts, fixed = TRUE)))
})

test_that("grw_render expands repeating tables", {
  withr::local_locale(c(LC_TIME = "C"))
  study <- local_example_study()

  path <- render_quietly(study, 6)

  expect_identical(table_body_rows(path, "Participant"), list(
    c("MUSC", "EX-002", "Headache", "10 Jun 2026"),
    c("USC", "EX-005", "Mild skin redness", "24 May 2026")
  ))
  expect_identical(table_body_rows(path, "Approved"), list(
    c("Version 1.0", "01 Oct 2025"),
    c("Version 2.0", "20 Mar 2026")
  ))
})

test_that("grw_render marks everything red on the first report except never-colored tags", {
  withr::local_locale(c(LC_TIME = "C"))
  study <- local_example_study()

  red <- red_texts(render_quietly(study, 6))

  expect_setequal(red, c(
    "Example Trial", "June 2026", "Ann Example, PhD\nBen Sample, MD",
    "7", "2", "15 Jan 2026",
    "MUSC", "EX-002", "Headache", "10 Jun 2026",
    "USC", "EX-005", "Mild skin redness", "24 May 2026",
    "Version 1.0", "01 Oct 2025", "Version 2.0", "20 Mar 2026"
  ))
  expect_false(any(c(intToUtf8(0x2612L), intToUtf8(0x2610L)) %in% red))
})

test_that("grw_render marks only changed values red the next month", {
  withr::local_locale(c(LC_TIME = "C"))
  study <- local_example_study()

  render_quietly(study, 5)
  june <- render_quietly(study, 6)

  expect_setequal(red_texts(june), c(
    "June 2026", "7", "2",
    "MUSC", "EX-002", "Headache", "10 Jun 2026"
  ))
})

test_that("grw_render compares a repeated month with the month before", {
  withr::local_locale(c(LC_TIME = "C"))
  study <- local_example_study()

  render_quietly(study, 5)
  render_quietly(study, 6)
  again <- render_quietly(study, 6)

  expect_setequal(red_texts(again), c(
    "June 2026", "7", "2",
    "MUSC", "EX-002", "Headache", "10 Jun 2026"
  ))
})

test_that("grw_render writes a snapshot", {
  withr::local_locale(c(LC_TIME = "C"))
  study <- local_example_study()

  render_quietly(study, 6)

  snapshot <- read_previous_snapshot(file.path(study, "snapshots"), report_period(2026, 7))
  expect_identical(snapshot[["STUDY_NAME"]], "Example Trial")
  expect_identical(snapshot[["ENROLLED_CUM"]], "7")
  expect_identical(snapshot[["AE[EX-002].event"]], "Headache")
  expect_identical(snapshot[["AMEND[v2].approved"]], "20 Mar 2026")
  expect_false("date_format" %in% names(snapshot))
})

test_that("grw_render errors on missing study files and on template tags with no value", {
  cases <- list(
    list(
      label = "missing template",
      setup = \(dir) file.remove(file.path(dir, "template.docx")),
      message = "template.docx"
    ),
    list(
      label = "missing workbook and metrics",
      setup = \(dir) file.remove(file.path(dir, c("study.xlsx", "metrics.R"))),
      message = "study.xlsx.*metrics.R"
    ),
    list(
      label = "metrics without study_metrics",
      setup = \(dir) writeLines("other <- function() NULL", file.path(dir, "metrics.R")),
      message = "study_metrics"
    ),
    list(
      label = "template tag with no value",
      setup = \(dir) add_template_paragraph(dir, "{{NO_SUCH_TAG}} and {{ALSO_MISSING}}"),
      message = "NO_SUCH_TAG.*ALSO_MISSING"
    ),
    list(
      label = "row tag outside a table",
      setup = \(dir) add_template_paragraph(dir, "Loose {{AE.site}}"),
      message = "AE.site"
    )
  )

  for (case in cases) {
    study <- local_example_study()
    case$setup(study)

    expect_error(
      render_quietly(study, 6),
      regexp = case$message,
      class = "rlang_error",
      info = case$label
    )
  }
})

test_that("grw_render warns when a metric overrides a workbook value or table", {
  study <- local_example_study()
  replace_metrics_line(
    study,
    "PERIOD_LABEL = period$label,",
    "PERIOD_LABEL = period$label, STUDY_NAME = \"Override\", PI_NAMES = \"Someone\","
  )
  replace_metrics_line(
    study,
    "tables = list(AE = adverse_events)",
    paste(
      "tables = list(AE = adverse_events,",
      "AMEND = tibble::tibble(.key = \"v9\", version = \"9\", approved = NA))"
    )
  )

  warnings <- capture_warnings(path <- render_quietly(study, 6))

  expect_true(any(grepl("values .*STUDY_NAME.*PI_NAMES", warnings)))
  expect_true(any(grepl("table .*AMEND", warnings)))
  texts <- report_texts(path)
  expect_true("Study: Override" %in% texts)
  expect_identical(table_body_rows(path, "Approved"), list(c("9", "")))
})

test_that("grw_render warns about values no tag uses", {
  study <- local_example_study()
  add_workbook_values(study, list(
    list("UNUSED_VALUE", "never shown", NULL),
    list("AE", NULL, "never")
  ))
  replace_metrics_line(
    study,
    "PERIOD_LABEL = period$label,",
    "PERIOD_LABEL = period$label, UNUSED_METRIC = 1,"
  )

  warnings <- capture_warnings(render_quietly(study, 6))

  expect_length(warnings, 1)
  expect_match(warnings, "UNUSED_VALUE.*UNUSED_METRIC")
  expect_false(grepl("\"AE\"", warnings, fixed = TRUE))
})

test_that("grw_render applies table color overrides from the workbook", {
  withr::local_locale(c(LC_TIME = "C"))
  study <- local_example_study()
  add_workbook_values(study, list(list("AE", NULL, "never")))

  red <- red_texts(suppressWarnings(render_quietly(study, 6)))

  expect_false(any(c("EX-002", "Headache", "EX-005") %in% red))
  expect_true("June 2026" %in% red)
})

test_that("grw_render writes to the output path given", {
  study <- local_example_study()
  target <- file.path(withr::local_tempdir(), "custom.docx")

  path <- render_quietly(study, 6, output = target)

  expect_identical(path, target)
  expect_true(file.exists(target))
})

test_that("grw_render fetches REDCap data when none is given", {
  study <- local_example_study()
  writeLines("GRW_TEST_TOKEN=from-renviron", file.path(study, ".Renviron"))
  withr::local_envvar(GRW_TEST_TOKEN = NA)
  seen <- new.env()
  local_mocked_bindings(fetch_redcap = function(uri_env, token_env, ...) {
    seen$uri_env <- uri_env
    seen$token_env <- token_env
    seen$token <- Sys.getenv("GRW_TEST_TOKEN")
    example_redcap()
  })

  suppressMessages(grw_render(study, 2026, 6, uri_env = "STUDY_URI", token_env = "GRW_TEST_TOKEN"))

  expect_identical(seen$uri_env, "STUDY_URI")
  expect_identical(seen$token_env, "GRW_TEST_TOKEN")
  expect_identical(seen$token, "from-renviron")
  expect_identical(Sys.getenv("GRW_TEST_TOKEN", unset = "gone"), "gone")
})

test_that("grw_render reports the output path and the number of red values", {
  study <- local_example_study()

  expect_message(
    grw_render(study, 2026, 6, redcap_data = example_redcap()),
    regexp = "18 values in red"
  )
  expect_message(
    grw_render(study, 2026, 6, redcap_data = example_redcap()),
    regexp = "_2026-06\\.docx"
  )
})

test_that("grw_render uses the workbook date format for values and table cells", {
  withr::local_locale(c(LC_TIME = "C"))
  study <- local_example_study()
  set_workbook_value(study, "date_format", "%Y-%m-%d")

  path <- render_quietly(study, 6)

  expect_true("2026-01-15" %in% report_texts(path))
  expect_identical(table_body_rows(path, "Participant")[[1]][[4]], "2026-06-10")
})

test_that("grw_render passes ae_body_system to study_metrics when asked", {
  study <- local_example_study()
  replace_metrics_line(
    study,
    "study_metrics <- function(rc, period) {",
    "study_metrics <- function(rc, period, ae_body_system) {"
  )
  replace_metrics_line(
    study,
    "PERIOD_LABEL = period$label,",
    "PERIOD_LABEL = paste(period$label, ncol(ae_body_system)),"
  )

  texts <- report_texts(render_quietly(study, 6))

  expect_true("Reporting period: June 2026 3" %in% texts)
})

test_that("grw_render leaves missing metric values blank and black", {
  study <- local_example_study()
  replace_metrics_line(study, "PERIOD_LABEL = period$label,", "PERIOD_LABEL = NA,")

  path <- render_quietly(study, 6)

  expect_true("Reporting period: " %in% report_texts(path))
  expect_false("June 2026" %in% red_texts(path))
})

test_that("grw_render rejects bad metrics and outputs", {
  cases <- list(
    list(
      label = "metric with no value",
      metrics = c("PERIOD_LABEL = period$label,", "PERIOD_LABEL = NULL,"),
      message = "PERIOD_LABEL"
    ),
    list(
      label = "metric with two values",
      metrics = c("PERIOD_LABEL = period$label,", "PERIOD_LABEL = c(1, 2),"),
      message = "PERIOD_LABEL"
    ),
    list(
      label = "metrics not a list",
      metrics = c(
        "study_metrics <- function(rc, period) {",
        "study_metrics <- function(rc, period) {\n  return(1)"
      ),
      message = "study_metrics.*list"
    ),
    list(
      label = "output over the template",
      output = "template.docx",
      message = "template.docx"
    ),
    list(
      label = "missing study folder",
      folder = "no-such-folder",
      message = "no-such-folder.*does not exist"
    )
  )

  for (case in cases) {
    study <- local_example_study()
    if (!is.null(case$metrics)) {
      replace_metrics_line(study, case$metrics[[1]], case$metrics[[2]])
    }
    output <- if (is.null(case$output)) NULL else file.path(study, case$output)
    dir <- if (is.null(case$folder)) study else file.path(study, case$folder)

    expect_error(
      render_quietly(dir, 6, output = output),
      regexp = case$message,
      class = "rlang_error",
      info = case$label
    )
  }
})

test_that("grw_render creates the folder for a custom output", {
  study <- local_example_study()
  target <- file.path(withr::local_tempdir(), "new", "folder", "report.docx")

  render_quietly(study, 6, output = target)

  expect_true(file.exists(target))
})

test_that("grw_render explains how to fix template tags", {
  study <- local_example_study()
  add_template_paragraph(study, "Loose {{AE.site}}")

  message <- tryCatch(render_quietly(study, 6), error = \(e) cli::ansi_strip(conditionMessage(e)))

  expect_match(message, "{{TABLE.field}}", fixed = TRUE)
})

test_that("grw_render passes the workbook to study_metrics when asked", {
  cases <- list(
    list(
      label = "workbook only",
      signature = "study_metrics <- function(rc, period, workbook) {",
      label_value = "paste(period$label, workbook$values$STUDY_NAME),",
      expected = "Reporting period: June 2026 Example Trial"
    ),
    list(
      label = "workbook and ae_body_system",
      signature = "study_metrics <- function(rc, period, ae_body_system, workbook) {",
      label_value = "paste(period$label, workbook$tables$AMEND$.key[[1]], ncol(ae_body_system)),",
      expected = "Reporting period: June 2026 v1 3"
    ),
    list(
      label = "workbook with a default",
      signature = "study_metrics <- function(rc, period, workbook = NULL) {",
      label_value = "paste(period$label, is.null(workbook)),",
      expected = "Reporting period: June 2026 FALSE"
    ),
    list(
      label = "dots only",
      signature = "study_metrics <- function(rc, period, ...) {",
      label_value = "paste(period$label, ...length()),",
      expected = "Reporting period: June 2026 0"
    )
  )

  for (case in cases) {
    study <- local_example_study()
    replace_metrics_line(study, "study_metrics <- function(rc, period) {", case$signature)
    replace_metrics_line(
      study,
      "PERIOD_LABEL = period$label,",
      paste("PERIOD_LABEL =", case$label_value)
    )

    texts <- report_texts(render_quietly(study, 6))

    expect_true(case$expected %in% texts, info = case$label)
  }
})

test_that("grw_render keeps REDCap data out of errors from study_metrics", {
  study <- local_example_study()
  replace_metrics_line(
    study,
    "study_metrics <- function(rc, period) {",
    "study_metrics <- function(rc, period, workbook) {
  stop(\"metrics failed\")"
  )

  error <- tryCatch(render_quietly(study, 6), error = identity)

  call_text <- paste(deparse(conditionCall(error)), collapse = " ")
  expect_match(conditionMessage(error), "metrics failed")
  expect_identical(call_text, "study_metrics(rc, period, workbook = workbook)")
})
