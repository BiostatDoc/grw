may <- report_period(2026, 5)
june <- report_period(2026, 6)

test_that("write_snapshot and read_previous_snapshot round-trip values", {
  dir <- withr::local_tempdir()
  values <- c(
    STUDY = "Example Trial",
    BLANK = "",
    COMMA = "A, B",
    LINES = "first\nsecond",
    ACCENT = "Café ☒",
    QUOTE = "say \"hi\"",
    SPACES = " padded ",
    TAB = "\tindented",
    DATE = " 8 June",
    "AE[ae-1].site" = "North"
  )

  path <- write_snapshot(values, dir, may)
  result <- read_previous_snapshot(dir, june)

  expect_identical(path, file.path(dir, "2026-05.csv"))
  expect_identical(result[names(values)], values)
  expect_identical(names(result), sort(names(values), method = "radix"))
})

test_that("write_snapshot creates the folder, overwrites, and returns the path invisibly", {
  dir <- file.path(withr::local_tempdir(), "snapshots", "nested")

  expect_invisible(write_snapshot(c(A = "1"), dir, june))
  write_snapshot(c(B = "2"), dir, june)

  saved <- readr::read_csv(
    file.path(dir, "2026-06.csv"),
    col_types = "cc",
    na = character(),
    progress = FALSE
  )
  expect_identical(saved$tag, "B")
  expect_identical(saved$value, "2")
})

test_that("write_snapshot writes an empty snapshot with its header", {
  dir <- withr::local_tempdir()

  write_snapshot(purrr::set_names(character(0), character(0)), dir, may)

  expect_identical(
    read_previous_snapshot(dir, june),
    purrr::set_names(character(0), character(0))
  )
})

test_that("read_previous_snapshot returns NULL when there is no earlier report", {
  dir <- withr::local_tempdir()
  write_snapshot(c(A = "1"), dir, june)

  expect_null(read_previous_snapshot(dir, june))
  expect_null(read_previous_snapshot(file.path(dir, "missing"), june))
})

test_that("read_previous_snapshot reads across the year boundary", {
  dir <- withr::local_tempdir()
  write_snapshot(c(A = "december"), dir, report_period(2025, 12))

  expect_identical(read_previous_snapshot(dir, report_period(2026, 1)), c(A = "december"))
})

test_that("flag_red marks everything red on the first report", {
  current <- c(A = "1", B = "two", C = "")

  expect_identical(flag_red(current, NULL), c(A = TRUE, B = TRUE, C = FALSE))
})

test_that("flag_red marks new and changed values", {
  previous <- c(
    SAME = "1",
    CHANGED = "old",
    GONE = "x",
    WAS_BLANK = "",
    NOW_BLANK = "y",
    CASE = "same",
    WAS_MISSING = NA
  )
  cases <- list(
    list(name = "SAME", value = "1", expected = FALSE),
    list(name = "CHANGED", value = "new", expected = TRUE),
    list(name = "NEW_TAG", value = "z", expected = TRUE),
    list(name = "WAS_BLANK", value = "filled", expected = TRUE),
    list(name = "NOW_BLANK", value = "", expected = FALSE),
    list(name = "CASE", value = "Same", expected = TRUE),
    list(name = "WAS_MISSING", value = "now", expected = TRUE),
    list(name = "NA_NOW", value = NA_character_, expected = FALSE)
  )

  for (case in cases) {
    current <- purrr::set_names(case$value, case$name)
    expect_identical(
      flag_red(current, previous),
      purrr::set_names(case$expected, case$name),
      info = case$name
    )
  }
})

test_that("flag_red never marks blank values unless forced", {
  current <- c(BLANK = "", FORCED = "")

  expect_identical(
    flag_red(current, NULL, c(FORCED = "always")),
    c(BLANK = FALSE, FORCED = TRUE)
  )
})

test_that("flag_red applies always and never overrides with tag, field and table precedence", {
  current <- c(
    PLAIN = "new",
    "AE[a].site" = "North",
    "AE[a].grade" = "3",
    "AE[b].site" = "South",
    "PDEV[p].date" = "01 Jun 2026",
    "A.B[k.x].f" = "dotted"
  )
  previous <- c(PLAIN = "old", "AE[a].site" = "North", "AE[a].grade" = "3")
  cases <- list(
    list(
      label = "no overrides",
      colors = character(),
      expected = c(TRUE, FALSE, FALSE, TRUE, TRUE, TRUE)
    ),
    list(
      label = "exact tag",
      colors = c(PLAIN = "never", "AE[a].site" = "always"),
      expected = c(FALSE, TRUE, FALSE, TRUE, TRUE, TRUE)
    ),
    list(
      label = "table",
      colors = c(AE = "always"),
      expected = c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE)
    ),
    list(
      label = "field beats table",
      colors = c(AE = "always", AE.grade = "never"),
      expected = c(TRUE, TRUE, FALSE, TRUE, TRUE, TRUE)
    ),
    list(
      label = "exact beats field",
      colors = c(AE.site = "never", "AE[b].site" = "always"),
      expected = c(TRUE, FALSE, FALSE, TRUE, TRUE, TRUE)
    ),
    list(
      label = "table never",
      colors = c(PDEV = "never"),
      expected = c(TRUE, FALSE, FALSE, TRUE, FALSE, TRUE)
    ),
    list(
      label = "dotted table and key",
      colors = c(A.B.f = "never"),
      expected = c(TRUE, FALSE, FALSE, TRUE, TRUE, FALSE)
    )
  )

  for (case in cases) {
    expect_identical(
      flag_red(current, previous, case$colors),
      purrr::set_names(case$expected, names(current)),
      info = case$label
    )
  }
})

test_that("flag_red returns an empty result for no values", {
  empty <- purrr::set_names(character(0), character(0))

  expect_identical(flag_red(empty, NULL), purrr::set_names(logical(0), character(0)))
})

test_that("read_previous_snapshot rejects a damaged snapshot", {
  cases <- list(
    list(label = "missing column", content = "tag\nA\n", message = "value"),
    list(label = "empty file", content = "", message = "tag.*value"),
    list(label = "semicolons", content = "tag;value\nA;1\n", message = "tag.*value"),
    list(label = "duplicate tags", content = "tag,value\nA,1\nA,2\n", message = "duplicate.*A")
  )

  for (case in cases) {
    dir <- withr::local_tempdir()
    writeLines(case$content, file.path(dir, "2026-05.csv"), sep = "")

    expect_error(
      read_previous_snapshot(dir, june),
      regexp = case$message,
      class = "rlang_error",
      info = case$label
    )
    expect_error(read_previous_snapshot(dir, june), regexp = "2026-05[.]csv", info = case$label)
  }
})

test_that("write_snapshot and flag_red need named character values", {
  dir <- withr::local_tempdir()
  cases <- list(
    list(label = "no names", values = c("a", "b")),
    list(label = "blank name", values = purrr::set_names(c("a", "b"), c("A", ""))),
    list(label = "NA name", values = purrr::set_names("a", NA_character_)),
    list(label = "duplicate names", values = c(A = "1", A = "2")),
    list(label = "numbers", values = c(A = 1e6))
  )

  for (case in cases) {
    expect_error(write_snapshot(case$values, dir, june), class = "rlang_error", info = case$label)
    expect_error(flag_red(case$values, NULL), class = "rlang_error", info = case$label)
  }
  expect_false(file.exists(file.path(dir, "2026-06.csv")))
})

test_that("write_snapshot leaves no partial file behind", {
  dir <- withr::local_tempdir()
  write_snapshot(c(A = "1"), dir, june)

  expect_identical(list.files(dir), "2026-06.csv")
})
