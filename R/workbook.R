#' Read a study workbook
#'
#' Reads the Excel workbook that holds every report value not computed from REDCap.
#'
#' The workbook has these sheets:
#' * `values` (required): columns `key`, `value` and optionally `color`
#'   (blank, `"always"` or `"never"`). Dates stay dates, `TRUE`/`FALSE` stay
#'   logical, whole numbers stay numeric, and everything else becomes text. A
#'   typed `\n` in text becomes a line break.
#' * `ae_body_system` (optional): columns `ae_key`, `body_system` and
#'   `preferred_term`.
#' * Any other sheet is a repeating table named by its sheet. It needs a
#'   unique, non-blank `.key` column.
#' * Sheets whose names start with `_` are ignored.
#'
#' @param path Path to the `.xlsx` file.
#'
#' @return A list with `values` (named list), `colors` (named character
#'   vector), `tables` (named list of tibbles) and `ae_body_system` (tibble).
#' @export
read_study_workbook <- function(path) {
  if (!file.exists(path)) {
    cli::cli_abort("Study workbook {.file {path}} does not exist.")
  }

  sheets <- readxl::excel_sheets(path)
  if (!"values" %in% sheets) {
    cli::cli_abort("Study workbook {.file {path}} has no {.val values} sheet.")
  }

  call <- rlang::current_env()
  values_sheet <- read_values_sheet(path, call)
  table_sheets <- setdiff(sheets, c("values", "ae_body_system"))
  table_sheets <- table_sheets[!startsWith(table_sheets, "_")]
  tables <- lapply(table_sheets, \(sheet) read_table_sheet(path, sheet, call))

  list(
    values = values_sheet$values,
    colors = values_sheet$colors,
    tables = purrr::set_names(tables, table_sheets),
    ae_body_system = read_ae_body_system(path, sheets, call)
  )
}

read_values_sheet <- function(path, call) {
  raw <- readxl::read_excel(path, sheet = "values", col_types = "list")
  check_columns(raw, c("key", "value"), "values", call)

  keys <- purrr::map_chr(raw$key, cell_to_key)
  check_keys(keys, "values", "key", call)

  values <- purrr::set_names(purrr::map(raw$value, convert_value_cell), keys)
  colors <- if ("color" %in% names(raw)) read_colors(raw$color, keys, call) else empty_colors()

  list(values = values, colors = colors)
}

read_colors <- function(cells, keys, call) {
  colors <- purrr::map_chr(cells, cell_to_key)
  bad <- !is.na(colors) & !colors %in% c("always", "never")
  if (any(bad)) {
    cli::cli_abort(c(
      "Sheet {.val values} has colors other than {.val always} or {.val never}.",
      "x" = "Keys: {.val {keys[bad]}}."
    ), call = call)
  }
  keep <- !is.na(colors)
  purrr::set_names(colors[keep], keys[keep])
}

empty_colors <- function() {
  purrr::set_names(character(0), character(0))
}

read_table_sheet <- function(path, sheet, call) {
  table <- readxl::read_excel(path, sheet = sheet)
  check_columns(table, ".key", sheet, call)

  table[] <- purrr::map(table, convert_table_column)
  table$.key <- format_value(table$.key)
  table$.key[table$.key == ""] <- NA_character_
  check_keys(table$.key, sheet, ".key", call)
  tibble::as_tibble(table)
}

read_ae_body_system <- function(path, sheets, call) {
  columns <- c("ae_key", "body_system", "preferred_term")
  if (!"ae_body_system" %in% sheets) {
    return(tibble::as_tibble(purrr::set_names(rep(list(character(0)), 3), columns)))
  }

  table <- readxl::read_excel(path, sheet = "ae_body_system", col_types = "text")
  check_columns(table, columns, "ae_body_system", call)
  tibble::as_tibble(table[columns])
}

cell_to_key <- function(cell) {
  if (is.null(cell) || length(cell) == 0 || is.na(cell)) {
    return(NA_character_)
  }
  key <- trimws(format_value(cell))
  if (key == "") NA_character_ else key
}

convert_value_cell <- function(cell) {
  if (is.null(cell) || length(cell) == 0 || (is.atomic(cell) && is.na(cell))) {
    return(NA)
  }
  if (inherits(cell, "POSIXt")) {
    return(as.Date(cell, tz = "UTC"))
  }
  if (is.logical(cell)) {
    return(cell)
  }
  if (is.numeric(cell) && cell == round(cell)) {
    return(cell)
  }
  gsub("\\n", "\n", as.character(cell), fixed = TRUE)
}

convert_table_column <- function(column) {
  if (inherits(column, "POSIXt")) {
    return(as.Date(column, tz = "UTC"))
  }
  if (is.character(column)) {
    return(gsub("\\n", "\n", column, fixed = TRUE))
  }
  column
}
