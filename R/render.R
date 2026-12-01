#' Render a study's monthly report
#'
#' Fills the study's Word template for one month and saves the report. Values
#' come from the study workbook and from the study's `metrics.R`, which computes
#' them from REDCap data. Values that are new or changed since the previous
#' month's report are printed in red, and this month's values are saved as a
#' snapshot for the next comparison.
#'
#' @param study_dir The study folder. It must hold `template.docx`, `study.xlsx`
#'   and `metrics.R`.
#' @param year,month The reporting month.
#' @param redcap_data REDCap records to use instead of downloading them.
#' @param output Where to save the report. The default is
#'   `<study_dir>/output/<study folder name>_YYYY-MM.docx`.
#' @param uri_env,token_env Names of the environment variables that hold the
#'   REDCap address and token. When REDCap is downloaded, a `.Renviron` file in
#'   `study_dir` is read for this run only.
#'
#' @return The path of the saved report, invisibly.
#' @export
grw_render <- function(
  study_dir,
  year,
  month,
  redcap_data = NULL,
  output = NULL,
  uri_env = "REDCAP_URI",
  token_env = "REDCAP_TOKEN"
) {
  period <- report_period(year, month)
  check_study_folder(study_dir)
  output <- check_output(output %||% default_output(study_dir, period), study_dir)
  workbook <- read_study_workbook(file.path(study_dir, "study.xlsx"))
  study_metrics <- load_study_metrics(study_dir)
  rc <- redcap_data %||% fetch_study_redcap(study_dir, uri_env, token_env)
  metrics <- run_study_metrics(study_metrics, rc, period, workbook$ae_body_system)

  values <- merge_with_warning(workbook$values, metrics$values, "value")
  tables <- merge_with_warning(workbook$tables, metrics$tables, "table")
  date_format <- values[["date_format"]] %||% "%d %b %Y"
  values[["date_format"]] <- NULL

  doc <- officer::read_docx(file.path(study_dir, "template.docx"))
  body <- officer::docx_body_xml(doc)
  row_values <- expand_repeating_rows(body, tables, date_format)
  scalar_tags <- check_template_tags(doc, values, workbook$colors)

  formatted <- vapply(values[scalar_tags], \(x) format_value(x, date_format), character(1))
  all_values <- c(purrr::set_names(formatted, scalar_tags), row_values)
  snapshots <- file.path(study_dir, "snapshots")
  red <- flag_red(all_values, read_previous_snapshot(snapshots, period), workbook$colors)

  fill_tags(body, all_values, red)
  print(doc, target = output)
  write_snapshot(all_values, snapshots, period)

  cli::cli_inform(c(
    "v" = "Wrote {.file {output}}.",
    "i" = "{sum(red)} value{?s} in red."
  ))
  invisible(output)
}

merge_with_warning <- function(from_workbook, from_metrics, what) {
  overlap <- intersect(names(from_workbook), names(from_metrics))
  if (length(overlap) > 0) {
    cli::cli_warn(
      "{.file metrics.R} replaces workbook {what}{cli::qty(length(overlap))}{?s} {.val {overlap}}."
    )
  }
  from_workbook[names(from_metrics)] <- from_metrics
  from_workbook
}

check_template_tags <- function(doc, values, colors, call = rlang::caller_env()) {
  tags <- find_tags(doc)
  row_tags <- tags$tag[!is.na(tags$table)]
  if (length(row_tags) > 0) {
    cli::cli_abort(
      c(
        paste(
          "The template has {cli::qty(length(row_tags))}row tag{?s}",
          "outside a table row: {.val {row_tags}}."
        ),
        "i" = "Put {.code {{{{TABLE.field}}}}} tags in a table row so the row can repeat."
      ),
      call = call
    )
  }

  scalar_tags <- tags$tag
  missing <- setdiff(scalar_tags, names(values))
  if (length(missing) > 0) {
    cli::cli_abort(
      c(
        "The template has {cli::qty(length(missing))}tag{?s} with no value: {.val {missing}}.",
        "i" = paste(
          "Add {cli::qty(length(missing))}{?it/them} to the {.field values} sheet of",
          "{.file study.xlsx}, or return {cli::qty(length(missing))}{?it/them}",
          "from {.file metrics.R}."
        )
      ),
      call = call
    )
  }

  color_only <- names(values)[vapply(values, \(x) length(x) == 1 && is.na(x), logical(1))]
  color_only <- intersect(color_only, names(colors))
  unused <- setdiff(names(values), c(scalar_tags, color_only))
  if (length(unused) > 0) {
    cli::cli_warn("No template tag uses {cli::qty(length(unused))}value{?s} {.val {unused}}.")
  }
  scalar_tags
}
