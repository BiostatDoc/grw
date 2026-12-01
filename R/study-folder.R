study_files <- c("template.docx", "study.xlsx", "metrics.R")

check_study_folder <- function(study_dir, call = rlang::caller_env()) {
  if (!dir.exists(study_dir)) {
    cli::cli_abort("Study folder {.file {study_dir}} does not exist.", call = call)
  }
  missing <- study_files[!file.exists(file.path(study_dir, study_files))]
  if (length(missing) > 0) {
    cli::cli_abort(
      "Study folder {.file {study_dir}} is missing {.file {missing}}.",
      call = call
    )
  }
  for (folder in c("snapshots", "output")) {
    dir.create(file.path(study_dir, folder), showWarnings = FALSE)
  }
  invisible(study_dir)
}

default_output <- function(study_dir, period) {
  name <- paste0(basename(normalizePath(study_dir)), "_", period$id, ".docx")
  file.path(study_dir, "output", name)
}

check_output <- function(output, study_dir, call = rlang::caller_env()) {
  protected <- normalizePath(file.path(study_dir, study_files), winslash = "/", mustWork = FALSE)
  target <- normalizePath(output, winslash = "/", mustWork = FALSE)
  if (tolower(target) %in% tolower(protected)) {
    cli::cli_abort(
      "The report can't be written over the study's own {.file {basename(output)}}.",
      call = call
    )
  }
  dir.create(dirname(output), recursive = TRUE, showWarnings = FALSE)
  output
}

load_study_metrics <- function(study_dir, call = rlang::caller_env()) {
  metrics_env <- new.env(parent = asNamespace("grw"))
  sys.source(file.path(study_dir, "metrics.R"), envir = metrics_env)
  if (!is.function(metrics_env$study_metrics)) {
    cli::cli_abort(
      "{.file metrics.R} in {.file {study_dir}} must define a function {.fn study_metrics}.",
      call = call
    )
  }
  metrics_env$study_metrics
}

run_study_metrics <- function(study_metrics, rc, period, workbook,
                              call = rlang::caller_env()) {
  optional <- intersect(c("ae_body_system", "workbook"), names(formals(study_metrics)))
  arguments <- rlang::syms(purrr::set_names(optional))
  metrics_call <- rlang::call2("study_metrics", quote(rc), quote(period), !!!arguments)
  scope <- rlang::env(
    study_metrics = study_metrics,
    rc = rc,
    period = period,
    ae_body_system = workbook$ae_body_system,
    workbook = workbook
  )
  check_metrics_result(eval(metrics_call, scope), call)
}

check_metrics_result <- function(result, call) {
  if (!is.list(result) || !all(names(result) %in% c("values", "tables"))) {
    cli::cli_abort(
      "{.fn study_metrics} must return a list with {.field values} and {.field tables}.",
      call = call
    )
  }
  values <- result$values %||% list()
  keys <- names(values) %||% rep("", length(values))
  not_single <- keys[lengths(values) != 1 | keys == ""]
  if (length(values) > 0 && (any(keys == "") || length(not_single) > 0)) {
    cli::cli_abort(
      c(
        "{.fn study_metrics} must return one named value per key.",
        "x" = "Check {.val {not_single}}."
      ),
      call = call
    )
  }
  result
}

fetch_study_redcap <- function(study_dir, uri_env, token_env) {
  renviron <- file.path(study_dir, ".Renviron")
  if (!file.exists(renviron)) {
    return(fetch_redcap(uri_env, token_env))
  }
  before <- Sys.getenv()
  on.exit(restore_environment(before), add = TRUE)
  readRenviron(renviron)
  fetch_redcap(uri_env, token_env)
}

restore_environment <- function(before) {
  after <- Sys.getenv()
  added <- setdiff(names(after), names(before))
  if (length(added) > 0) {
    Sys.unsetenv(added)
  }
  changed <- intersect(names(before), names(after))
  changed <- changed[before[changed] != after[changed]]
  if (length(changed) > 0) {
    do.call(Sys.setenv, as.list(before[changed]))
  }
}
