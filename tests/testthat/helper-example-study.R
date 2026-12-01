example_file <- function(name) {
  system.file("example-study", name, package = "grw", mustWork = TRUE)
}

example_redcap <- function() {
  readr::read_csv(example_file("redcap-2026-06.csv"), progress = FALSE, show_col_types = FALSE)
}

example_metrics <- function(rc, period) {
  metrics_env <- new.env(parent = asNamespace("grw"))
  sys.source(example_file("metrics.R"), envir = metrics_env)
  metrics_env$study_metrics(rc, period)
}

local_example_study <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  example <- system.file("example-study", package = "grw", mustWork = TRUE)
  files <- list.files(example, full.names = TRUE)
  file.copy(files, dir)
  dir
}
