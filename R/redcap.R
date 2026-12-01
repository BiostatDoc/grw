#' Download all records from a REDCap project
#'
#' Reads the project's API address and token from environment variables, then
#' downloads every record, with its data access group in `redcap_data_access_group`.
#' Any failed attempt is retried, waiting longer after
#' each failure. The token is replaced by `[redacted]` in messages, warnings and errors.
#'
#' @param uri_env Name of the environment variable that holds the REDCap API address.
#' @param token_env Name of the environment variable that holds the API token.
#' @param max_attempts How many times to try before giving up, from 1 to 100.
#' @param wait A function called with the attempt number after each failed attempt
#'   except the last. The default waits `2^attempt` seconds.
#'
#' @return A tibble with one row per record, event and repeat instance.
#' @export
fetch_redcap <- function(
  uri_env = "REDCAP_URI",
  token_env = "REDCAP_TOKEN",
  max_attempts = 5,
  wait = function(attempt) Sys.sleep(2^attempt)
) {
  check_whole_number(max_attempts, min = 1, max = 100)
  uri <- read_credential(uri_env)
  token <- read_credential(token_env)

  for (attempt in seq_len(max_attempts)) {
    result <- tryCatch(
      read_redacting_warnings(uri, token),
      error = function(e) list(success = FALSE, outcome_messages = conditionMessage(e))
    )
    if (isTRUE(result$success)) {
      return(tibble::as_tibble(result$data))
    }

    cli::cli_inform(
      "REDCap attempt {attempt} of {max_attempts} failed: {reason}",
      .envir = rlang::env(
        attempt = attempt,
        max_attempts = max_attempts,
        reason = redact(paste(result$outcome_messages, collapse = " "), token)
      )
    )
    if (attempt < max_attempts) {
      wait(attempt)
    }
  }

  cli::cli_abort("REDCap download failed after {max_attempts} attempt{?s}.")
}

read_redacting_warnings <- function(uri, token) {
  withCallingHandlers(
    REDCapR::redcap_read(
      redcap_uri = uri,
      token = token,
      verbose = FALSE,
      export_data_access_groups = TRUE
    ),
    warning = function(w) {
      cli::cli_warn("{text}", .envir = rlang::env(text = redact(conditionMessage(w), token)))
      invokeRestart("muffleWarning")
    }
  )
}

read_credential <- function(name, call = rlang::caller_env()) {
  value <- trimws(Sys.getenv(name))
  if (!nzchar(value)) {
    cli::cli_abort("Environment variable {.envvar {name}} is not set.", call = call)
  }
  value
}

redact <- function(text, secret) {
  gsub(secret, "[redacted]", text, fixed = TRUE)
}
