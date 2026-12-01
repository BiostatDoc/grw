fake_records <- data.frame(record_id = c("1", "2"), score = c(10, 20))

local_redcap_credentials <- function(
  uri = "https://example.org/api/",
  token = "fake-token",
  env = parent.frame()
) {
  withr::local_envvar(REDCAP_URI = uri, REDCAP_TOKEN = token, .local_envir = env)
}

local_redcap_responses <- function(responses, env = parent.frame()) {
  calls <- new.env()
  calls$n <- 0
  calls$args <- list()
  testthat::local_mocked_bindings(
    redcap_read = function(...) {
      calls$n <- calls$n + 1
      calls$args[[calls$n]] <- list(...)
      response <- responses[[min(calls$n, length(responses))]]
      if (is.function(response)) response() else response
    },
    .package = "REDCapR",
    .env = env
  )
  calls
}

redcap_result <- function(success, data = NULL, message = "ok", status = 200L) {
  list(
    data = data,
    success = success,
    status_codes = status,
    outcome_messages = message
  )
}

success <- redcap_result(TRUE, data = fake_records)
server_error <- redcap_result(FALSE, message = "HTTP 500 server error", status = 500L)
network_error <- function() stop("Timeout was reached")
no_wait <- function(attempt) NULL

test_that("fetch_redcap returns data on first success", {
  local_redcap_credentials()
  calls <- local_redcap_responses(list(success))

  expect_no_message(result <- fetch_redcap(wait = no_wait))

  expect_s3_class(result, "tbl_df")
  expect_identical(result$record_id, c("1", "2"))
  expect_identical(calls$n, 1)
  expect_identical(calls$args[[1]]$redcap_uri, "https://example.org/api/")
  expect_identical(calls$args[[1]]$token, "fake-token")
  expect_false(calls$args[[1]]$verbose)
})

test_that("fetch_redcap retries after a failure and then succeeds", {
  cases <- list(
    list(label = "server error", first = server_error, message = "HTTP 500 server error"),
    list(label = "network error", first = network_error, message = "Timeout was reached")
  )

  for (case in cases) {
    local_redcap_credentials()
    calls <- local_redcap_responses(list(case$first, success))
    waits <- integer(0)

    expect_message(
      result <- fetch_redcap(wait = function(attempt) waits <<- c(waits, attempt)),
      regexp = paste0("attempt 1 of 5 failed: ", case$message)
    )

    expect_identical(calls$n, 2, info = case$label)
    expect_identical(waits, 1L, info = case$label)
    expect_identical(result$record_id, c("1", "2"), info = case$label)
  }
})

test_that("fetch_redcap gives up after max_attempts", {
  local_redcap_credentials()
  calls <- local_redcap_responses(list(server_error))
  waits <- integer(0)

  expect_error(
    suppressMessages(
      fetch_redcap(max_attempts = 3, wait = function(attempt) waits <<- c(waits, attempt))
    ),
    regexp = "failed after 3 attempts",
    class = "rlang_error"
  )
  expect_identical(calls$n, 3)
  expect_identical(waits, c(1L, 2L))
})

test_that("fetch_redcap rejects an invalid max_attempts", {
  local_redcap_credentials()
  calls <- local_redcap_responses(list(success))

  for (bad in list(0, -1, 1.5, NA, "3", 101, Inf, c(2, 3))) {
    expect_error(
      fetch_redcap(max_attempts = bad, wait = no_wait),
      regexp = "max_attempts",
      class = "rlang_error",
      info = paste(deparse(bad), collapse = "")
    )
  }
  expect_identical(calls$n, 0)
})

test_that("fetch_redcap errors when credentials are missing", {
  cases <- list(
    list(uri = "", token = "fake-token", missing = "REDCAP_URI"),
    list(uri = "https://example.org/api/", token = "", missing = "REDCAP_TOKEN"),
    list(uri = "https://example.org/api/", token = "   ", missing = "REDCAP_TOKEN"),
    list(uri = "  ", token = "fake-token", missing = "REDCAP_URI")
  )

  for (case in cases) {
    local_redcap_credentials(uri = case$uri, token = case$token)
    calls <- local_redcap_responses(list(success))

    expect_error(
      fetch_redcap(wait = no_wait),
      regexp = case$missing,
      class = "rlang_error"
    )
    expect_identical(calls$n, 0, info = case$missing)
  }
})

test_that("fetch_redcap reads credentials from the named variables", {
  withr::local_envvar(STUDY_URI = "https://study.example.org/api/", STUDY_TOKEN = "study-token")
  calls <- local_redcap_responses(list(success))

  fetch_redcap(uri_env = "STUDY_URI", token_env = "STUDY_TOKEN", wait = no_wait)

  expect_identical(calls$args[[1]]$redcap_uri, "https://study.example.org/api/")
  expect_identical(calls$args[[1]]$token, "study-token")
})

test_that("fetch_redcap never prints the token", {
  local_redcap_credentials()
  leaky_error <- function() stop("Bad request for token fake-token")
  local_redcap_responses(list(
    redcap_result(FALSE, message = "Rejected token fake-token", status = 403L),
    leaky_error
  ))

  messages <- character(0)
  error <- tryCatch(
    withCallingHandlers(
      fetch_redcap(max_attempts = 2, wait = no_wait),
      message = function(m) {
        messages <<- c(messages, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    ),
    error = function(e) e
  )

  expect_length(messages, 2)
  expect_false(any(grepl("fake-token", messages, fixed = TRUE)))
  expect_false(grepl("fake-token", conditionMessage(error), fixed = TRUE))
})

test_that("fetch_redcap tries once when max_attempts is 1", {
  local_redcap_credentials()
  calls <- local_redcap_responses(list(server_error))
  waits <- integer(0)

  expect_error(
    suppressMessages(
      fetch_redcap(max_attempts = 1, wait = function(attempt) waits <<- c(waits, attempt))
    ),
    regexp = "failed after 1 attempt[.]",
    class = "rlang_error"
  )
  expect_identical(calls$n, 1)
  expect_identical(waits, integer(0))
})

test_that("fetch_redcap returns an empty tibble for a project with no records", {
  local_redcap_credentials()
  local_redcap_responses(list(redcap_result(TRUE, data = data.frame())))

  result <- fetch_redcap(wait = no_wait)

  expect_s3_class(result, "tbl_df")
  expect_identical(nrow(result), 0L)
})

test_that("fetch_redcap reports failures whatever the server sends", {
  cases <- list(
    list(
      label = "cli markup in the server text",
      response = redcap_result(FALSE, message = "Bad field {x} and {.val y}"),
      message = "failed: Bad field [{]x[}] and [{][.]val y[}]"
    ),
    list(
      label = "success missing",
      response = list(data = NULL, outcome_messages = "No status"),
      message = "failed: No status"
    ),
    list(
      label = "no message",
      response = list(success = NA),
      message = "attempt 1 of 1 failed: ?$"
    )
  )

  for (case in cases) {
    local_redcap_credentials()
    local_redcap_responses(list(case$response))

    expect_message(
      expect_error(fetch_redcap(max_attempts = 1, wait = no_wait), class = "rlang_error"),
      regexp = case$message,
      info = case$label
    )
  }
})

test_that("fetch_redcap redacts the token from warnings", {
  local_redcap_credentials()
  local_redcap_responses(list(function() {
    warning("Odd reply for token fake-token")
    success
  }))

  warnings <- character(0)
  withCallingHandlers(
    fetch_redcap(wait = no_wait),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  expect_length(warnings, 1)
  expect_match(warnings, "[redacted]", fixed = TRUE)
  expect_false(grepl("fake-token", warnings, fixed = TRUE))
})

test_that("fetch_redcap asks REDCap for data access groups", {
  local_redcap_credentials()
  calls <- local_redcap_responses(list(success))

  fetch_redcap(wait = no_wait)

  expect_true(calls$args[[1]]$export_data_access_groups)
})
