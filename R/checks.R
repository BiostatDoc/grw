check_whole_number <- function(
  x,
  min,
  max,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  is_whole <- is.numeric(x) && length(x) == 1 && is.finite(x) && x == round(x)
  if (!is_whole) {
    cli::cli_abort("{.arg {arg}} must be a single whole number.", call = call)
  }
  if (x < min || x > max) {
    cli::cli_abort("{.arg {arg}} must be between {min} and {max}, not {x}.", call = call)
  }
  invisible(x)
}

check_columns <- function(table, required, sheet, call = rlang::caller_env()) {
  missing <- setdiff(required, names(table))
  if (length(missing) > 0) {
    cli::cli_abort(
      "Sheet {.val {sheet}} is missing {cli::qty(length(missing))}column{?s} {.val {missing}}.",
      call = call
    )
  }
}

check_keys <- function(keys, sheet, column, call = rlang::caller_env()) {
  blank_rows <- which(is.na(keys)) + 1
  if (length(blank_rows) > 0) {
    cli::cli_abort(
      paste(
        "Sheet {.val {sheet}} has a blank {.field {column}}",
        "in {cli::qty(length(blank_rows))}row{?s} {blank_rows}."
      ),
      call = call
    )
  }
  duplicated_keys <- unique(keys[duplicated(keys)])
  if (length(duplicated_keys) > 0) {
    cli::cli_abort(
      paste(
        "Sheet {.val {sheet}} has duplicate {.field {column}}",
        "{cli::qty(length(duplicated_keys))}value{?s} {.val {duplicated_keys}}."
      ),
      call = call
    )
  }
}

check_period <- function(
  period,
  arg = rlang::caller_arg(period),
  call = rlang::caller_env()
) {
  if (!inherits(period, "grw_period")) {
    cli::cli_abort(
      "{.arg {arg}} must be a {.cls grw_period} from {.fn report_period}.",
      call = call
    )
  }
}

check_named_values <- function(
  values,
  arg = rlang::caller_arg(values),
  call = rlang::caller_env()
) {
  tags <- names(values)
  named <- !is.null(tags) && !anyNA(tags) && all(tags != "") && anyDuplicated(tags) == 0
  if (!is.character(values) || !named) {
    cli::cli_abort(
      "{.arg {arg}} must be a character vector with a unique, non-blank name for every value.",
      call = call
    )
  }
}
