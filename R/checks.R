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
