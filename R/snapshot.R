write_snapshot <- function(values, dir, period) {
  check_period(period)
  check_named_values(values)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  path <- snapshot_path(dir, period)

  sorted <- order(names(values), method = "radix")
  snapshot <- tibble::tibble(tag = names(values)[sorted], value = unname(values)[sorted])
  partial <- tempfile("snapshot-", tmpdir = dir, fileext = ".csv")
  on.exit(unlink(partial), add = TRUE)
  readr::write_csv(snapshot, partial, na = "")
  file.rename(partial, path)
  invisible(path)
}

read_previous_snapshot <- function(dir, period) {
  path <- snapshot_path(dir, previous_period(period))
  if (!file.exists(path)) {
    return(NULL)
  }

  snapshot <- suppressWarnings(readr::read_csv(
    path,
    col_types = readr::cols(.default = readr::col_character()),
    na = character(),
    trim_ws = FALSE,
    progress = FALSE,
    show_col_types = FALSE
  ))
  missing <- setdiff(c("tag", "value"), names(snapshot))
  if (length(missing) > 0) {
    cli::cli_abort(c(
      paste(
        "Snapshot {.file {path}} is damaged: it has no",
        "{cli::qty(length(missing))}column{?s} {.field {missing}}."
      ),
      "i" = "Snapshots are written by grw and should not be edited by hand."
    ))
  }
  duplicates <- unique(snapshot$tag[duplicated(snapshot$tag)])
  if (length(duplicates) > 0) {
    cli::cli_abort(
      paste(
        "Snapshot {.file {path}} has duplicate",
        "{cli::qty(length(duplicates))}tag{?s} {.val {duplicates}}."
      )
    )
  }
  purrr::set_names(snapshot$value, snapshot$tag)
}

flag_red <- function(current, previous, colors = character()) {
  check_named_values(current)
  current[is.na(current)] <- ""
  red <- if (is.null(previous)) {
    rep(TRUE, length(current))
  } else {
    before <- unname(previous[names(current)])
    is.na(before) | before != current
  }
  red <- red & current != ""

  override <- color_override(names(current), colors)
  red[override %in% "always"] <- TRUE
  red[override %in% "never"] <- FALSE
  purrr::set_names(red, names(current))
}

color_override <- function(tags, colors) {
  expanded <- grepl("[", tags, fixed = TRUE)
  table_ids <- sub("\\[.*$", "", tags)
  fields <- paste0(table_ids, ".", sub("^.*\\]\\.", "", tags))
  table_ids[!expanded] <- NA
  fields[!expanded] <- NA

  override <- unname(colors[tags])
  from_field <- is.na(override) & !is.na(fields)
  override[from_field] <- unname(colors[fields[from_field]])
  from_table <- is.na(override) & !is.na(table_ids)
  override[from_table] <- unname(colors[table_ids[from_table]])
  override
}

snapshot_path <- function(dir, period) {
  file.path(dir, paste0(period$id, ".csv"))
}
