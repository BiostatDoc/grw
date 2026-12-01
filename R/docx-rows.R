expand_repeating_rows <- function(body_xml, tables, date_format = "%d %b %Y") {
  normalize_split_tags(body_xml)
  values <- purrr::set_names(character(0), character(0))

  while (!is.null(row <- next_template_row(body_xml))) {
    row_tags <- row_tag_names(row)
    table_id <- check_row_tags(row_tags, tables)
    data <- tables[[table_id]]
    keys <- format_value(data$.key)
    fields <- unique(tag_field(row_tags))

    if (nrow(data) == 0) {
      copy <- xml2::xml_add_sibling(row, row, .where = "after", .copy = TRUE)
      rewrite_row_tags(copy, table_id, \(field) "")
    }
    anchor <- row
    for (i in seq_len(nrow(data))) {
      anchor <- xml2::xml_add_sibling(anchor, row, .where = "after", .copy = TRUE)
      rewrite_row_tags(anchor, table_id, \(field) expanded_tag(table_id, keys[[i]], field))
      cells <- purrr::map_chr(fields, \(field) format_value(data[[field]][i], date_format))
      values <- c(values, purrr::set_names(cells, paste0(table_id, "[", keys[[i]], "].", fields)))
    }
    xml2::xml_remove(row)
  }
  invisible(values[!duplicated(names(values))])
}

next_template_row <- function(body_xml) {
  for (row in xml2::xml_find_all(body_xml, ".//w:tr")) {
    if (length(row_tag_names(row)) > 0) {
      return(row)
    }
  }
  NULL
}

row_text_nodes <- function(row) {
  depth <- xml2::xml_find_num(row, "count(ancestor-or-self::w:tr)")
  pieces <- xml2::xml_find_all(row, ".//w:t")
  own <- vapply(
    pieces,
    \(piece) xml2::xml_find_num(piece, "count(ancestor::w:tr)") == depth,
    logical(1)
  )
  pieces[own]
}

row_tag_names <- function(row) {
  texts <- xml2::xml_text(row_text_nodes(row))
  tags <- tag_name(unlist(regmatches(texts, gregexpr(tag_pattern, texts, perl = TRUE))))
  unique(tags[grepl(".", tags, fixed = TRUE)])
}

tag_table <- function(tags) {
  sub("\\..*$", "", tags)
}

tag_field <- function(tags) {
  sub("^[^.]*\\.", "", tags)
}

check_row_tags <- function(row_tags, tables, call = rlang::caller_env()) {
  table_ids <- unique(tag_table(row_tags))
  if (length(table_ids) > 1) {
    cli::cli_abort(
      c(
        "A table row mixes tags from several tables: {.val {row_tags}}.",
        "i" = "Put each table's tags in a row of their own."
      ),
      call = call
    )
  }
  if (!table_ids %in% names(tables)) {
    cli::cli_abort(
      c(
        paste(
          "The template has a repeating row for table {.val {table_ids}},",
          "but there is no such table."
        ),
        "i" = "Add a workbook sheet or a {.file metrics.R} table named {.val {table_ids}}."
      ),
      call = call
    )
  }

  data <- tables[[table_ids]]
  missing <- setdiff(c(".key", tag_field(row_tags)), names(data))
  if (length(missing) > 0) {
    cli::cli_abort(
      "Table {.val {table_ids}} has no {cli::qty(length(missing))}column{?s} {.field {missing}}.",
      call = call
    )
  }
  check_row_keys(format_value(data$.key), table_ids, call)
  table_ids
}

check_row_keys <- function(keys, table_id, call) {
  blank <- which(keys == "")
  if (length(blank) > 0) {
    cli::cli_abort(
      paste(
        "Table {.val {table_id}} has a blank {.field .key}",
        "in {cli::qty(length(blank))}row{?s} {blank}."
      ),
      call = call
    )
  }
  duplicates <- unique(keys[duplicated(keys)])
  if (length(duplicates) > 0) {
    cli::cli_abort(
      "Table {.val {table_id}} has duplicate {.field .key} value{?s} {.val {duplicates}}.",
      call = call
    )
  }
  bad <- keys[grepl("[]{}]", keys)]
  if (length(bad) > 0) {
    cli::cli_abort(
      c(
        paste(
          "Table {.val {table_id}} has {cli::qty(length(bad))}{?a key/keys}",
          "that can't be used: {.val {bad}}."
        ),
        "i" = "A {.field .key} can't contain {.val {c(']', '{', '}')}}."
      ),
      call = call
    )
  }
}

rewrite_row_tags <- function(row, table_id, replacement) {
  for (piece in row_text_nodes(row)) {
    text <- xml2::xml_text(piece)
    found <- gregexpr(tag_pattern, text, perl = TRUE)
    tags <- regmatches(text, found)[[1]]
    if (length(tags) == 0) {
      next
    }
    names <- tag_name(tags)
    in_table <- tag_table(names) == table_id & grepl(".", names, fixed = TRUE)
    tags[in_table] <- vapply(tag_field(names[in_table]), replacement, character(1))
    regmatches(text, found) <- list(tags)
    xml2::xml_text(piece) <- text
  }
  invisible(row)
}

expanded_tag <- function(table_id, key, field) {
  paste0("{{", table_id, "[", key, "].", field, "}}")
}
