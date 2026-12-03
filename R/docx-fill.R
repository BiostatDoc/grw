new_value_color <- "FF0000"

check_box_font <- "MS Gothic"

check_box_characters <- c(intToUtf8(0x2610L), intToUtf8(0x2612L))

properties_after_color <- c(
  "spacing", "w", "kern", "position", "sz", "szCs", "highlight", "u", "effect",
  "bdr", "shd", "fitText", "vertAlign", "rtl", "cs", "em", "lang",
  "eastAsianLayout", "specVanish", "oMath", "rPrChange"
)

fill_tags <- function(body_xml, values, red) {
  normalize_split_tags(body_xml)
  values[is.na(values)] <- ""
  for (paragraph in xml2::xml_find_all(body_xml, ".//w:p")) {
    runs <- unique(lapply(paragraph_text_nodes(paragraph), xml2::xml_parent))
    for (run in runs) {
      fill_run(run, values, red)
    }
  }
  invisible(body_xml)
}

fill_run <- function(run, values, red) {
  children <- xml2::xml_children(run)
  names <- xml2::xml_name(children)
  segments <- lapply(seq_along(children), function(i) {
    if (names[[i]] == "t") split_on_known_tags(xml2::xml_text(children[[i]]), names(values))
  })
  if (!any(vapply(segments, \(segment) any(segment$is_tag), logical(1)))) {
    return(invisible(NULL))
  }

  anchor <- run
  pending <- integer(0)
  for (i in seq_along(children)) {
    if (names[[i]] == "rPr") {
      next
    }
    if (is.null(segments[[i]]) || !any(segments[[i]]$is_tag)) {
      pending <- c(pending, i)
      next
    }
    if (length(pending) > 0) {
      anchor <- copy_run_keeping(run, anchor, children, pending)
      pending <- integer(0)
    }
    anchor <- add_segment_runs(run, anchor, segments[[i]], values, red)
  }
  if (length(pending) > 0) {
    copy_run_keeping(run, anchor, children, pending)
  }
  xml2::xml_remove(run)
  invisible(NULL)
}

add_segment_runs <- function(run, anchor, segments, values, red) {
  for (i in seq_len(nrow(segments))) {
    is_tag <- segments$is_tag[[i]]
    text <- if (is_tag) values[[segments$name[[i]]]] else segments$text[[i]]
    if (!nzchar(text)) {
      next
    }
    anchor <- add_text_run(run, anchor, text)
    if (is_tag && text %in% check_box_characters) {
      set_check_box_font(anchor)
    }
    if (is_tag && isTRUE(red[segments$name[[i]]][[1]])) {
      set_red(anchor)
    }
  }
  anchor
}

split_on_known_tags <- function(text, known) {
  plain <- data.frame(text = text, name = NA_character_, is_tag = FALSE)
  found <- gregexpr(fill_pattern, text, perl = TRUE)[[1]]
  if (found[[1]] == -1) {
    return(plain)
  }
  tags <- regmatches(text, list(found))[[1]]
  names <- tag_name(tags)
  keep <- names %in% known
  if (!any(keep)) {
    return(plain)
  }

  starts <- found[keep]
  ends <- starts + attr(found, "match.length")[keep] - 1
  between <- substring(text, c(1, ends + 1), c(starts - 1, nchar(text)))
  n <- length(starts)
  data.frame(
    text = c(rbind(between[seq_len(n)], tags[keep]), between[[n + 1]]),
    name = c(rbind(NA_character_, names[keep]), NA_character_),
    is_tag = c(rbind(FALSE, rep(TRUE, n)), FALSE)
  )
}

copy_run_keeping <- function(run, anchor, children, keep) {
  copy <- xml2::xml_add_sibling(anchor, run, .where = "after", .copy = TRUE)
  copy_children <- xml2::xml_children(copy)
  drop <- setdiff(seq_along(copy_children), c(keep, which(xml2::xml_name(children) == "rPr")))
  xml2::xml_remove(copy_children[drop])
  copy
}

add_text_run <- function(run, anchor, text) {
  new_run <- xml2::xml_add_sibling(anchor, run, .where = "after", .copy = TRUE)
  xml2::xml_remove(xml2::xml_find_all(new_run, "*[not(self::w:rPr)]"))

  text <- gsub("\r\n", "\n", text, fixed = TRUE)
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  if (endsWith(text, "\n")) {
    lines <- c(lines, "")
  }
  for (i in seq_along(lines)) {
    if (nzchar(lines[[i]])) {
      text_node <- xml2::xml_add_child(new_run, "w:t", lines[[i]])
      xml2::xml_set_attr(text_node, "xml:space", "preserve")
    }
    if (i < length(lines)) {
      xml2::xml_add_child(new_run, "w:br")
    }
  }
  new_run
}

run_properties <- function(run) {
  properties <- xml2::xml_find_first(run, "w:rPr")
  if (inherits(properties, "xml_missing")) {
    properties <- xml2::xml_add_child(run, "w:rPr", .where = 0)
  }
  properties
}

set_check_box_font <- function(run) {
  properties <- run_properties(run)
  xml2::xml_remove(xml2::xml_find_all(properties, "w:rFonts"))

  style <- xml2::xml_find_first(properties, "w:rStyle")
  fonts <- if (inherits(style, "xml_missing")) {
    xml2::xml_add_child(properties, "w:rFonts", .where = 0)
  } else {
    xml2::xml_add_sibling(style, "w:rFonts", .where = "after")
  }
  xml2::xml_set_attrs(fonts, c(
    "w:ascii" = check_box_font,
    "w:eastAsia" = check_box_font,
    "w:hAnsi" = check_box_font,
    "w:cs" = check_box_font,
    "w:hint" = "eastAsia"
  ))
  invisible(run)
}

set_red <- function(run) {
  properties <- run_properties(run)
  xml2::xml_remove(xml2::xml_find_all(properties, "w:color"))

  existing <- xml2::xml_children(properties)
  later <- which(xml2::xml_name(existing) %in% properties_after_color)
  color <- if (length(later) > 0) {
    xml2::xml_add_sibling(existing[[later[[1]]]], "w:color", .where = "before")
  } else {
    xml2::xml_add_child(properties, "w:color")
  }
  xml2::xml_set_attr(color, "w:val", new_value_color)
  invisible(run)
}
