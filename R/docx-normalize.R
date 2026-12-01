normalize_split_tags <- function(body_xml) {
  for (paragraph in xml2::xml_find_all(body_xml, ".//w:p")) {
    while (join_first_split_tag(paragraph)) {
      next
    }
  }
  invisible(body_xml)
}

join_first_split_tag <- function(paragraph) {
  pieces <- paragraph_text_nodes(paragraph)
  if (length(pieces) < 2) {
    return(FALSE)
  }

  texts <- xml2::xml_text(pieces)
  full <- paste(texts, collapse = "")
  found <- gregexpr(fill_pattern, full, perl = TRUE)[[1]]
  if (found[[1]] == -1) {
    return(FALSE)
  }

  ends <- cumsum(nchar(texts))
  starts <- ends - nchar(texts) + 1
  tag_ends <- found + attr(found, "match.length") - 1
  for (i in seq_along(found)) {
    first <- which(starts <= found[[i]] & ends >= found[[i]])[[1]]
    last <- which(starts <= tag_ends[[i]] & ends >= tag_ends[[i]])[[1]]
    if (first != last) {
      set_piece_text(pieces[[first]], substr(full, starts[[first]], tag_ends[[i]]))
      for (j in seq(first + 1, last)) {
        remainder <- if (j == last) substr(full, tag_ends[[i]] + 1, ends[[last]]) else ""
        set_piece_text(pieces[[j]], remainder)
      }
      return(TRUE)
    }
  }
  FALSE
}

paragraph_text_nodes <- function(paragraph) {
  depth <- xml2::xml_find_num(paragraph, "count(ancestor-or-self::w:p)")
  pieces <- xml2::xml_find_all(paragraph, ".//w:t")
  own <- vapply(
    pieces,
    \(piece) xml2::xml_find_num(piece, "count(ancestor::w:p)") == depth,
    logical(1)
  )
  pieces[own]
}

set_piece_text <- function(piece, text) {
  if (nzchar(text)) {
    xml2::xml_text(piece) <- text
    xml2::xml_set_attr(piece, "xml:space", "preserve")
    return(invisible(piece))
  }

  run <- xml2::xml_parent(piece)
  xml2::xml_remove(piece)
  if (length(xml2::xml_find_all(run, "*[not(self::w:rPr)]")) == 0) {
    xml2::xml_remove(run)
  }
  invisible(run)
}
