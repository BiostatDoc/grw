tag_name_pattern <- "[A-Za-z][A-Za-z0-9_]*"

tag_pattern <- paste0(
  "\\{\\{\\s*",
  tag_name_pattern, "(?:\\.", tag_name_pattern, ")?",
  "\\s*\\}\\}"
)

fill_pattern <- paste0(
  "\\{\\{\\s*",
  tag_name_pattern, "(?:\\[[^\\]{}]*\\])?(?:\\.", tag_name_pattern, ")?",
  "\\s*\\}\\}"
)

#' Find the tags in a Word document
#'
#' Lists every `{{NAME}}` and `{{TABLE.field}}` tag in the document body, after
#' joining tags that Word has split across several text runs. Spaces inside the
#' braces are ignored, and anything else inside double braces is not a tag.
#'
#' Headers, footers and footnotes are not searched. `doc` is changed in place:
#' split tags in it are joined, ready for filling.
#'
#' @param doc An `rdocx` object from [officer::read_docx()].
#'
#' @return A tibble with one row per distinct tag, in order of first appearance:
#'   `tag` (such as `"INFO_TXT_001"` or `"SAES.site"`), `table` and `field`
#'   (both `NA` for scalar tags).
#' @export
find_tags <- function(doc) {
  body <- officer::docx_body_xml(doc)
  normalize_split_tags(body)

  paragraphs <- xml2::xml_find_all(body, ".//w:p")
  texts <- vapply(paragraphs, paragraph_text, character(1))
  matches <- unlist(regmatches(texts, gregexpr(tag_pattern, texts, perl = TRUE)))
  tags <- unique(tag_name(matches))

  is_row_tag <- grepl(".", tags, fixed = TRUE)
  table <- rep(NA_character_, length(tags))
  field <- rep(NA_character_, length(tags))
  table[is_row_tag] <- sub("\\..*$", "", tags[is_row_tag])
  field[is_row_tag] <- sub("^[^.]*\\.", "", tags[is_row_tag])
  tibble::tibble(tag = tags, table = table, field = field)
}

tag_name <- function(tag_text) {
  gsub("^\\{\\{\\s*|\\s*\\}\\}$", "", tag_text)
}

paragraph_text <- function(paragraph) {
  paste(xml2::xml_text(paragraph_text_nodes(paragraph)), collapse = "")
}
