detect.jargon <- \(text, min_numeric_len = 4, min_alnum_digits = 1) {
  alnum   <- paste0("(?=[A-Za-z0-9]*[A-Za-z])",
                    "(?=(?:[A-Za-z0-9]*\\d){", min_alnum_digits, ",})",
                    "[A-Za-z0-9]+")
  numeric <- paste0("(?<![A-Za-z0-9_])\\d{", min_numeric_len, ",}(?![A-Za-z0-9_])")
  pattern <- paste0("\\b(?:", alnum, ")\\b|", numeric)
  
  str_extract_all(text, pattern) |>
    unlist()
}

jargon.summary <- \(text, min_numeric_len = 4, min_alnum_digits = 1, digits = 2) {
  tokens <- stringr::str_extract_all(text, "\\b[A-Za-z0-9]+\\b")[[1]]
  total_words <- length(tokens)
  
  jargon_tokens <- detect.jargon(text, min_numeric_len, min_alnum_digits)
  jargon_count  <- length(jargon_tokens)
  
  pct <- if (total_words == 0) 0 else 100 * jargon_count / total_words
  
  out <- list(
    `Total Words`            = total_words,
    `Jargon Words`           = jargon_count,
    `Jargon Percentage`         = paste0(round(pct, digits), "%"),
    `Jargon Words Extracted` = unname(jargon_tokens)
  )
  
  jsonlite::toJSON(out, auto_unbox = TRUE, pretty = TRUE)
}