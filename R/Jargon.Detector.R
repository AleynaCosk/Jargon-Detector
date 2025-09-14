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
  jsonlite::toJSON(list(
    `Total Words`             = 0L,
    `Jargon Words`            = 0L,
    `Jargon Percentage`       = "0%",
    `Jargon Words Extracted`  = character(0)
  ), auto_unbox = TRUE, pretty = TRUE)
}