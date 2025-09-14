#' Detect jargon-like tokens in text
#'
#' Finds tokens that look like model codes or IDs:
#' (a) **alphanumeric** words that contain at least one letter and at
#'     least `min_alnum_digits` digits (e.g., `"MX450"`, `"AB12"`), and
#' (b) **numeric-only** sequences of at least `min_numeric_len` digits
#'     that are **not** directly attached to letters/digits/underscores
#'     (e.g., `"1234"` in `"see 1234"`; but not inside `"AB1234"` or `"AB_1234"`).
#'
#' @param text Character scalar. Input text to scan.
#' @param min_numeric_len Integer. Minimum length for pure-numeric matches. Default `4`.
#' @param min_alnum_digits Integer. Minimum count of digits required inside an alphanumeric token. Default `1`.
#'
#' @return Character vector of matched tokens (possibly `character(0)` if none).
#'
#' @examples
#' detect.jargon("The IntelliVue MX450 uses module 1234 and option AB12.")
#' #> [1] "MX450" "1234"  "AB12"
#'
#' # Require at least 2 digits inside alphanumeric tokens:
#' detect.jargon("A1 B2 C34", min_alnum_digits = 2)
#' #> [1] "C34"
#'
#' # Longer numerics only:
#' detect.jargon("12 1234 12345", min_numeric_len = 5)
#' #> [1] "12345"
#'
#' @seealso [jargon.summary()]
#' @export
#' @importFrom stringr str_extract_all

detect.jargon <- \(text, min_numeric_len = 4, min_alnum_digits = 1) {
  alnum   <- paste0("(?=[A-Za-z0-9]*[A-Za-z])",
                    "(?=(?:[A-Za-z0-9]*\\d){", min_alnum_digits, ",})",
                    "[A-Za-z0-9]+")
  numeric <- paste0("(?<![A-Za-z0-9_])\\d{", min_numeric_len, ",}(?![A-Za-z0-9_])")
  pattern <- paste0("\\b(?:", alnum, ")\\b|", numeric)
  
  str_extract_all(text, pattern) |>
    unlist()
}


#' Summarize jargon share as JSON
#'
#' Computes summary stats for jargon-looking tokens in `text`:
#' total token count, jargon token count, percentage, and the list of
#' extracted tokens. Returns a pretty-printed JSON string with fields:
#' `"Total Words"`, `"Jargon Words"`, `"Jargon Percentage"`,
#' and `"Jargon Words Extracted"`.
#'
#' Tokenization for `"Total Words"` uses simple `[A-Za-z0-9]+` word chunks.
#' Extraction delegates to [detect.jargon()] with the same thresholds.
#'
#' @param text Character scalar. Input text to summarize.
#' @param min_numeric_len Integer. Minimum length for pure-numeric matches. Default `4`.
#' @param min_alnum_digits Integer. Minimum count of digits required inside an alphanumeric token. Default `1`.
#' @param digits Integer. Rounding for the percentage string. Default `2`.
#'
#' @return A single JSON string (length-1 character vector) containing the summary.
#'
#' @examples
#' txt <- "MX450 patient monitor, code 1234; variant AB12."
#' cat(jargon.summary(txt))
#'
#' # Tighten thresholds:
#' cat(jargon.summary(txt, min_numeric_len = 5, min_alnum_digits = 2))
#'
#' @seealso [detect.jargon()]
#' @export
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