# Existing
describe('Given detect.jargon',{
  it('exist',{
    # Given
    detect.jargon |> is.null() |> expect_equal(FALSE)
  })
})

describe("Given jargon.summary", {
  it("exists", {
    f <- get0("jargon.summary", mode = "function", inherits = TRUE, ifnotfound = NULL)
    expect_false(is.null(f))
  })
})


# Availability
describe("When detect.jargon is called",{
  it("Then it returns a vector",{
    # Given
    result <- detect.jargon("Some text like C0d3 and 12345")

    # Then
    result |> is.vector() |> expect_equal(TRUE)
  })
  it("Then it returns a character vector when jargon is found",{
    # Given
    result <- detect.jargon("Another test with W3b and 9876")

    # Then
    result |> is.character() |> expect_equal(TRUE)
  })
  it("Then it returns an empty character vector when no jargon is found",{
    # Given
    result <- detect.jargon("This is a simple sentence without jargon.")

    # Then
    expect_equal(length(result), 0)
    result |> is.character() |> expect_equal(TRUE)
  })
})

describe("When out <- jargon.summary(text)", {

  it("has the expected parameters and defaults", {
    fmls <- formals(jargon.summary)
    expect_setequal(names(fmls), c("text", "min_numeric_len", "min_alnum_digits", "digits"))
    expect_equal(eval(fmls$min_numeric_len), 4L)
    expect_equal(eval(fmls$min_alnum_digits), 1L)
    expect_equal(eval(fmls$digits), 2L)
  })

  it("returns a single-length character string", {
    out <- jargon.summary("MX450 1234 plain")
    expect_true(is.character(out))
    expect_equal(length(out), 1L)
  })

  it("is valid JSON with required fields", {
    out <- jargon.summary("anything")
    js  <- jsonlite::fromJSON(out)
    expect_setequal(names(js),
      c("Total Words", "Jargon Words", "Jargon Percentage", "Jargon Words Extracted"))
    expect_true(is.numeric(js[["Total Words"]]))
    expect_true(is.numeric(js[["Jargon Words"]]))
    expect_true(is.character(js[["Jargon Percentage"]]))
    # Extracted should be a character vector (possibly length 0)
    expect_true(is.character(js[["Jargon Words Extracted"]]) || length(js[["Jargon Words Extracted"]]) == 0)
  })
})


# Functionality
describe("detect.jargon behavior", {
  it("detects alphanumeric codes with letters+digits", {
    x <- "IntelliVue MX450 patient monitor"
    expect_equal(detect.jargon(x), c("MX450"))
  })

  it("detects pure numerics with default min length (>=4)", {
    x <- "IDs 12 123 1234 12345"
    expect_equal(detect.jargon(x), c("1234", "12345"))
  })

  it("respects min_numeric_len parameter", {
    x <- "12 1234 12345"
    expect_equal(detect.jargon(x, min_numeric_len = 5), c("12345"))
  })

  it("requires at least N digits in alphanumeric tokens", {
    x <- "A1 BC2 D3E F12 G1H2"
    expect_equal(detect.jargon(x, min_alnum_digits = 2), c("F12", "G1H2"))
  })

  it("does NOT match tokens containing dashes or underscores", {
    x <- "AB-123 AB_123 MX450 1234"
    expect_equal(detect.jargon(x), c("MX450", "1234"))
  })

  it("returns empty when there is no jargon", {
    expect_equal(detect.jargon("plain words only"), character(0))
  })
})

describe("jargon.summary behavior", {

  it("computes counts and 50% correctly for 2/4 jargon tokens", {
    txt <- "MX450 1234 plain word"
    js  <- jsonlite::fromJSON(jargon.summary(txt))
    expect_equal(js[["Total Words"]], 4)
    expect_equal(js[["Jargon Words"]], 2)
    expect_equal(js[["Jargon Percentage"]], "50%")
    expect_setequal(js[["Jargon Words Extracted"]], c("MX450", "1234"))
  })

  it("respects min_numeric_len parameter", {
    txt <- "1234 12345 plain word"
    js  <- jsonlite::fromJSON(jargon.summary(txt, min_numeric_len = 5))
    expect_equal(js[["Total Words"]], 4)
    expect_equal(js[["Jargon Words"]], 1)
    expect_equal(js[["Jargon Percentage"]], "25%")
    expect_setequal(js[["Jargon Words Extracted"]], c("12345"))
  })

  it("respects min_alnum_digits parameter", {
    txt <- "A1 D12 plain word"
    js  <- jsonlite::fromJSON(jargon.summary(txt, min_alnum_digits = 2))
    expect_equal(js[["Total Words"]], 4)
    expect_equal(js[["Jargon Words"]], 1)
    expect_equal(js[["Jargon Percentage"]], "25%")
    expect_setequal(js[["Jargon Words Extracted"]], c("D12"))
  })

  it("handles empty / no-jargon input", {
    js <- jsonlite::fromJSON(jargon.summary("plain words only"))
    expect_equal(js[["Total Words"]], 3)
    expect_equal(js[["Jargon Words"]], 0)
    expect_equal(js[["Jargon Percentage"]], "0%")
    expect_equal(length(js[["Jargon Words Extracted"]]), 0)
  })
})