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