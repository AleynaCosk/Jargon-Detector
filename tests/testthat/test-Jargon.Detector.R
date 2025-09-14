# Existing
describe('Given detect.jargon',{
  it('exist',{
    # Given
    detect.jargon |> is.null() |> expect_equal(FALSE)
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