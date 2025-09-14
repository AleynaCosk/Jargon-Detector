# Existing
describe('Given detect.jargon',{
  it('exist',{
    # Given
    detect.jargon |> is.null() |> expect_equal(FALSE)
  })
})