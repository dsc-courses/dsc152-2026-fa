test = list(
  name = "q1_2",
  cases = list(
    ottr::TestCase$new(
      hidden = FALSE,
      name = NA,
      points = 0.9090909090909091,
      code = {
        short_ans <- hash(2)
        testthat::expect_equal(hash(shortcoming), short_ans)
      }
    )
  )
)