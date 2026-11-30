test = list(
  name = "q4_3",
  cases = list(
    ottr::TestCase$new(
      hidden = FALSE,
      name = NA,
      points = 0.9090909090909091,
      code = {
        tp_test <- hash(2)
        testthat::expect_equal(hash(time_plot), tp_test)
      }
    )
  )
)