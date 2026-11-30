test = list(
  name = "q3_5_2",
  cases = list(
    ottr::TestCase$new(
      hidden = FALSE,
      name = NA,
      points = 0.9090909090909091,
      code = {
        testthat::expect_equal(hash(ind_cond), hash(1))
      }
    )
  )
)