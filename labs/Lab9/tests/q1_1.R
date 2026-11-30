test = list(
  name = "q1_1",
  cases = list(
    ottr::TestCase$new(
      hidden = FALSE,
      name = NA,
      points = 0.9090909090909091,
      code = {
        goal_ans <- hash(4)
        testthat::expect_equal(hash(goal), goal_ans)
      }
    )
  )
)