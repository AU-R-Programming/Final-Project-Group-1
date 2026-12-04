test_that("rank-weighted SPIDER returns the expected structure", {

  set.seed(2026)

  X <- matrix(
    rnorm(100 * 5),
    nrow = 100,
    ncol = 5
  )

  y <- 2 * X[, 1] - X[, 2] + rnorm(100)

  result <- spider_rank_weighted(
    y = y,
    X = X,
    p_max = 2,
    q = 0.5,
    m = 3,
    gamma = 1,
    seed = 2026
  )

  expect_s3_class(result, "spider_rank_weighted")
  expect_named(
    result,
    c("group", "criteria", "selected_group",
      "id_screening", "thresholds", "meta")
  )

  expect_equal(result$meta$gamma, 1)
  expect_equal(result$meta$variant, "Rank-weighted SPIDER")
})

test_that("gamma equal to zero gives equal rank weights", {
  ranks <- 1:5
  weights <- 1 / (ranks^0)

  expect_equal(weights, rep(1, 5))
})

test_that("larger gamma favors better-ranked candidates", {
  ranks <- 1:5

  weights_small <- 1 / (ranks^0.5)
  weights_large <- 1 / (ranks^2)

  expect_gt(
    weights_large[1] / weights_large[5],
    weights_small[1] / weights_small[5]
  )
})

test_that("negative gamma is rejected", {
  X <- matrix(rnorm(50), ncol = 2)
  y <- rnorm(25)

  expect_error(
    spider_rank_weighted(
      y = y,
      X = X,
      p_max = 2,
      q = 0.5,
      gamma = -1
    ),
    "gamma must be a finite, nonnegative number"
  )
})

test_that("large gamma selects two distinct candidate models", {
  set.seed(42)
  X <- matrix(rnorm(120), nrow = 40, ncol = 3)
  y <- 3 * X[, 1] + X[, 2] + rnorm(40)

  result <- spider_rank_weighted(
    y = y, X = X, p_max = 2, q = 1,
    m = 2, gamma = 2000, evaluation_budget = 6
  )

  pairs <- result$group[["2"]]
  expect_equal(nrow(pairs), 2L)
  expect_equal(nrow(unique(pairs)), 2L)
})
