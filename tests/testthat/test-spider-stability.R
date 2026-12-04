test_that("stability analysis returns expected components", {

  set.seed(123)

  X <- matrix(rnorm(200 * 6), nrow = 200, ncol = 6)
  y <- 2 * X[, 1] + X[, 2] + rnorm(200)

  result <- spider_stability(
    y = y,
    X = X,
    n_repeats = 5,
    p_max = 2,
    q = 0.5,
    seed = 123
  )

  expect_s3_class(result, "spider_stability")
  expect_true("predictor_summary" %in% names(result))
  expect_true("results" %in% names(result))
  expect_true("meta" %in% names(result))
})

test_that("selection frequencies are between zero and one", {

  set.seed(123)

  X <- matrix(rnorm(200 * 6), nrow = 200, ncol = 6)
  y <- 2 * X[, 1] + X[, 2] + rnorm(200)

  result <- spider_stability(
    y = y,
    X = X,
    n_repeats = 5,
    p_max = 2,
    q = 0.5,
    seed = 123
  )

  expect_true(
    all(result$predictor_summary$selection_frequency >= 0)
  )

  expect_true(
    all(result$predictor_summary$selection_frequency <= 1)
  )
})

test_that("stability analysis is reproducible", {

  set.seed(123)

  X <- matrix(rnorm(200 * 6), nrow = 200, ncol = 6)
  y <- 2 * X[, 1] + X[, 2] + rnorm(200)

  result1 <- spider_stability(
    y, X, n_repeats = 5, p_max = 2, seed = 123
  )

  result2 <- spider_stability(
    y, X, n_repeats = 5, p_max = 2, seed = 123
  )

  expect_equal(
    result1$predictor_summary,
    result2$predictor_summary
  )
})

test_that("stability plot method exists", {

  set.seed(123)

  X <- matrix(rnorm(200 * 6), nrow = 200, ncol = 6)
  y <- 2 * X[, 1] + X[, 2] + rnorm(200)

  result <- spider_stability(
    y = y,
    X = X,
    n_repeats = 5,
    p_max = 2,
    seed = 123
  )

  expect_s3_class(result, "spider_stability")
  expect_true(is.function(
    getS3method("plot", "spider_stability")
  ))
})

test_that("SPIDER stops when no models are retained", {
  set.seed(123)

  X <- matrix(rnorm(100 * 4), nrow = 100)
  y <- rnorm(100)

  result <- spider(
    y = y,
    X = X,
    p_max = 3,
    q = 0.01,
    seed = 123
  )

  expect_true(is.character(result$meta$stopping_reason))
  expect_length(result$meta$stopping_reason, 1)
})
