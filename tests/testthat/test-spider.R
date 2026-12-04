test_that("spider returns an object of class spider", {

  set.seed(123)

  X <- matrix(rnorm(200 * 5), nrow = 200, ncol = 5)
  y <- rnorm(200)

  result <- spider(y, X, p_max = 2, q = 0.5)

  expect_s3_class(result, "spider")

})


test_that("spider returns all required components", {

  set.seed(123)

  X <- matrix(rnorm(200 * 5), nrow = 200, ncol = 5)
  y <- rnorm(200)

  result <- spider(y, X, p_max = 2, q = 0.5)

  expect_s3_class(result, "spider")

  expect_named(result, c(
    "group",
    "criteria",
    "selected_group",
    "id_screening",
    "thresholds",
    "meta"
  ))

})

test_that("spider returns results for each dimension", {

  set.seed(123)

  X <- matrix(rnorm(200 * 5), nrow = 200, ncol = 5)
  y <- rnorm(200)

  result <- spider(y, X, p_max = 2, q = 0.5)

  expect_length(result$group, 2)
  expect_length(result$criteria, 2)
  expect_length(result$selected_group, 2)
  expect_length(result$thresholds, 2)

})

test_that("spider records its algorithm settings", {

  set.seed(123)

  X <- matrix(rnorm(200 * 5), nrow = 200, ncol = 5)
  y <- rnorm(200)

  result <- spider(y, X, p_max = 2, q = 0.5)

  expect_equal(result$meta$p_max, 2)
  expect_equal(result$meta$q, 0.5)
  expect_equal(result$meta$seed, 123)
  expect_equal(result$meta$family, "gaussian")

})

test_that("result lists have length p_max", {

  result <- spider(
    y = y,
    X = X,
    p_max = 3,
    q = 0.5
  )

  expect_length(result$group, 3)
  expect_length(result$criteria, 3)
  expect_length(result$selected_group, 3)
  expect_length(result$thresholds, 3)

})

test_that("candidate matrices have the correct dimensions", {

  result <- spider(y, X, p_max = 3, q = 0.5)

  for (d in seq_along(result$group)) {

    current <- result$group[[d]]

    if (is.null(current)) next

    expect_equal(ncol(current), d)

    expect_equal(
      length(result$criteria[[d]]),
      nrow(current)
    )
  }

})

test_that("candidate subsets are sorted and unique", {

  result <- spider(y, X, p_max = 3, q = 0.5)

  for (d in seq_along(result$group)) {

    current <- result$group[[d]]

    if (is.null(current)) next

    for (i in seq_len(nrow(current))) {
      expect_true(all(diff(current[i, ]) > 0))
    }

    expect_equal(
      anyDuplicated(as.data.frame(current)),
      0L
    )
  }

})

test_that("selected models satisfy their thresholds", {

  result <- spider(y, X, p_max = 3, q = 0.5)

  for (d in seq_along(result$group)) {

    current <- result$group[[d]]

    if (is.null(current)) next

    selected <- result$selected_group[[d]]

    expect_true(
      all(selected >= 1 & selected <= nrow(current))
    )

    if (length(selected) > 0) {

      expect_true(
        all(
          result$criteria[[d]][selected] <=
            result$thresholds[[d]] + 1e-8
        )
      )
    }
  }

})

test_that("every candidate has a retained parent", {

  result <- spider(y, X, p_max = 3, q = 0.5)

  for (d in 2:length(result$group)) {

    children <- result$group[[d]]

    if (is.null(children)) next

    parents <- result$group[[d - 1]]

    retained <- result$selected_group[[d - 1]]

    parent_matrix <- parents[retained, , drop = FALSE]

    parent_keys <- apply(
      parent_matrix,
      1,
      paste,
      collapse = ","
    )

    for (i in seq_len(nrow(children))) {

      child <- children[i, ]

      possible_parents <- vapply(
        seq_along(child),
        function(j) paste(child[-j], collapse = ","),
        character(1)
      )

      expect_true(
        any(possible_parents %in% parent_keys)
      )
    }
  }

})

test_that("identical seeds reproduce identical results", {

  set.seed(100)

  X_test <- matrix(rnorm(100 * 5), nrow = 100)

  y_test <- rnorm(100)

  result_1 <- spider(
    y_test, X_test,
    p_max = 2,
    q = 1,
    m = 2,
    seed = 123
  )

  result_2 <- spider(
    y_test, X_test,
    p_max = 2,
    q = 1,
    m = 2,
    seed = 123
  )

  expect_identical(result_1$group, result_2$group)

  expect_equal(result_1$criteria, result_2$criteria)

})

test_that("invalid inputs produce informative errors", {

  expect_error(
    spider(y, X, p_max = 100, q = 0.5),
    "p_max"
  )

  expect_error(
    spider(y, X, p_max = 2, q = 0),
    "q"
  )

  expect_error(
    spider(y, X, p_max = 2, q = 0.5, m = 0),
    "m"
  )

  expect_error(
    spider(y, X[-1, , drop = FALSE], p_max = 2, q = 0.5),
    "rows"
  )

})

test_that("tied criterion values are all retained", {

  constant_criterion <- function(model) {
    10
  }

  result <- spider(
    y, X,
    p_max = 1,
    q = 0.5,
    eval_func = constant_criterion
  )

  expect_equal(
    length(result$selected_group[[1]]),
    ncol(X)
  )

})

test_that("a single candidate remains a matrix", {

  result <- spider(
    y, X[, 1:2, drop = FALSE],
    p_max = 2,
    q = 1,
    m = 1
  )

  expect_true(is.matrix(result$group[[2]]))
  expect_equal(dim(result$group[[2]]), c(1, 2))

})

test_that("failed candidate evaluations preserve alignment", {

  fail_on_multiple_predictors <- function(model) {

    if (length(stats::coef(model)) > 2) {
      stop("Intentional test failure")
    }

    stats::AIC(model)
  }

  result <- spider(
    y, X,
    p_max = 2,
    q = 1,
    eval_func = fail_on_multiple_predictors
  )

  expect_equal(
    length(result$criteria[[2]]),
    nrow(result$group[[2]])
  )

  expect_true(
    length(result$meta$warnings) > 0
  )

})

test_that("print method returns the original object", {

  result <- spider(y, X, p_max = 2, q = 0.5)

  expect_output(print(result), "SPIDER Model Search")

  expect_identical(print(result), result)

})

test_that("summary method returns dimension information", {

  result <- spider(y, X, p_max = 2, q = 0.5)

  result_summary <- summary(result)

  expect_s3_class(result_summary, "summary.spider")

  expect_named(
    result_summary$dimension_summary,
    c(
      "dimension",
      "evaluated",
      "retained",
      "best_criterion",
      "threshold"
    )
  )

})

test_that("single-row matrix subsets preserve dimensions", {
  models <- matrix(
    c(1, 2, 3, 4),
    nrow = 2,
    byrow = TRUE
  )

  selected <- models[1, , drop = FALSE]

  expect_true(is.matrix(selected))
  expect_equal(dim(selected), c(1, 2))
})
