
#' Spider Algorithm for Candidate Model Selection
#'
#' Applies the SPIDER algorithm to screen predictors and
#' evaluate candidate models across different dimensions.
#'
#' @param y Response variable.
#' @param X Matrix of candidate predictors.
#' @param p_max Maximum dimension of candidate models.
#' @param q Quantile used to determine retention thresholds.
#' @param m Optional maximum number of candidate models
#'   evaluated at each dimension after dimension 1.
#' @param family Model family. Currently only "gaussian"
#'   is supported.
#' @param eval_func Function used to evaluate candidate
#'   models. Defaults to AIC.
#' @param seed Random seed used for reproducible sampling.
#' @param quantile_type Type of quantile calculation,
#'   from 1 to 9.
#'
#' @return An object of class "spider", containing:
#'   \describe{
#'     \item{group}{Candidate predictor matrices by dimension.}
#'     \item{criteria}{Evaluation scores for each candidate.}
#'     \item{selected_group}{Indices of retained candidates.}
#'     \item{id_screening}{Predictors retained during screening.}
#'     \item{thresholds}{Retention thresholds by dimension.}
#'     \item{meta}{Algorithm settings and stopping information.}
#'   }
#' @examples
#' set.seed(123)
#' X <- matrix(rnorm(200 * 5), nrow = 200, ncol = 5)
#' y <- rnorm(200)
#' result <- spider(y, X, p_max = 2, q = 0.5)
#'
#' @export

spider <- function(
    y,
    X,
    p_max,
    q,
    m = NULL,
    family = "gaussian",
    eval_func = stats::AIC,
    seed = 123,
    quantile_type = 1
) {

  # 1. Check the inputs

  if (!is.numeric(y) || !is.vector(y) || any(!is.finite(y))) {
    stop("y must be a numeric vector with finite values.")
  }

  if (!is.matrix(X) || !is.numeric(X) || any(!is.finite(X))) {
    stop("X must be a numeric matrix with finite values.")
  }

  if (nrow(X) != length(y)) {
    stop("The number of rows in X must equal the length of y.")
  }

  if (ncol(X) < 1) {
    stop("X must contain at least one predictor.")
  }

  if (length(p_max) != 1 || !is.numeric(p_max) ||
      is.na(p_max) || p_max != as.integer(p_max) ||
      p_max < 1 || p_max > ncol(X)) {
    stop("p_max must be an integer between 1 and ncol(X).")
  }

  if (length(q) != 1 || !is.numeric(q) ||
      !is.finite(q) || q <= 0 || q > 1) {
    stop("q must be greater than 0 and at most 1.")
  }

  if (!is.null(m) &&
      (length(m) != 1 || !is.numeric(m) ||
       !is.finite(m) || m < 1 ||
       m != as.integer(m))) {
    stop("m must be NULL or a positive integer.")
  }

  if (family != "gaussian") {
    stop("Currently, only the gaussian family is supported.")
  }

  if (!is.function(eval_func)) {
    stop("eval_func must be a function.")
  }

  if (length(quantile_type) != 1 ||
      !quantile_type %in% 1:9) {
    stop("quantile_type must be an integer from 1 to 9.")
  }


  # 2. Prepare the predictor names and data

  p <- ncol(X)

  predictor_names <- paste0("X", seq_len(p))
  colnames(X) <- predictor_names

  model_data <- data.frame(
    y = y,
    X,
    check.names = FALSE
  )



  # 3. Set up reproducible sampling

  set.seed(seed)

  evaluation_warnings <- character(0)
  evaluation_count <- 0L

  # Helper function to fit and evaluate one model

  evaluate_subset <- function(predictor_ids) {
    evaluation_count <<- evaluation_count + 1L
    model_formula <- stats::reformulate(
      predictor_names[predictor_ids],
      response = "y"
    )

    result <- tryCatch({

      fitted_model <- stats::lm(
        model_formula,
        data = model_data
      )

      score <- eval_func(fitted_model)

      if (length(score) != 1 ||
          !is.numeric(score) ||
          !is.finite(score)) {

        stop("Evaluation criterion must return one finite number.")
      }

      as.numeric(score)

    }, error = function(e) {

      evaluation_warnings <<- c(
        evaluation_warnings,
        conditionMessage(e)
      )

      Inf
    })

    result
  }


  # 4. Fit every one-predictor model

  group_1 <- matrix(
    seq_len(p),
    ncol = 1
  )

  storage.mode(group_1) <- "integer"

  criteria_1 <- numeric(p)

  for (j in seq_len(p)) {

    criteria_1[j] <- evaluate_subset(j)

  }


  # 5. Screen predictors using the q-quantile

  valid_1 <- is.finite(criteria_1)

  if (!any(valid_1)) {
    stop("No valid singleton models could be evaluated.")
  }

  threshold_1 <- as.numeric(stats::quantile(
    criteria_1[valid_1],
    probs = q,
    type = quantile_type
  ))

  id_screening <- which(
    valid_1 & criteria_1 <= threshold_1
  )


  # 6. Store the results from dimension 1

  dimension_names <- as.character(seq_len(p_max))

  group <- stats::setNames(vector("list", p_max), dimension_names)

  criteria <- stats::setNames(vector("list", p_max), dimension_names)

  selected_group <- stats::setNames(vector("list", p_max), dimension_names)

  thresholds <- stats::setNames(vector("list", p_max), dimension_names)

  group[["1"]] <- group_1
  criteria[["1"]] <- criteria_1

  selected_group[["1"]] <- which(
    criteria_1 <= threshold_1
  )

  thresholds[["1"]] <- threshold_1

  completed_depth <- 1L

  stopping_reason <- "Reached p_max."


  # 7. Grow models dimension by dimension

  if (p_max >= 2) {

    for (d in 2:p_max) {

      previous_group <- group[[as.character(d - 1L)]]

      previous_selected <- selected_group[[as.character(d - 1L)]]

      # Stop if there are no retained parent models

      if (length(previous_selected) == 0) {

        stopping_reason <- paste(
          "No retained parent models at dimension",
          d - 1L
        )

        break
      }


      # Generate children from retained parents

      candidate_list <- list()

      k <- 1L

      for (i in previous_selected) {

        parent <- previous_group[i, , drop = TRUE]

        for (j in id_screening) {

          if (!(j %in% parent)) {

            candidate_list[[k]] <- sort(c(parent, j))

            k <- k + 1L

          }
        }
      }


      # Stop if no candidates were generated

      if (length(candidate_list) == 0) {

        stopping_reason <- paste(
          "No valid candidates generated at dimension",
          d
        )

        break
      }


      # Combine candidates into a matrix

      candidate_matrix <- do.call(
        rbind,
        candidate_list
      )

      storage.mode(candidate_matrix) <- "integer"


      # Remove duplicate candidate models

      candidate_matrix <- unique(
        as.data.frame(candidate_matrix)
      )

      candidate_matrix <- as.matrix(candidate_matrix)

      storage.mode(candidate_matrix) <- "integer"


      # Sort candidate rows canonically

      candidate_matrix <- candidate_matrix[
        do.call(order, as.data.frame(candidate_matrix)),
        ,
        drop = FALSE
      ]


      # Apply the candidate limit m

      if (!is.null(m) && nrow(candidate_matrix) > m) {

        selected_rows <- sample(
          seq_len(nrow(candidate_matrix)),
          size = m,
          replace = FALSE
        )

        candidate_matrix <- candidate_matrix[
          selected_rows,
          ,
          drop = FALSE
        ]

      }


      # Evaluate every candidate model

      criteria_d <- numeric(nrow(candidate_matrix))

      for (i in seq_len(nrow(candidate_matrix))) {

        criteria_d[i] <- evaluate_subset(
          candidate_matrix[i, ]
        )

      }


      # Calculate the dimension-specific threshold

      valid_d <- is.finite(criteria_d)

      group[[as.character(d)]] <- candidate_matrix
      criteria[[as.character(d)]] <- criteria_d

      completed_depth <- d

      if (!any(valid_d)) {

        selected_group[[as.character(d)]] <- integer(0)
        thresholds[[as.character(d)]] <- NA_real_

        stopping_reason <- paste(
          "No valid candidate models at dimension",
          d
        )

        break
      }


      threshold_d <- as.numeric(stats::quantile(
        criteria_d[valid_d],
        probs = q,
        type = quantile_type
      ))


      # Retain candidates at or below the threshold

      selected_group[[as.character(d)]] <- which(
        criteria_d <= threshold_d
      )

      thresholds[[as.character(d)]] <- threshold_d


      # Stop if no models were retained

      if (length(selected_group[[as.character(d)]]) == 0) {

        stopping_reason <- paste(
          "No models retained at dimension",
          d
        )

        break
      }

    }
  }


  # 8. Create the final result object

  result <- list(
    group = group,
    criteria = criteria,
    selected_group = selected_group,
    id_screening = id_screening,
    thresholds = thresholds,

    meta = list(
      p_max = p_max,
      q = q,
      m = m,
      family = family,
      criterion = deparse(substitute(eval_func)),
      quantile_type = quantile_type,
      seed = seed,
      seed_rule = "Seed set once before candidate sampling.",
      completed_depth = completed_depth,
      stopping_reason = stopping_reason,
      warnings = evaluation_warnings,
      evaluation_count = evaluation_count
    )
  )

  class(result) <- "spider"

  return(result)
}
