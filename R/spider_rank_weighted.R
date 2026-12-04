#' Rank-Weighted SPIDER Algorithm
#'
#' Applies a rank-weighted version of the SPIDER algorithm.
#' Candidate models are sampled according to their evaluation
#' ranks when the number of candidates exceeds m.
#'
#' @param y Numeric response vector.
#' @param X Numeric predictor matrix.
#' @param p_max Maximum model dimension.
#' @param q Quantile used for retention thresholds.
#' @param m Maximum number of candidates after dimension 1.
#' @param gamma Nonnegative parameter controlling rank preference.
#' @param family Currently only "gaussian" is supported.
#' @param eval_func Function used to evaluate candidate models.
#' @param seed Random seed for reproducible sampling.
#' @param quantile_type Quantile calculation type, from 1 to 9.
#' @param evaluation_budget Maximum total number of model evaluations,
#'   including singleton models.
#'
#' @return An object of class "spider_rank_weighted".
#' @export
spider_rank_weighted <- function(
    y,
    X,
    p_max,
    q,
    m = NULL,
    gamma = 1,
    family = "gaussian",
    eval_func = stats::AIC,
    seed = 123,
    quantile_type = 1,
    evaluation_budget = 16
) {   # 1. Check the inputs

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
      !is.finite(p_max) || p_max != as.integer(p_max) ||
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

  if (length(gamma) != 1 || !is.numeric(gamma) ||
      !is.finite(gamma) || gamma < 0) {
    stop("gamma must be a finite, nonnegative number.")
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
  if (length(evaluation_budget) != 1 ||
      !is.numeric(evaluation_budget) ||
      !is.finite(evaluation_budget) ||
      evaluation_budget < 1 ||
      evaluation_budget != as.integer(evaluation_budget)) {
    stop("evaluation_budget must be a positive integer.")
  }
    # 2. Prepare the predictor names and data

    p <- ncol(X)
    if (evaluation_budget < p) {
      stop("The evaluation budget is too small to evaluate all singleton predictors.")
    }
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


          # Evaluate a random subset within the remaining computational budget
          remaining_budget <- evaluation_budget - evaluation_count

          if (remaining_budget <= 0L) {
            stopping_reason <- "Computational budget exhausted."
            break
          }

          n_evaluate <- min(nrow(candidate_matrix), remaining_budget)

          if (nrow(candidate_matrix) > n_evaluate) {
            evaluation_rows <- sample(
              seq_len(nrow(candidate_matrix)),
              size = n_evaluate,
              replace = FALSE
            )

            candidate_matrix <- candidate_matrix[
              evaluation_rows, ,
              drop = FALSE
            ]
          }

          all_criteria <- numeric(nrow(candidate_matrix))

          for (i in seq_len(nrow(candidate_matrix))) {
            all_criteria[i] <- evaluate_subset(candidate_matrix[i, ])
          }

          # Apply rank-weighted candidate sampling
          if (!is.null(m) && nrow(candidate_matrix) > m) {

            valid_rows <- which(is.finite(all_criteria))

            if (length(valid_rows) == 0L) {
              group[[as.character(d)]] <-
                candidate_matrix[FALSE, , drop = FALSE]
              criteria[[as.character(d)]] <- numeric(0)
              selected_group[[as.character(d)]] <- integer(0)
              thresholds[[as.character(d)]] <- NA_real_

              completed_depth <- d
              stopping_reason <- paste(
                "No valid candidate models at dimension", d
              )
              break
            }

            ranks <- rank(
              all_criteria[valid_rows],
              ties.method = "average"
            )

            n_to_keep <- min(m, length(valid_rows))
            remaining <- seq_along(valid_rows)
            selected_rows <- integer(n_to_keep)

            for (draw in seq_len(n_to_keep)) {
              log_ranks <- log(ranks[remaining])
              weights <- exp(-gamma * (log_ranks - min(log_ranks)))

              pick <- sample.int(length(remaining), size = 1L, prob = weights)
              selected_rows[draw] <- valid_rows[remaining[pick]]
              remaining <- remaining[-pick]
            }

            candidate_matrix <- candidate_matrix[
              selected_rows, , drop = FALSE
            ]

            criteria_d <- all_criteria[selected_rows]

          } else {
            criteria_d <- all_criteria
          }
          # Retain candidates at or below the dimension-specific threshold
          valid <- is.finite(criteria_d)

          if (!any(valid)) {
            group[[as.character(d)]] <- candidate_matrix
            criteria[[as.character(d)]] <- criteria_d
            selected_group[[as.character(d)]] <- integer(0)
            thresholds[[as.character(d)]] <- NA_real_

            completed_depth <- d
            stopping_reason <- paste(
              "No valid candidate models at dimension", d
            )
            break
          }

          threshold_d <- as.numeric(
            stats::quantile(
              criteria_d[valid],
              probs = q,
              names = FALSE,
              type = quantile_type
            )
          )

          selected_d <- which(
            valid & criteria_d <= threshold_d
          )

          group[[as.character(d)]] <- candidate_matrix
          criteria[[as.character(d)]] <- criteria_d
          selected_group[[as.character(d)]] <- selected_d
          thresholds[[as.character(d)]] <- threshold_d

          completed_depth <- d
        }
      }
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
          gamma = gamma,
          family = family,
          criterion = deparse(substitute(eval_func)),
          quantile_type = quantile_type,
          seed = seed,
          seed_rule = "Seed set once before candidate sampling.",
          completed_depth = completed_depth,
          stopping_reason = stopping_reason,
          warnings = evaluation_warnings,
          variant = "Rank-weighted SPIDER",
          evaluation_count = evaluation_count,
          evaluation_budget = evaluation_budget
        )
      )

      class(result) <- c("spider_rank_weighted", "spider")
      return(result)
}


