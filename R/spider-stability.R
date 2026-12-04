#' Stability Analysis for SPIDER
#'
#' Repeatedly applies the SPIDER algorithm to random
#' subsamples of the observations to measure how consistently
#' predictors appear in retained models.
#'
#' @param y Numeric response vector.
#' @param X Numeric predictor matrix.
#' @param n_repeats Number of repeated SPIDER runs.
#' @param sample_prop Proportion of observations used in
#'   each subsample.
#' @param p_max Maximum model dimension.
#' @param q Quantile used for model retention.
#' @param m Optional maximum number of candidate models.
#' @param seed Random seed for reproducibility.
#'
#' @return A list containing predictor selection frequencies
#'   and the results from each repeated SPIDER run.
#'
#' @export
spider_stability <- function(
    y,
    X,
    n_repeats = 20,
    sample_prop = 0.8,
    p_max = 3,
    q = 0.5,
    m = NULL,
    seed = 123
    ) {

      # Validate inputs
      if (!is.numeric(y) || !is.matrix(X) || !is.numeric(X)) {
        stop("y must be numeric and X must be a numeric matrix.")
      }

      if (length(y) != nrow(X)) {
        stop("y and X must have the same number of observations.")
      }

      if (any(!is.finite(y)) || any(!is.finite(X))) {
        stop("y and X cannot contain missing or non-finite values.")
      }

      if (length(n_repeats) != 1 ||
          !is.finite(n_repeats) ||
          n_repeats < 2 ||
          n_repeats != as.integer(n_repeats)) {
        stop("n_repeats must be an integer of at least 2.")
      }

      if (length(sample_prop) != 1 ||
          !is.finite(sample_prop) ||
          sample_prop <= 0 ||
          sample_prop >= 1) {
        stop("sample_prop must be between 0 and 1.")
      }

      if (length(seed) != 1 ||
          !is.finite(seed) ||
          seed != as.integer(seed)) {
        stop("seed must be a finite integer.")
      }

      # Set seed for reproducibility
      set.seed(seed)

      n <- length(y)
      p <- ncol(X)

      # Store results from each repetition
      results <- vector("list", n_repeats)

      # Count predictor selections
      selection_counts <- integer(p)

      # Run repeated subsampling
      for (i in seq_len(n_repeats)) {

        sample_size <- floor(n * sample_prop)

        sample_rows <- sample(
          seq_len(n),
          size = sample_size,
          replace = FALSE
        )

        y_sub <- y[sample_rows]
        X_sub <- X[sample_rows, , drop = FALSE]

        # Run SPIDER on the subsample
        fit <- spider(
          y = y_sub,
          X = X_sub,
          p_max = p_max,
          q = q,
          m = m,
          seed = seed + i
        )

        results[[i]] <- fit

        # Count predictors appearing in retained models
        selected_predictors <- unique(
          unlist(
            lapply(
              seq_len(fit$meta$completed_depth),
              function(d) {
                selected_rows <- fit$selected_group[[d]]

                if (length(selected_rows) == 0) {
                  return(integer(0))
                }

                as.vector(
                  fit$group[[d]][selected_rows, , drop = FALSE]
                )
              }
            )
          )
        )

        if (length(selected_predictors) > 0) {
          selection_counts[selected_predictors] <-
            selection_counts[selected_predictors] + 1L
        }
      }

      # Calculate selection frequencies
      selection_frequency <- selection_counts / n_repeats

      predictor_names <- colnames(X)

      if (is.null(predictor_names)) {
        predictor_names <- paste0("X", seq_len(p))
      }

      predictor_summary <- data.frame(
        predictor = predictor_names,
        selection_count = selection_counts,
        selection_frequency = selection_frequency
      )

      # Return stability results
      output <- list(
        predictor_summary = predictor_summary,
        results = results,
        meta = list(
          n_repeats = n_repeats,
          sample_prop = sample_prop,
          p_max = p_max,
          q = q,
          m = m,
          seed = seed
        )
      )

      class(output) <- "spider_stability"

      output
    }

#' Plot SPIDER Predictor Stability
#'
#' Displays predictor selection frequencies from a
#' SPIDER stability analysis.
#'
#' @param x An object returned by spider_stability().
#' @param ... Additional plotting arguments.
#'
#' @return Invisibly returns the stability object.
#' @export
plot.spider_stability <- function(x, ...) {

  results <- x$predictor_summary

  graphics::barplot(
    results$selection_frequency,
    names.arg = results$predictor,
    ylim = c(0, 1),
    xlab = "Predictor",
    ylab = "Selection Frequency",
    main = "SPIDER Predictor Stability",
    ...
  )

  invisible(x)
}
