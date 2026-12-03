#' Print a SPIDER result
#'
#' Displays a brief overview of a SPIDER model-search result.
#'
#' @param x An object of class "spider".
#' @param ... Additional arguments (not currently used).
#'
#' @return Invisibly returns the original object.
#' @method print spider
#' @export
print.spider <- function(x, ...) {

  cat("SPIDER Model Search\n")
  cat("-------------------\n")

  cat("Maximum dimension:", x$meta$p_max, "\n")
  cat("Completed dimension:", x$meta$completed_depth, "\n")
  cat("Retention fraction:", x$meta$q, "\n")
  cat("Screening predictors:", length(x$id_screening), "\n")

  cat("\nModels by dimension:\n")

  for (d in seq_len(x$meta$completed_depth)) {

    evaluated <- nrow(x$group[[d]])

    retained <- length(x$selected_group[[d]])

    cat(
      "Dimension", d, ":",
      evaluated, "evaluated,",
      retained, "retained\n"
    )
  }

  cat("\nStopping reason:", x$meta$stopping_reason, "\n")

  invisible(x)
}

#' Summarize a SPIDER result
#'
#' Creates a dimension-by-dimension summary of evaluated
#' and retained models.
#'
#' @param object An object of class "spider".
#' @param ... Additional arguments (not currently used).
#'
#' @return An object containing a dimension summary and
#'   the algorithm metadata.
#' @method summary spider
#' @export
summary.spider <- function(object, ...) {

  completed <- object$meta$completed_depth

  dimension_summary <- data.frame(
    dimension = seq_len(completed),
    evaluated = integer(completed),
    retained = integer(completed),
    best_criterion = numeric(completed),
    threshold = numeric(completed)
  )

  for (d in seq_len(completed)) {

    scores <- object$criteria[[d]]

    valid_scores <- scores[is.finite(scores)]

    dimension_summary$evaluated[d] <-
      nrow(object$group[[d]])

    dimension_summary$retained[d] <-
      length(object$selected_group[[d]])

    dimension_summary$best_criterion[d] <-
      if (length(valid_scores) > 0) {
        min(valid_scores)
      } else {
        NA_real_
      }

    dimension_summary$threshold[d] <-
      object$thresholds[[d]]
  }

  result <- list(
    dimension_summary = dimension_summary,
    meta = object$meta
  )

  class(result) <- "summary.spider"

  result
}

#' Print a SPIDER summary
#'
#' @param x A summary of a SPIDER result.
#' @param ... Additional arguments (not currently used).
#'
#' @return Invisibly returns the summary object.
#' @method print summary.spider
#' @export
print.summary.spider <- function(x, ...) {

  cat("SPIDER Summary\n")
  cat("--------------\n\n")

  print(x$dimension_summary, row.names = FALSE)

  cat("\nStopping reason:", x$meta$stopping_reason, "\n")

  invisible(x)
}


#' Plot a SPIDER result
#'
#' Displays the evaluation criteria for candidate models
#' across dimensions.
#'
#' @param x An object of class "spider".
#' @param ... Additional graphical arguments.
#'
#' @return Invisibly returns the original object.
#' @method plot spider
#' @export
plot.spider <- function(x, ...) {

  completed <- x$meta$completed_depth

  plot_data <- lapply(seq_len(completed), function(d) {
    data.frame(
      dimension = d,
      criterion = x$criteria[[d]]
    )
  })

  plot_data <- do.call(rbind, plot_data)

  plot(
    plot_data$dimension,
    plot_data$criterion,
    xlab = "Model Dimension",
    ylab = "Evaluation Criterion",
    main = "SPIDER Model Search",
    xaxt = "n",
    ...
  )

  graphics::axis(1, at = seq_len(completed))

  invisible(x)
}


#' Extract evaluated SPIDER models
#'
#' Creates a tidy data frame containing every evaluated
#' candidate model, its criterion, and whether it was retained.
#'
#' @param x An object of class "spider".
#'
#' @return A data frame with dimension, predictors,
#'   criterion, selected, and model_key columns.
#'
#' @examples
#' X <- matrix(rnorm(100 * 4), nrow = 100)
#' y <- rnorm(100)
#' result <- spider(y, X, p_max = 2, q = 0.5)
#' extract_models(result)
#'
#' @export
extract_models <- function(x) {

  if (!inherits(x, "spider")) {
    stop("x must be an object of class 'spider'.")
  }

  completed <- x$meta$completed_depth

  model_list <- vector("list", completed)

  for (d in seq_len(completed)) {

    models <- x$group[[d]]
    scores <- x$criteria[[d]]
    selected <- x$selected_group[[d]]

    model_list[[d]] <- data.frame(
      dimension = rep(d, nrow(models)),
      predictors = apply(models, 1, paste, collapse = ","),
      criterion = scores,
      selected = seq_len(nrow(models)) %in% selected,
      model_key = apply(models, 1, paste, collapse = "-")
    )
  }

  result <- do.call(rbind, model_list)
  rownames(result) <- NULL
  result
}
