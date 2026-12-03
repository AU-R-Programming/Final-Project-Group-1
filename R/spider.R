@param m Optional maximum number of candidate models
#'   evaluated at each dimension after dimension 1.
#' @param family Model family. Currently only "gaussian"
#'   is supported.
#' @param eval_func Function used to evaluate candidate
#'   models. Defaults to AIC.
#' @param seed Random seed used for reproducible sampling.
#' @param quantile_type Type of quantile calculation,
#'   from 1 to 9.
#'
#' @return A list containing candidate models, evaluation
#'   criteria, retained model indices, screening information,
#'   and thresholds.
#'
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


  # 3. Fit every one-predictor model

  group_1 <- matrix(
    seq_len(p),
    ncol = 1
  )

  criteria_1 <- numeric(p)

  for (j in seq_len(p)) {

    model_formula <- stats::reformulate(
      predictor_names[j],
      response = "y"
    )

    fitted_model <- stats::lm(
      model_formula,
      data = model_data
    )

    criteria_1[j] <- eval_func(fitted_model)
  }


  # 4. Screen predictors using the q-quantile

  threshold_1 <- as.numeric(stats::quantile(
    criteria_1,
    probs = q,
    type = quantile_type
  ))

  id_screening <- which(
    criteria_1 <= threshold_1
  )


  # Temporary output for testing this first stage

  return(list(
    group_1 = group_1,
    criteria_1 = criteria_1,
    threshold_1 = threshold_1,
    id_screening = id_screening
  ))
}

