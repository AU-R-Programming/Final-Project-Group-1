# Compare baseline and rank-weighted SPIDER

set.seed(2026)

# Generate simulated data
n <- 200
p <- 10

X <- matrix(rnorm(n * p), nrow = n, ncol = p)

y <- 3 * X[, 1] -
  2 * X[, 3] +
  1.5 * X[, 5] +
  rnorm(n)

# Set common algorithm settings
common_settings <- list(
  y = y,
  X = X,
  p_max = 3,
  q = 0.5,
  seed = 2026
)

# Run baseline SPIDER
baseline_result <- do.call(
  spider,
  c(common_settings, list(m = 3))
)

# Run rank-weighted SPIDER
rank_weighted_result <- do.call(
  spider_rank_weighted,
  c(common_settings, list(
    m = 3,
    gamma = 1,
    evaluation_budget = 16
  ))
)

# Display results
print(baseline_result)
print(rank_weighted_result)

# Compare actual model evaluations
baseline_evaluations <-
  baseline_result$meta$evaluation_count

rank_weighted_evaluations <-
  rank_weighted_result$meta$evaluation_count

comparison <- data.frame(
  method = c("Baseline", "Rank-weighted"),
  model_evaluations = c(
    baseline_evaluations,
    rank_weighted_evaluations
  )
)

print(comparison)
