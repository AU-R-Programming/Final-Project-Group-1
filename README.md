# spider

## Description

The spider package implements the SPIDER algorithm for candidate model selection.

The algorithm screens predictors and evaluates candidate models across different dimensions using an evaluation criterion. It identifies candidate models that meet the specified retention thresholds.

## Installation

You can install the package from GitHub using:

 Install devtools if needed
install.packages("devtools")

 Install spider from GitHub
devtools::install_github("AU-R-Programming/Final-Project-Group-1")

## Usage

Load the package:

library(spider)

Create a response variable and predictor matrix:

set.seed(123)

X <- matrix(rnorm(200 * 5), nrow = 200, ncol = 5)
y <- rnorm(200)

Run the SPIDER algorithm:

result <- spider(y, X, p_max = 2, q = 0.5)

View the results:

print(result)
summary(result)
plot(result)

Extract the candidate models:

extract_models(result)

## Function Output

The spider() function returns an object of class "spider" containing:

group: Candidate predictor sets evaluated at each dimension.

criteria: Evaluation scores corresponding to the candidate models.

selected_group: Indices of candidate models retained at each dimension.

id_screening: Predictors retained during the initial screening process.

thresholds: Retention thresholds calculated at each dimension.

meta: Algorithm settings, warnings, and stopping information.

## Documentation

For additional information about the function and its arguments, run:

?spider

Additional methods include print(), summary(), plot(), and extract_models().

## Stability Analysis (Bonus Feature)

The package includes a stability analysis feature that evaluates how consistently predictors are selected across repeated subsamples of the data.

The `spider_stability()` function repeatedly runs the SPIDER algorithm on randomly selected subsets of observations and calculates the selection frequency of each predictor.

### Example

```r
set.seed(123)

X <- matrix(rnorm(200 * 6), nrow = 200, ncol = 6)
colnames(X) <- paste0("X", 1:6)

y <- 2 * X[, 1] + 1.5 * X[, 2] + rnorm(200)

stability <- spider_stability(
  y = y,
  X = X,
  n_repeats = 20,
  sample_prop = 0.8,
  p_max = 2,
  q = 0.5,
  seed = 123
)

stability$predictor_summary

plot(stability)
```

Selection frequency measures the proportion of repeated runs in which a predictor appeared in at least one retained model. Higher frequencies indicate more consistent selection across the subsamples.

The analysis also supports reproducibility through a user-specified random seed.

