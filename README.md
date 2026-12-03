# spiderGroup1

## Description

The `spiderGroup1` package implements the SPIDER algorithm for candidate model selection.

The algorithm screens predictors and evaluates candidate models across different dimensions using an evaluation criterion. It identifies candidate models that meet the specified retention thresholds.

## Installation

You can install the package from GitHub using:

```r
# install.packages("devtools")
devtools::install_github("YOUR-GITHUB-USERNAME/Final-Project-Group-1")
```

Replace `YOUR-GITHUB-USERNAME` with the GitHub username that owns the repository.

## Usage

Load the package:

```r
library(spiderGroup1)
```

Create a response variable and predictor matrix:

```r
set.seed(123)

X <- matrix(rnorm(200 * 5), nrow = 200, ncol = 5)
y <- rnorm(200)
```

Run the SPIDER algorithm:

```r
result <- spider(y, X, p_max = 2, q = 0.5)
```

## Function Output

The `spider()` function returns an object of class `"spider"` containing:

- `group`: Candidate predictor matrices by dimension.
- `criteria`: Evaluation scores for each candidate.
- `selected_group`: Indices of retained candidates.
- `id_screening`: Predictors retained during screening.
- `thresholds`: Retention thresholds by dimension.
- `meta`: Algorithm settings and stopping information.

## Documentation

For additional information about the function and its arguments, run:

```r
?spider
```
