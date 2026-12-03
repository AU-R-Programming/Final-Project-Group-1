# spider

## Description

The spider package implements the SPIDER algorithm for candidate model selection.

The algorithm screens predictors and evaluates candidate models across different dimensions using an evaluation criterion. It identifies candidate models that meet the specified retention thresholds.

## Installation

You can install the package from GitHub using:

 Install devtools if needed
install.packages("devtools")

 Install spider from GitHub
devtools::install_github("YOUR-GITHUB-USERNAME/Final-Project-Group-1")

Replace YOUR-GITHUB-USERNAME with the GitHub username that owns the repository.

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
```
