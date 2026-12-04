# AI Usage and Links

## Sara Wright

https://chatgpt.com/g/g-p-6b10d8e1023c819195b6cd16e5cd6ae5-final-r-project/project

AI assistance was used for understanding the SPIDER algorithm specification, explaining R programming concepts and package structure, troubleshooting RStudio, GitHub, and package setup issues, developing and debugging portions of the SPIDER algorithm, understanding model screening, AIC calculations, and quantile-based retention, and reviewing code to identify potential errors.

## Fionn Mulrooney

https://chatgpt.com/share/6b130d48-9034-83e9-9db8-49e60163d0a0

https://chatgpt.com/share/6b1314f7-e428-83e9-89c9-d85cead9ee51

AI assistance was used for debugging faulty code during model development and fixing testing code to help ensure accurate results.

## AI Suggestion Examples

### Example 1: Reproducibility Testing for the Rank-Weighted Variant

ChatGPT suggested checking the reproducibility and uniqueness of models returned by `spider_rank_weighted()`.

We added a reproducible test using `set.seed(42)`, with `m = 2` and `gamma = 2000`. We expected two distinct two-predictor models. We checked that the output contained exactly two rows and that both models remained after removing duplicates. Both checks passed.

### Example 2: Stability Analysis Bonus Feature

ChatGPT suggested adding a stability analysis feature that repeatedly runs SPIDER on random subsamples of the data and calculates how frequently each predictor appears in selected models.

We implemented `spider_stability()` and a corresponding `plot.spider_stability()` method. We added tests for output structure, selection frequencies, reproducibility, and the plotting method. We also corrected predictor naming when the input matrix did not have column names.

### Example 3: Package Check and Build Notes

ChatGPT helped interpret package-check notes and suggested using `graphics::barplot()` to explicitly reference the graphics function and adding the submission folder to `.Rbuildignore`.

We updated the plotting method and excluded the submission folder from the package build while keeping it in the GitHub repository. We reran `devtools::check()` and confirmed that the package finished with zero errors, zero warnings, and zero notes.
