# AI Usage and Links

## Sara Wright

<https://chatgpt.com/g/g-p-6b10d8e1023c819195b6cd16e5cd6ae5-final-r-project/project>

AI assistance was used for:

Understanding the SPIDER algorithm specification. Explaining R programming concepts and package structure. Troubleshooting RStudio, GitHub, and package setup issues. Developing and debugging portions of the SPIDER algorithm. Understanding model screening, AIC calculations, and quantile-based retention. Writing and reviewing code and helping identify potential errors.

## Fionn Mulrooney

<https://chatgpt.com/share/6b130d48-9034-83e9-9db8-49e60163d0a0>
https://chatgpt.com/share/6b1314f7-e428-83e9-89c9-d85cead9ee51

AI assistance was used for: Debugging faulty code in model development Fixing testing code to ensure accurate results

## AI Suggestion Examples

We added a reproducible test for spider_rank_weighted() using set.seed(42). With m = 2 and gamma = 2000, we expected two distinct two-predictor models. We checked that the output contained exactly two rows and that both remained after removing duplicates. Both checks passed.

ChatGPT suggested adding a stability analysis feature that repeatedly runs SPIDER on random subsamples of the data and calculates how frequently each predictor appears in selected models.
We implemented spider_stability() and a corresponding plot.spider_stability()
We added tests for output structure, selection frequencies, reproducibility, and the plotting method. We also corrected the predictor naming behavior when the input matrix did not have column names.

ChatGPT helped interpret package-check notes and suggested using graphics::barplot() to explicitly reference the graphics function and adding the submission folder to .Rbuildignore.
We updated the plotting method and excluded the submission folder from the package build while keeping it in the GitHub repository.
We reran devtools::check() and confirmed that the package finished with zero errors, zero warnings, and zero notes.
