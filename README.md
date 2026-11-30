# STATS 506 — Homework 6

Author: Jun Su

This homework benchmarks sample skewness in R and C++ with Rcpp, implements serial and parallel bootstrap Wald confidence intervals, and fits mixed-effects logistic models for course completion by country.

## Files

- `hw06.qmd` contains the Quarto source code and answers.
- `hw06.html` is the rendered report. Open it in a web browser.
- `hw06_files/figure-html/` contains the plot from the report.
- `waldCI.R` defines the Wald confidence interval class and methods.
- `ps06q3.R` generates the simulated dataset for Problem 3.

## Run

With R, Quarto, a C++ compiler, and the R packages `knitr`, `rmarkdown`, `Rcpp`, `microbenchmark`, `ggplot2`, and `lme4` installed, run the following from the repository folder. Skip the first command if `hw06_data.RData` is already in that folder.

```sh
Rscript -e 'source("ps06q3.R")' -e 'save(df, file = "hw06_data.RData")'
quarto render hw06.qmd
```
