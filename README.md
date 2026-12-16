# modelwise

**modelwise** helps you *choose, check and explain* regression models. Each
function returns numbers, a verdict (pass, warning, fail) and a short
plain-language meaning, so you know what a result says and what to do next.

It does not replace excellent packages such as `car`, `sandwich`, `DHARMa`,
`pscl` and `pROC`. It adds a guided workflow, consistent output and teaching
material on top of standard methods.

## Installation

The repository is currently **private**, so `remotes::install_github()` works
only for people who have been given access. Use one of these instead.

**From a built package file** (`modelwise_0.1.0.tar.gz`):

```r
install.packages("modelwise_0.1.0.tar.gz", repos = NULL, type = "source")
library(modelwise)
```

**From the source in this repository** (download the ZIP or clone it, open the
folder in R, then):

```r
# install.packages("devtools")
devtools::install()
library(modelwise)
```

Requires R 4.0 or newer. The core functions use only base R. `MASS`, `sandwich`,
`knitr` and `rmarkdown` are optional and are used in the examples, tests and
tutorial.

If the repository is made public later, this will also work:

```r
# install.packages("remotes")
remotes::install_github("RaviPSingh-26/modelwise")
```

## Functions in version 0.1

| Function | What it does |
|---|---|
| `mw_describe()` | Summarises an outcome (mean, variance, skewness, zeros) with a note |
| `mw_choose_model()` | Recommends a model family, checks and pitfalls |
| `mw_check_lm()` | Assumption checks for a linear model, with verdicts and plots |
| `mw_robust_se()` | OLS vs HC3 vs cluster-robust standard errors |
| `mw_odds_ratios()` | Odds ratios for chosen increments (`mw_or_to_prob()` converts to probability) |
| `mw_dispersion()` | Overdispersion and excess zeros in count models |
| `mw_ic_table()` | AIC, BIC and Akaike weights (`mw_jacobian()` for transformed responses) |
| `mw_concept()` | Short concept cards |
| `mw_simulate()` | Small example data with one outcome of each type |

## Quick example

```r
library(modelwise)
d <- mw_simulate(500)

mw_describe(d$y_count)
mw_choose_model(d$y_count)

fit <- lm(y_cont ~ x1 + x2, data = d)
mw_check_lm(fit, cluster = d$group)
mw_robust_se(fit, cluster = d$group)

mw_concept("overdispersion")
```

## Full demo

`demo.R` in this repository walks through every function on the built-in
simulated data. Open it in R and run it line by line. The tutorial is
installed with the package:

```r
browseVignettes("modelwise")
```

## Development

```r
devtools::document()   # build help pages and NAMESPACE
devtools::test()       # run the unit tests
devtools::check()      # full package check
```

## Not yet included

Box-Cox tools, rootograms, zero-inflated model comparison, bootstrap
selection stability and cost-based thresholds are planned for later versions.

## Notes on the checks

The pass / warning / fail cut-offs (for example Cook's distance 0.5 and 1,
design effect 1.5 and 3, dispersion 1.2 and 2, VIF 5 and 10) are guidelines,
not universal rules. Treat them as prompts to look more closely.

## Author

Ravi Pratap Singh

## Licence

MIT. See `LICENSE.md`.
