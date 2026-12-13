# modelwise

**modelwise** helps you *choose, check and explain* regression models. Each
function returns numbers, a verdict (pass, warning, fail) and a short
plain-language meaning, so you know what a result says and what to do next.

It does not replace excellent packages such as `car`, `sandwich`, `DHARMa`,
`pscl` and `pROC`. It adds a guided workflow, consistent output and teaching
material on top of standard methods.

## Installation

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

## Example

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

## Not yet included

Box-Cox tools, rootograms, zero-inflated model comparison, bootstrap
selection stability and cost-based thresholds are planned for later versions.

## Licence

MIT. See `LICENSE.md`.
