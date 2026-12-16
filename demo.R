# ---------------------------------------------------------------
# modelwise demo script
# Run line by line, or select all and press Ctrl+Enter
# ---------------------------------------------------------------

# 0. Install once (skip if already installed), then load
# install.packages("modelwise_0.1.0.tar.gz", repos = NULL, type = "source")
library(modelwise)

# Example data: one outcome of each type; flights on the same day share an effect
d <- mw_simulate(500)
head(d)

# 1. Look at the outcomes
mw_describe(d[c("y_cont", "y_pos", "y_count")])

# 2. Which model should I use?
mw_choose_model(d$y_count)                 # type inferred from the data
mw_choose_model("positive", clustered = TRUE)

# 3. Check a linear model
fit <- lm(y_cont ~ x1 + x2, data = d)
res <- mw_check_lm(fit, cluster = d$group)
res
plot(res)                                  # four diagnostic plots

# 4. Robust standard errors
mw_robust_se(fit, cluster = d$group)

# 5. Binary outcome: odds ratios
fit_b <- glm(y_bin ~ x1 + x2, family = binomial, data = d)
mw_odds_ratios(fit_b, increments = c(x1 = 0.5))
mw_or_to_prob(1.2, baseline = 0.3)         # an odds ratio of 1.2 is not +20%

# 6. Count outcome: dispersion and model comparison
fit_p  <- glm(y_count ~ x1, family = poisson, data = d)
mw_dispersion(fit_p)
fit_nb <- MASS::glm.nb(y_count ~ x1, data = d)
mw_dispersion(fit_nb)
mw_ic_table(list(poisson = fit_p, negbin = fit_nb))

# 7. Compare a raw and a log-scale model fairly
m_raw <- lm(y_pos ~ x1, data = d)
m_log <- lm(log(y_pos) ~ x1, data = d)
mw_ic_table(list(raw = m_raw, log = m_log),
            loglik_adjust = c(log = mw_jacobian(d$y_pos, 0)))

# 8. Concept cards
mw_concept()                               # list the topics
mw_concept("overdispersion")
mw_concept("design effect")
