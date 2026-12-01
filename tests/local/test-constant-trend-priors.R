# Trend parameters held at a value by a `constant()` prior.
#
# A constant prior moves the parameter's declaration from `parameters`
# to `transformed parameters` and assigns the value there, as brms does
# for its own classes. The parameter then reaches every post-fit
# method as draws that never vary. Three fixtures of different types
# cover the methods that read such a parameter:
#
#   1. Two binary outcomes, one observation per unit and outcome, under
#      `ZMVN()` with a probit link. Their latent scales are not
#      identified, and a multivariate probit fixes them at 1. The prior
#      and `update()` checks use this fit.
#   2. A `VAR()` on Gaussian series with its innovation scales and its
#      coefficient means fixed: a vector given through `prior()` and an
#      array given as a string through `set_prior()`. Forecasting and
#      the VAR summaries use this fit.
#   3. A `jsdgam()` with its loadings fixed, for the methods that read
#      `Z`.
#
# Run with:
#   Rscript -e "devtools::load_all(); \
#     testthat::test_file('tests/local/test-constant-trend-priors.R')"

suppressMessages({
  devtools::load_all(".", quiet = TRUE)
  library(testthat)
})


set.seed(52L)

# 1. Bivariate probit. The latent states of each unit are correlated
# normals with unit scale, and each outcome is Bernoulli on the probit
# of its intercept plus its state.
rho_true <- 0.6
n_unit <- 400L
states <- matrix(stats::rnorm(2L * n_unit), n_unit, 2L) %*%
  chol(matrix(c(1, rho_true, rho_true, 1), 2L))
probit_dat <- data.frame(
  time = rep(seq_len(n_unit), each = 2L),
  series = factor(rep(c("a", "b"), n_unit)),
  y = stats::rbinom(2L * n_unit, 1L,
                    stats::pnorm(c(t(states)) + rep(c(-0.3, 0.4), n_unit)))
)
probit_prior <- prior(constant(1), class = sigma_trend)
probit_fit <- cached_fit("val_constant_probit.rds", function() {
  mvgam(y ~ series, trend_formula = ~ ZMVN(cor = TRUE), data = probit_dat,
        family = bernoulli(link = "probit"), prior = probit_prior,
        chains = 2L, cores = 2L, silent = 2L)
}, key = probit_dat)

# 2. VAR(1) on three Gaussian series
var_dat <- sim_mvgam(family = gaussian(), n_series = 3L, n_timepoints = 80L,
                     trend_model = VAR(), proportional_train = 0.85,
                     seed = 52L)
var_fit <- cached_fit("val_constant_var.rds", function() {
  mvgam(y ~ series, trend_formula = ~ VAR(p = 1), data = var_dat$data_train,
        family = gaussian(),
        prior = prior(constant(0.5), class = sigma_trend) +
          brms::set_prior("constant(0)", class = "Amu_trend"),
        chains = 2L, cores = 2L, silent = 2L)
}, key = var_dat$data_train)

# 3. A JSDM with one site covariate and its loadings fixed
jsdm_dat <- expand.grid(site = 1:30, species = factor(paste0("sp", 1:4)))
jsdm_dat$env <- stats::rnorm(30L)[jsdm_dat$site]
jsdm_dat$y <- stats::rpois(nrow(jsdm_dat), exp(1 + 0.5 * jsdm_dat$env))
jsdm_fit <- cached_fit("val_constant_jsdgam.rds", function() {
  jsdgam(y ~ species + env:species, data = jsdm_dat, unit = site,
         species = species, n_lv = 2L, family = poisson(),
         prior = prior(constant(0.2), class = Z),
         chains = 2L, cores = 2L, silent = 2L)
}, key = jsdm_dat)

draws_of <- function(fit, pattern) {
  d <- as.data.frame(fit)
  as.matrix(d[grep(pattern, names(d))])
}


test_that("a fixed parameter's draws are its value", {
  expect_true(all(draws_of(probit_fit, "^sigma_trend") == 1))
  expect_true(all(draws_of(var_fit, "^sigma_trend") == 0.5))
  expect_true(all(draws_of(var_fit, "^Amu_trend") == 0))
  expect_true(all(draws_of(jsdm_fit, "^Z\\[") == 0.2))
})


test_that("the probit fit recovers the latent correlation", {
  rc <- residual_cor(probit_fit, covariance = "innovation")
  expect_gt(rho_true, rc$cor_lower["a", "b"])
  expect_lt(rho_true, rc$cor_upper["a", "b"])
})


test_that("the prior tables report the constant", {
  # Before fitting the class is offered as any other
  expect_true("sigma_trend" %in% get_prior(
    mvgam_formula(y ~ series, ~ ZMVN(cor = TRUE)), data = probit_dat,
    family = bernoulli(link = "probit")
  )$class)
  tab <- prior_summary(var_fit)
  expect_identical(tab$prior[match(c("sigma_trend", "Amu_trend"), tab$class)],
                   c("constant(0.5)", "constant(0)"))
})


test_that("the post-fit methods run on fixed parameters", {
  expect_no_warning(summary(probit_fit))
  expect_false(anyNA(posterior_predict(probit_fit)))
  # One observation per unit gives each its own latent state, which
  # PSIS cannot approximate. The log likelihood is what a constant
  # could break.
  expect_true(all(is.finite(log_lik(probit_fit))))
  expect_s3_class(conditional_effects(probit_fit), "mvgam_conditional_effects")
  expect_s3_class(pp_check(probit_fit, type = "bars"), "ggplot")
  expect_false(anyNA(marginaleffects::avg_predictions(
    probit_fit, type = "expected"
  )$estimate))

  fc <- forecast(var_fit, newdata = var_dat$data_test)
  expect_true(all(is.finite(unlist(fc$forecasts))))
  expect_true(all(is.finite(unlist(hindcast(var_fit)$hindcasts))))
  expect_no_warning(irf(var_fit, h = 5))
  expect_no_warning(fevd(var_fit, h = 5))
  expect_no_warning(stability(var_fit))

  expect_no_warning(species_effects(jsdm_fit, variables = "env"))
  expect_no_warning(community(jsdm_fit))
  expect_no_warning(ordinate(jsdm_fit))
})


test_that("update() keeps a constant and drops one replaced", {
  kept <- update(probit_fit, iter = 600L, recompile = FALSE, chains = 1L,
                 silent = 2L)
  expect_true(all(draws_of(kept, "^sigma_trend") == 1))

  # A proper prior on the same class samples the scale again
  freed <- update(probit_fit, iter = 600L, chains = 1L, silent = 2L,
                  prior = prior(normal(1, 0.1), class = sigma_trend))
  expect_gt(stats::sd(draws_of(freed, "^sigma_trend")), 0)
})
