# Expected values of the response for each posterior draw

Draws of \\E\[Y \mid X\]\\, the mean of the response given each
posterior draw's parameters. The observation and trend predictors are
summed on the link scale. The family's mean then maps the sum onto the
response scale.
[`posterior_predict.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/posterior_predict.mvgam.md)
adds the observation noise around these means.

## Usage

``` r
# S3 method for class 'mvgam'
posterior_epred(
  object,
  newdata = NULL,
  process_error = FALSE,
  incl_autocor = FALSE,
  ndraws = NULL,
  draw_ids = NULL,
  re_formula = NULL,
  allow_new_levels = FALSE,
  sample_new_levels = "uncertainty",
  resp = NULL,
  dpar = NULL,
  ...
)
```

## Arguments

- object:

  A fitted mvgam object from
  [`mvgam()`](https://nicholasjclark.github.io/mvgam/reference/mvgam.md).

- newdata:

  Optional data frame with covariates for prediction. If NULL, uses
  original training data stored in the model object.

- process_error:

  Logical. `FALSE`, the default, leaves the trend's innovations out of
  the prediction. `TRUE` adds a random deviation at each time and
  series, drawn anew for every posterior draw from the spread the trend
  shows over the long run. For an AR(1) trend with innovation SD
  \\\sigma\\ and coefficient \\\rho\\ that spread has variance
  \\\sigma^2/(1-\rho^2)\\. On a log link the deviations raise the
  average prediction by the factor \\\exp(\sigma^2/(2(1-\rho^2)))\\. A
  random walk has no long-run spread. A
  [`ZMVN()`](https://nicholasjclark.github.io/mvgam/reference/ZMVN.md)
  trend has no dynamics. These two draw from the innovation covariance
  itself.
  [`CAR()`](https://nicholasjclark.github.io/mvgam/reference/trend_constructors.md)
  draws from one long-run covariance at every time of an irregular grid.
  The argument applies under `incl_autocor = FALSE`. The fitted state
  already holds every innovation.

  Each call draws new innovations. Two calls on one fit give different
  results. Set a seed to reproduce a result.

- incl_autocor:

  Logical. Chooses which version of the trend each prediction uses.
  `FALSE`, the default, uses the covariate part of the model: the
  effects in the observation formula and the trend formula, without the
  trend's innovations. A prediction then depends on the covariates
  alone. It is the same at the first time point as at the fiftieth.
  Questions about covariate effects use this version. `TRUE` uses the
  fitted state, the value the trend took at each observed time as
  [`hindcast()`](https://nicholasjclark.github.io/mvgam/reference/hindcast.mvgam.md)
  returns it. The section 'Which prediction function?' of
  [`predict.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/predict.mvgam.md)
  compares the functions.

  An ELPD or an \\R^2\\ describes the observed series.
  [`log_lik()`](https://mc-stan.org/rstantools/reference/log_lik.html),
  [`loo_R2.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/mvgam_loo_extras.md)
  and
  [`bayes_R2.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/mvgam_diagnostics.md)
  use `TRUE` for that reason. A time outside the training data is
  refused under `TRUE`.
  [`forecast.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/forecast.mvgam.md)
  predicts those times. An in-sample interval under `TRUE` conditions on
  states estimated from the same observations. It covers them more often
  than its nominal level. Calibration is judged out of sample, with
  [`forecast.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/forecast.mvgam.md)
  or
  [`lfo_cv()`](https://nicholasjclark.github.io/mvgam/reference/lfo_cv.mvgam.md).

  The default suits a model whose covariates explain most of the signal.
  When most of the series-level variation lies in the trend, as in a fit
  with few covariates and a strong autoregressive process, the covariate
  part has little to say.
  [`hindcast.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/hindcast.mvgam.md)
  and
  [`forecast.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/forecast.mvgam.md)
  are more informative there.

- ndraws:

  Positive integer specifying number of posterior draws to use. NULL
  (default) uses all available draws.

- draw_ids:

  Optional integer vector selecting a subset of posterior draw indices
  to use. NULL (default) uses all draws (subject to `ndraws`).

- re_formula:

  Group-level terms to include: `NULL` (the default) for every one, `NA`
  for none, or a formula naming the terms to keep, such as `~ (1 | g)`.
  A formula applies to the observation and the trend formulas alike. Any
  term it does not name is dropped.

- allow_new_levels:

  Logical. `TRUE` predicts for grouping levels the model never saw, with
  coefficients `sample_new_levels` draws. A new series stays refused: it
  has no latent state to propagate.

- sample_new_levels:

  How a new level's coefficients are drawn: `"uncertainty"` (the
  default) takes those of a fitted level chosen in each draw,
  `"old_levels"` those of one fitted level for all draws and
  `"gaussian"` draws them from the group's normal distribution. Each
  distributional parameter draws its own.

- resp:

  Character specifying which response variable for multivariate models.
  NULL (default) returns predictions for all responses.

- dpar:

  Character naming a distributional parameter, such as `"sigma"` or
  `"phi"`. The default `NULL` returns the expected value of the
  response. A named parameter is returned on its own scale, as
  [`posterior_linpred.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/posterior_linpred.mvgam.md)
  returns it with `transform = TRUE`. Because mvgam allows no trend term
  in a distributional formula, `process_error` and `incl_autocor` leave
  it unchanged.

- ...:

  Unused. Anything passed here is refused.

## Value

An `[ndraws, nobs]` matrix of expected values on the response scale, one
row per draw and one column per row of `newdata`. An ordinal response
gives an `[ndraws, nobs, ncat]` array of category probabilities. A
multivariate model with `resp = NULL` gives a named list, one element
per response.

## Details

For most families the mean is the inverse link of the predictor. A
binomial mean is `trials * p`, with the trials taken from the `trials()`
term evaluated against `newdata`. A zero-inflated or hurdle mean scales
the base mean by the probability of a non-zero draw. A lognormal mean
carries the correction `exp(mu + sigma^2 / 2)`. A
[`trunc()`](https://rdrr.io/r/base/Round.html) term gives the mean of
the distribution truncated to its bounds.

The mean of an
[`nmix()`](https://nicholasjclark.github.io/mvgam/reference/nmix.md) or
[`occ()`](https://nicholasjclark.github.io/mvgam/reference/occ.md) visit
thins the latent abundance or occupancy by that visit's detection
probability. The mean of a
[`distsamp()`](https://nicholasjclark.github.io/mvgam/reference/distsamp.md)
row thins the abundance by its band's cell probability. A composition
family normalises its means across the components of each unit.

## Trend state

By default the trend enters through its covariate part, without the
state it took at each observed time. The brms counterparts of this
method use that fitted state. `incl_autocor = TRUE` uses it here too, as
[`fitted.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/fitted.mvgam.md)
and
[`pp_check.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/pp_check.mvgam.md)
do on the training data. The section 'Which prediction function?' of
[`predict.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/predict.mvgam.md)
compares the prediction functions.

## See also

[`posterior_linpred.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/posterior_linpred.mvgam.md)
returns the predictor on the link scale.
[`hindcast.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/hindcast.mvgam.md)
and
[`forecast.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/forecast.mvgam.md)
take the trend from its fitted state, in and beyond the training times.
The [forecast evaluation
article](https://nicholasjclark.github.io/mvgam/articles/forecast_evaluation.html)
scores predictions of held-out times.

Other predictions:
[`conditional_effects.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/conditional_effects.mvgam.md),
[`conditional_smooths.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/conditional_smooths.mvgam.md),
[`fitted.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/fitted.mvgam.md),
[`hindcast()`](https://nicholasjclark.github.io/mvgam/reference/hindcast.mvgam.md),
[`posterior_linpred.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/posterior_linpred.mvgam.md),
[`posterior_predict.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/posterior_predict.mvgam.md),
[`posterior_smooths.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/posterior_smooths.mvgam.md),
[`predict.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/predict.mvgam.md),
[`predictive_error.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/predictive_error.mvgam.md),
[`predictive_interval.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/predictive_interval.mvgam.md)

## Examples

``` r
# \dontrun{
set.seed(13)
simdat <- sim_mvgam(family = poisson(), n_series = 1L,
                    n_timepoints = 120L, trend_model = AR())
mod <- mvgam(y ~ 1, trend_formula = ~ s(x, k = 5) + AR(p = 1),
             data = simdat$data_train, family = poisson(),
             chains = 2, silent = 2)
#> Warning: 7 of 2000 (0.3%) transitions ended with a divergence.
#> See https://mc-stan.org/misc/warnings for details.

# One row per draw, one column per observation
ep <- posterior_epred(mod)
dim(ep)
#> [1] 2000   90

# Expected counts from the covariate part and from the fitted state,
# against the observed counts
ep_state <- posterior_epred(mod, incl_autocor = TRUE)
library(ggplot2)
ggplot(simdat$data_train, aes(time, y)) +
  geom_point(colour = "grey60") +
  geom_line(aes(y = colMeans(ep), colour = "Covariates")) +
  geom_line(aes(y = colMeans(ep_state), colour = "Fitted trend")) +
  scale_colour_manual(values = c("#DCBCBC", "#8F2727"), name = NULL) +
  labs(y = "Count") +
  mvgam_theme()


# Sampling the trend's innovations raises the average of a log-link
# prediction
c(fixed = mean(ep),
  innovations = mean(posterior_epred(mod, process_error = TRUE)))
#>       fixed innovations 
#>    6.150854    7.367669 

# A site the fit never saw takes the spread of the fitted sites
train <- simdat$data_train
train$site <- rep(paste0("site", 1:6), length.out = nrow(train))
mod_site <- mvgam(y ~ (1 | site), trend_formula = ~ AR(p = 1),
                  data = train, family = poisson(),
                  chains = 2, silent = 2)
#> Warning: 1 of 2000 (0.0%) transitions ended with a divergence.
#> See https://mc-stan.org/misc/warnings for details.
new_site <- transform(train[1:3, ], site = "unseen")
posterior_epred(mod_site, newdata = new_site, allow_new_levels = TRUE,
                sample_new_levels = "gaussian", ndraws = 3)
#>          [,1]     [,2]     [,3]
#> [1,] 5.238747 5.238747 5.238747
#> [2,] 4.945942 4.945942 4.945942
#> [3,] 4.689700 4.689700 4.689700

# Next: posterior_predict() adds observation noise to these means
# }
```
