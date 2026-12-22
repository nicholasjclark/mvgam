# Expected values of an mvgam model

Expected values E\[Y \| X\] of an mvgam model, or its linear predictor
with `scale = "linear"`, at the training observations by default. The
interface follows
[`fitted.brmsfit()`](https://paulbuerkner.com/brms/reference/fitted.brmsfit.html).

## Usage

``` r
# S3 method for class 'mvgam'
fitted(
  object,
  newdata = NULL,
  re_formula = NULL,
  scale = c("response", "linear"),
  components = c("response", "latent_state", "detection"),
  unit_level = NULL,
  resp = NULL,
  dpar = NULL,
  ndraws = NULL,
  draw_ids = NULL,
  summary = TRUE,
  robust = FALSE,
  probs = c(0.025, 0.975),
  process_error = FALSE,
  incl_autocor = is.null(newdata),
  allow_new_levels = FALSE,
  sample_new_levels = "uncertainty",
  ...
)
```

## Arguments

- object:

  An object of class `mvgam`.

- newdata:

  Optional data frame with covariates for prediction. If NULL, uses
  original training data stored in the model object.

- re_formula:

  Group-level terms to include: `NULL` (the default) for every one, `NA`
  for none, or a formula naming the terms to keep, such as `~ (1 | g)`.
  A formula applies to the observation and the trend formulas alike. Any
  term it does not name is dropped.

- scale:

  Character; one of `"response"` (default) or `"linear"`. `"response"`
  returns expected values on the response scale via
  [`posterior_epred.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/posterior_epred.mvgam.md).
  `"linear"` returns the linear predictor on the link scale via
  [`posterior_linpred.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/posterior_linpred.mvgam.md).
  Ignored when `components` is not `"response"`.

- components:

  Character; one of `"response"` (default), `"latent_state"`, or
  `"detection"`. The quantity to return:

  - `"response"`: the expected value of each row of the data, on the
    scale `scale` sets.

  - `"latent_state"`, for
    [`nmix()`](https://nicholasjclark.github.io/mvgam/reference/nmix.md),
    [`occ()`](https://nicholasjclark.github.io/mvgam/reference/occ.md)
    and
    [`distsamp()`](https://nicholasjclark.github.io/mvgam/reference/distsamp.md)
    only: the latent state of each closure unit given its detections.
    That is the abundance `N` for
    [`nmix()`](https://nicholasjclark.github.io/mvgam/reference/nmix.md)
    and
    [`distsamp()`](https://nicholasjclark.github.io/mvgam/reference/distsamp.md)
    and the probability of occupancy `P(z = 1 | y)` for
    [`occ()`](https://nicholasjclark.github.io/mvgam/reference/occ.md).
    [`predict.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/predict.mvgam.md)
    returns the same with `type = "latent_state"`.

  - `"detection"`, for
    [`nmix()`](https://nicholasjclark.github.io/mvgam/reference/nmix.md),
    [`occ()`](https://nicholasjclark.github.io/mvgam/reference/occ.md)
    and
    [`distsamp()`](https://nicholasjclark.github.io/mvgam/reference/distsamp.md)
    only: the detection probability of each visit, as
    `type = "detection"` of
    [`predict.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/predict.mvgam.md)
    returns it.

  The argument matches `components` of `flocker::fitted_flocker()`.

- unit_level:

  Logical or `NULL` (default). When `TRUE` for a closure-unit detection
  family and `components = "response"`, sums the per-visit response
  matrix over the visits of each unit. Other `components` have fixed
  grains and ignore it. So do families that do not aggregate visits.

- resp:

  Character specifying which response variable for multivariate models.
  NULL (default) returns predictions for all responses.

- dpar:

  Character naming a distributional parameter, such as `"sigma"` or
  `"phi"`. The default `NULL` returns the fitted values of the response.
  A named parameter is returned on its own scale under
  `scale = "response"` and on its link scale under `scale = "linear"`.
  It applies to `components = "response"` only.

- ndraws:

  Positive integer specifying number of posterior draws to use. NULL
  (default) uses all available draws.

- draw_ids:

  Optional integer vector selecting a subset of posterior draw indices
  to use. NULL (default) uses all draws (subject to `ndraws`).

- summary:

  Logical. If `TRUE` (the default), returns summary statistics. If
  `FALSE`, returns the full matrix of posterior draws.

- robust:

  Logical. If `FALSE` (the default), uses mean and standard deviation
  for summaries. If `TRUE`, uses median and median absolute deviation
  (MAD).

- probs:

  Numeric vector of probabilities for quantile computation. Default is
  `c(0.025, 0.975)` for 95% credible intervals.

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

  Logical; whether the fitted values include the latent trend state the
  model inferred at each time. Defaults to `TRUE` for the training data,
  as in
  [`brms::fitted.brmsfit()`](https://paulbuerkner.com/brms/reference/fitted.brmsfit.html).
  Defaults to `FALSE` with `newdata`. Under `TRUE` the observed response
  minus the fitted value is the ordinary residual of
  [`residuals.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/residuals.mvgam.md).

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

- ...:

  Unused. Anything passed here is refused.

## Value

With `summary = FALSE`, an `[ndraws, nobs]` matrix of draws. With
`summary = TRUE`, a matrix with one row per observation and the columns:

- `Estimate`: the posterior mean, or the median under `robust = TRUE`.

- `Est.Error`: the posterior SD, or the MAD under `robust = TRUE`.

- `Q*`: one quantile column per value of `probs`.

A multivariate model with `resp = NULL` gives a named list of these, one
per response.

## Details

As in brms, fitted values leave out the observation noise.
[`posterior_predict.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/posterior_predict.mvgam.md)
adds it. Use
[`predict.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/predict.mvgam.md)
for predictive draws.

For the training data the fitted values include the trend state the
model inferred at each time.
[`hindcast.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/hindcast.mvgam.md)
returns the same state. With `newdata`, or under `incl_autocor = FALSE`,
the fitted values describe the covariate part of the model.
`process_error` then sets the trend's part. `FALSE` keeps the trend's
covariate effects. `TRUE` also samples a state per draw from the trend's
dynamics.

The brms arguments `nlpar` and `sort` are refused. Rows come back in the
order of the frame.

## See also

[`residuals.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/residuals.mvgam.md)
compares the fitted values with the data.
[`hindcast.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/hindcast.mvgam.md)
returns the fitted latent states.
[`forecast.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/forecast.mvgam.md)
predicts future times.

Other predictions:
[`conditional_effects.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/conditional_effects.mvgam.md),
[`conditional_smooths.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/conditional_smooths.mvgam.md),
[`hindcast()`](https://nicholasjclark.github.io/mvgam/reference/hindcast.mvgam.md),
[`posterior_epred.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/posterior_epred.mvgam.md),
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
              data    = simdat$data_train,
              family  = poisson(),
              chains  = 2, silent = 2)
#> Warning: 7 of 2000 (0.3%) transitions ended with a divergence.
#> See https://mc-stan.org/misc/warnings for details.

# Expected counts at the training observations: the posterior mean,
# error and 95% interval of each
head(fitted(mod))
#>       Estimate Est.Error      Q2.5     Q97.5
#> [1,]  2.238019 0.9814676 0.8550572  4.510756
#> [2,] 12.844663 3.0939220 7.5032028 19.772757
#> [3,]  6.068427 1.8777807 3.0894633 10.174154
#> [4,]  4.286862 1.5221428 1.8831740  7.871543
#> [5,]  3.781713 1.4508213 1.5988784  7.279755
#> [6,]  5.125473 1.7300375 2.3908706  9.081940

# The covariate effects alone, without the inferred trend state
head(fitted(mod, incl_autocor = FALSE))
#>       Estimate Est.Error     Q2.5     Q97.5
#> [1,]  2.173972 0.5124374 1.341268  3.272648
#> [2,] 12.466531 2.3987295 8.572060 17.655988
#> [3,]  8.305809 1.4162344 5.984829 11.317043
#> [4,]  8.881933 1.6988169 6.204131 12.616229
#> [5,]  4.632803 1.1051930 2.870368  7.168307
#> [6,]  6.469381 1.7533541 3.679617 10.348007

# One row per posterior draw and one column per observation
dim(fitted(mod, summary = FALSE))
#> [1] 2000   90

# Next: residuals() and pp_check() compare the fit with the data
# }
```
