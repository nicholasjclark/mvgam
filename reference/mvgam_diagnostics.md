# Posterior summaries and sampler diagnostics of mvgam models

The brms and bayesplot accessors for a fitted model.
[`fixef()`](https://rdrr.io/pkg/nlme/man/fixed.effects.html) and
[`vcov()`](https://rdrr.io/r/stats/vcov.html) summarise the
population-level coefficients of the observation formula, or of the
trend formula with `trend_effects = TRUE`.
[`coef()`](https://rdrr.io/r/stats/coef.html) gives each level of each
grouping factor its coefficients: the population effect plus that
level's deviation, as
[`brms::coef.brmsfit()`](https://paulbuerkner.com/brms/reference/coef.brmsfit.html)
does.
[`posterior_summary()`](https://paulbuerkner.com/brms/reference/posterior_summary.html)
summarises any parameters.
[`rhat()`](https://mc-stan.org/posterior/reference/rhat.html) and
[`neff_ratio()`](https://mc-stan.org/bayesplot/reference/bayesplot-extractors.html)
report convergence.
[`nuts_params()`](https://mc-stan.org/bayesplot/reference/bayesplot-extractors.html)
and
[`log_posterior()`](https://mc-stan.org/bayesplot/reference/bayesplot-extractors.html)
return the sampler's own quantities.
[`bayes_R2()`](https://mc-stan.org/rstantools/reference/bayes_R2.html)
is the Bayesian R^2 of Gelman et al. (2019).
[`ndraws()`](https://mc-stan.org/posterior/reference/draws-index.html),
[`nchains()`](https://mc-stan.org/posterior/reference/draws-index.html),
[`niterations()`](https://mc-stan.org/posterior/reference/draws-index.html)
and
[`nvariables()`](https://mc-stan.org/posterior/reference/variables.html)
count the posterior.

## Usage

``` r
# S3 method for class 'mvgam'
coef(
  object,
  summary = TRUE,
  robust = FALSE,
  probs = c(0.025, 0.975),
  trend_effects = FALSE,
  ...
)

# S3 method for class 'mvgam'
nuts_params(object, pars = NULL, ...)

# S3 method for class 'mvgam'
log_posterior(object, ...)

# S3 method for class 'mvgam'
rhat(x, pars = NULL, ...)

# S3 method for class 'mvgam'
neff_ratio(object, pars = NULL, ...)

# S3 method for class 'mvgam'
fixef(
  object,
  summary = TRUE,
  robust = FALSE,
  probs = c(0.025, 0.975),
  pars = NULL,
  trend_effects = FALSE,
  ...
)

# S3 method for class 'mvgam'
bayes_R2(
  object,
  resp = NULL,
  summary = TRUE,
  robust = FALSE,
  probs = c(0.025, 0.975),
  by_series = FALSE,
  ...
)

# S3 method for class 'mvgam'
prior_summary(object, ...)

# S3 method for class 'mvgam'
ndraws(x, ...)

# S3 method for class 'mvgam'
nchains(x, ...)

# S3 method for class 'mvgam'
niterations(x, ...)

# S3 method for class 'mvgam'
nvariables(x, ...)

# S3 method for class 'mvgam'
posterior_summary(
  x,
  pars = NULL,
  variable = NULL,
  probs = c(0.025, 0.975),
  robust = FALSE,
  ...
)

# S3 method for class 'mvgam'
getCall(x, ...)

# S3 method for class 'mvgam'
vcov(object, correlation = FALSE, pars = NULL, trend_effects = FALSE, ...)
```

## Arguments

- object, x:

  A fitted `mvgam` object.

- summary:

  Logical. `TRUE` (the default) returns a summary. `FALSE` returns the
  draws.

- robust:

  Logical. `TRUE` summarises by the median and the median absolute
  deviation. Defaults to `FALSE`, the mean and the standard deviation.

- probs:

  Numeric vector of the two interval probabilities, `c(0.025, 0.975)` by
  default.

- trend_effects:

  Logical. [`fixef()`](https://rdrr.io/pkg/nlme/man/fixed.effects.html),
  [`vcov()`](https://rdrr.io/r/stats/vcov.html) and
  [`coef()`](https://rdrr.io/r/stats/coef.html) report the coefficients
  of the observation formula by default. `TRUE` reports those of the
  `trend_formula` instead. Their names end in `_trend`.

- ...:

  Further arguments.
  [`nuts_params()`](https://mc-stan.org/bayesplot/reference/bayesplot-extractors.html)
  and
  [`log_posterior()`](https://mc-stan.org/bayesplot/reference/bayesplot-extractors.html)
  pass them to bayesplot.
  [`bayes_R2()`](https://mc-stan.org/rstantools/reference/bayes_R2.html)
  passes them to
  [`posterior_epred.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/posterior_epred.mvgam.md).
  The other methods refuse them.

- pars:

  Optional character vector of parameter names, or of sampler parameters
  such as `"divergent__"` for
  [`nuts_params()`](https://mc-stan.org/bayesplot/reference/bayesplot-extractors.html).
  `NULL` takes all of them.

- resp:

  Optional name of one response of a multivariate model.

- by_series:

  Logical, for
  [`bayes_R2()`](https://mc-stan.org/rstantools/reference/bayes_R2.html).
  `TRUE` computes the fit of each series from its own rows. A binary
  response, such as
  [`bernoulli()`](https://paulbuerkner.com/brms/reference/brmsfamily.html)
  or the detections of
  [`occ()`](https://nicholasjclark.github.io/mvgam/reference/occ.md),
  adds Tjur's R^2 and the AUC. Tjur's R^2 is the mean predicted
  probability of the rows observed as 1 less that of the rows observed
  as 0. The AUC is the probability that a row observed as 1 is predicted
  above a row observed as 0. A series observed at one value alone takes
  `NA` for both. Defaults to `FALSE`.

- variable:

  Parameter names for
  [`posterior_summary()`](https://paulbuerkner.com/brms/reference/posterior_summary.html),
  the brms name of the argument. There `pars` is its deprecated alias.

- correlation:

  Logical. `TRUE` returns the correlation matrix of the coefficients.
  Defaults to `FALSE`, the covariance matrix.

## Value

[`fixef()`](https://rdrr.io/pkg/nlme/man/fixed.effects.html),
[`posterior_summary()`](https://paulbuerkner.com/brms/reference/posterior_summary.html)
and
[`bayes_R2()`](https://mc-stan.org/rstantools/reference/bayes_R2.html)
return a matrix with columns `Estimate`, `Est.Error` and one per
quantile, or the draws with `summary = FALSE`. Under `by_series = TRUE`
[`bayes_R2()`](https://mc-stan.org/rstantools/reference/bayes_R2.html)
returns a data frame with one row per series and measure, or draws in
columns named `<measure>[<series>]`, such as `AUC[sp1]`.
[`coef()`](https://rdrr.io/r/stats/coef.html) returns a named list with
one array per grouping factor: levels, statistics and coefficients, or
draws, levels and coefficients with `summary = FALSE`. A fit without
group-level effects in the formula `trend_effects` selects is refused. A
level's coefficient omits the terms of other covariates that change it,
such as `env:size` under
[`jsdgam()`](https://nicholasjclark.github.io/mvgam/reference/jsdgam.md)'s
`trait_slopes`.
[`species_effects()`](https://nicholasjclark.github.io/mvgam/reference/species_effects.md)
gives each species' full response.
[`vcov()`](https://rdrr.io/r/stats/vcov.html) returns the covariance
matrix of the coefficients.
[`rhat()`](https://mc-stan.org/posterior/reference/rhat.html) and
[`neff_ratio()`](https://mc-stan.org/bayesplot/reference/bayesplot-extractors.html)
return a named vector with one value per parameter. They leave out a
parameter that holds one value in every draw, such as a factor loading
fixed at zero, as [`summary()`](https://rdrr.io/r/base/summary.html)
does.
[`nuts_params()`](https://mc-stan.org/bayesplot/reference/bayesplot-extractors.html)
and
[`log_posterior()`](https://mc-stan.org/bayesplot/reference/bayesplot-extractors.html)
return the long data frames of bayesplot. The counting methods return an
integer.

## Checking a fit

Three checks come before any interpretation of a fit. Vehtari et al.
(2021) give the thresholds for the first two.

1.  Every Rhat should be below 1.01. `max(rhat(mod))` gives the largest.
    A higher value means the chains disagree about the posterior. Longer
    chains, such as `update(mod, iter = 4000)`, often resolve it.

2.  The bulk and tail effective sample sizes should exceed 400.
    [`summary.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/summary.mvgam.md)
    prints them as `Bulk_ESS` and `Tail_ESS`. Longer chains raise them.

3.  There should be no divergent transitions. The fit warns when there
    are any. `sum(nuts_params(mod, pars = "divergent__")$Value)` counts
    them. A divergence marks a region of the posterior the sampler could
    not explore. Its draws may then be biased. Refit with smaller
    sampler steps, `update(mod, control = list(adapt_delta = 0.95))`.

Divergences that persist at a higher `adapt_delta` usually mean the data
cannot separate some of the parameters. A common cause is a smooth with
more flexibility than the series supports, competing with the trend for
the same variation. A smaller basis, such as `s(x, k = 5)`, or a more
informative prior then helps.

## References

Vehtari, A., Gelman, A., Simpson, D., Carpenter, B. and Burkner, P.-C.
(2021). Rank-normalization, folding, and localization: An improved Rhat
for assessing convergence of MCMC. *Bayesian Analysis*, 16(2):667-718.
[doi:10.1214/20-BA1221](https://doi.org/10.1214/20-BA1221)

Gelman, A., Goodrich, B., Gabry, J. and Vehtari, A. (2019). R-squared
for Bayesian regression models. *The American Statistician*,
73(3):307-309.
[doi:10.1080/00031305.2018.1549100](https://doi.org/10.1080/00031305.2018.1549100)

## See also

[`summary.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/summary.mvgam.md)
prints these summaries for every parameter.
[`mcmc_plot.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/mcmc_plot.mvgam.md)
plots the draws.
[mvgam_draws](https://nicholasjclark.github.io/mvgam/reference/mvgam_draws.md)
extracts them.
[`loo_R2.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/mvgam_loo_extras.md)
is the leave-one-out R^2.

Other model checking:
[`plot.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/plot.mvgam.md),
[`pp_check.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/pp_check.mvgam.md),
[`residuals.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/residuals.mvgam.md)

## Author

Nicholas J Clark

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

# The population coefficients with 95% intervals
fixef(mod)
#>           Estimate Est.Error     Q2.5    Q97.5
#> Intercept 1.632717 0.1414519 1.358554 1.920707

# Rhat below 1.01 and effective sample ratios above 0.1 suggest the
# chains mixed
rhat(mod, pars = c("ar1_trend", "sigma_trend"))
#>   ar1_trend[series_1] sigma_trend[series_1] 
#>              1.001361              1.001063 
neff_ratio(mod, pars = c("ar1_trend", "sigma_trend"))
#>   ar1_trend[series_1] sigma_trend[series_1] 
#>             0.3365120             0.4451672 

# The share of variance in the counts the model explains
bayes_R2(mod)
#>     Estimate  Est.Error      Q2.5     Q97.5
#> R2 0.8312475 0.03882758 0.7445643 0.8930608

# Next, mcmc_plot() draws the posterior of these parameters
# }
```
