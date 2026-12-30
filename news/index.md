# Changelog

## mvgam (development version)

- Every trend constructor takes `pooling`, which shares a per-series
  parameter across series or draws it from a population.
  `AR(pooling = "hierarchical")` pools each series’ innovation scale and
  coefficients. `pooling = list(sigma = "hierarchical")` pools one
  component. A grouped trend pools within each level of `gr`.
  `pooling$ar` replaces `coef_sharing`, whose hierarchical scale
  `sigma_ar{lag}_trend` is renamed `tau_ar{lag}_trend`
- [`distsamp()`](https://nicholasjclark.github.io/mvgam/reference/distsamp.md)
  fits hierarchical distance sampling models to counts binned by
  distance from a line or point, with half-normal, negative exponential
  or hazard-rate detection, availability from repeated visits and a
  latent trend on abundance.
  [`detection_function()`](https://nicholasjclark.github.io/mvgam/reference/detection_function.md)
  plots the fitted curve and
  [`bin_distances()`](https://nicholasjclark.github.io/mvgam/reference/bin_distances.md)
  bins raw distances. Two datasets come with it: `bird_distances` (point
  counts of 16 species in distance bands) and `warbler_counts` (repeated
  counts of 12 species for
  [`nmix()`](https://nicholasjclark.github.io/mvgam/reference/nmix.md))
- [`conditional_effects()`](https://paulbuerkner.com/brms/reference/conditional_effects.brmsfit.html)
  takes `conditions`, holding other covariates at chosen values. An
  offset held at 1 draws a density per unit of area
- [`mvgam_data()`](https://nicholasjclark.github.io/mvgam/reference/mvgam_data.md)
  plots a detection family’s data as unit totals. Sites without an order
  take the proportion of units above zero and the mean per unit, as the
  plot of a fit does
- The observation formula takes `se()`, giving each observation a known
  standard error, as in a Fay-Herriot model of survey estimates
- The observation formula takes `rate()`, scaling a count’s mean by an
  exposure
- `negbinomial2` draws take brms’s size `1 / sigma`. Its log-likelihood,
  residuals and truncated mean run too
- Predictions and log-likelihoods accept a row whose response and
  addition term (`se()`, `trials()`, `rate()`,
  [`weights()`](https://rdrr.io/r/stats/weights.html)) are both missing,
  returning `NA` draws there
- Predictions and forecasts work for a `by = lv_axis()` trend whose
  loadings `trend_map` fixes (thanks to
  [@GilmourR](https://github.com/GilmourR)
  [\#131](https://github.com/nicholasjclark/mvgam/issues/131))
- [`AR()`](https://nicholasjclark.github.io/mvgam/reference/trend_constructors.md)
  factor models with estimated loadings fit with `backend = "rstan"`
  (thanks to [@kletts](https://github.com/kletts)
  [\#130](https://github.com/nicholasjclark/mvgam/issues/130))
- mvgam requires brms 2.22.0 or later. The declared minimum of 2.21.0
  could not build mvgam models
- mvgam installs with a brms that lacks `inits()`. Its `inits()` method
  is registered whenever brms provides the generic
- `trend_effects = TRUE` in
  [`ranef()`](https://rdrr.io/pkg/nlme/man/random.effects.html),
  [`VarCorr()`](https://rdrr.io/pkg/nlme/man/VarCorr.html) or
  [`coef()`](https://rdrr.io/r/stats/coef.html) reports the group-level
  terms of `trend_formula`.
- `centred = TRUE` samples each latent state with its level, the trend
  predictor plus the observation intercept. On informative data with
  every location term in `trend_formula` it mixes far better: a weekly
  AR(1) on large counts ran six times faster per effective draw
  (epiforecasts/cityforecasts#114)
- A sparse lag set such as `AR(p = c(1, 12))` starts from zero states
  before the first. Each early state takes the lags it has, where the
  first `max(p)` states were independent shocks. Fits of such models
  change
- [`AR()`](https://nicholasjclark.github.io/mvgam/reference/trend_constructors.md)
  and
  [`VAR()`](https://nicholasjclark.github.io/mvgam/reference/trend_constructors.md)
  refuse a series with no more time points than their largest lag
- `VAR(centred = TRUE)` samples each series’ state around its mean, the
  observation intercept plus the `trend_formula` predictor. The default
  samples the states around zero, as in 2.0.0. Centring helps when large
  counts pin the states and every location term is in `trend_formula`
- The far upper tails of COM-Poisson and
  [`tweedie()`](https://nicholasjclark.github.io/mvgam/reference/tweedie.md)
  are computed directly, where one minus the lower tail rounded to zero
- A
  [`constant()`](https://paulbuerkner.com/brms/reference/constant.html)
  prior holds a trend parameter at its value, as in brms.
  `prior(constant(1), class = sigma_trend)` fixes the latent scales of a
  multivariate probit
- Fixes to
  [`constant()`](https://paulbuerkner.com/brms/reference/constant.html)
  priors and `mo()` terms, mainly in `trend_formula`
- `conditional_effects(series = )` draws the series it names. It drew
  the first series whichever was named. Several names draw a panel each
- [`species_effects()`](https://nicholasjclark.github.io/mvgam/reference/species_effects.md)
  takes a named list of fits and compares a covariate’s effects across
  them. Its plots take `species`
- `plot(fit, type = "data")` draws the observed data of any fit
- `jsdgam(n_lv = 0)` fits the species without latent factors, to compare
  with a factor model
- [`plot()`](https://rdrr.io/r/graphics/plot.default.html) and
  [`summary()`](https://rdrr.io/r/base/summary.html) of
  [`residual_cor()`](https://nicholasjclark.github.io/mvgam/reference/residual_cor.md)
  take `series`, to show one species’ correlations with every other
- The `Est.Error` of a correlation in
  [`residual_cor()`](https://nicholasjclark.github.io/mvgam/reference/residual_cor.md)
  is the posterior SD of the correlation. It was too large. Estimates
  and intervals are unchanged
- [`lv_axis()`](https://nicholasjclark.github.io/mvgam/reference/lv_axis.md)
  terms work in a model with one latent factor
- The ordered beta family of brms 2.24.0 (`"ordbeta"`) is supported
- A `time` covariate in `trend_formula`, as in `s(time)`, is fitted on
  the values of `time`. Models whose times are not 1, 2, 3, … were
  fitted on the order of the times and should be refitted (thanks to
  [@npatt01](https://github.com/npatt01)
  [\#122](https://github.com/nicholasjclark/mvgam/issues/122))
- `trend_formula` takes matrix covariates, for distributed lag effects
  (thanks to [@matt-w-rees](https://github.com/matt-w-rees)
  [\#32](https://github.com/nicholasjclark/mvgam/issues/32))
- [`hindcast()`](https://nicholasjclark.github.io/mvgam/reference/hindcast.mvgam.md)
  and [`forecast()`](https://generics.r-lib.org/reference/forecast.html)
  keep one prediction for each row when a series has several rows at one
  time
- [`log_lik()`](https://mc-stan.org/rstantools/reference/log_lik.html)
  and [`loo()`](https://mc-stan.org/loo/reference/loo.html) support ten
  more brms families, such as `skew_normal()` and `frechet()` (thanks to
  [@noamross](https://github.com/noamross)
  [\#124](https://github.com/nicholasjclark/mvgam/issues/124))
- mvgam no longer warns about a model’s design: terms shared by the
  observation and trend formulas, a simplex
  [`jsdgam()`](https://nicholasjclark.github.io/mvgam/reference/jsdgam.md)
  formula without a species term, a phylogeny that is not ultrametric or
  an intercept-only `nmix("poisson_poisson")`
- `dpar` returns a distributional parameter, such as `sigma` in
  `bf(y ~ x, sigma ~ z)`, from `posterior_epred()`,
  [`fitted()`](https://rdrr.io/r/stats/fitted.values.html) and
  [`conditional_effects()`](https://paulbuerkner.com/brms/reference/conditional_effects.brmsfit.html).
  The marginaleffects functions take it too
- A
  [`beta_nb()`](https://nicholasjclark.github.io/mvgam/reference/beta_nb.md)
  response with a lower [`trunc()`](https://rdrr.io/r/base/Round.html)
  bound alone, or with right censoring, made
  [`log_lik()`](https://mc-stan.org/rstantools/reference/log_lik.html),
  [`loo()`](https://mc-stan.org/loo/reference/loo.html) and
  [`residuals()`](https://rdrr.io/r/stats/residuals.html) loop forever.
  They now return (thanks to
  [@chenyangsu](https://github.com/chenyangsu)
  [\#129](https://github.com/nicholasjclark/mvgam/issues/129))
- `posterior_epred()` of a truncated count response evaluates each count
  once. A heavy-tailed
  [`beta_nb()`](https://nicholasjclark.github.io/mvgam/reference/beta_nb.md)
  mean that ran for minutes takes under a second
- The mass functions of three families give an infinite or out-of-range
  count zero probability. COM-Poisson and
  [`beta_nb()`](https://nicholasjclark.github.io/mvgam/reference/beta_nb.md)
  returned `NaN` for an infinite count.
  [`com_binomial()`](https://nicholasjclark.github.io/mvgam/reference/com_binomial.md)
  indexed past its lookup table for a count outside its trials
- The
  [`com_binomial()`](https://nicholasjclark.github.io/mvgam/reference/com_binomial.md)
  distribution function sums each tail on its own. Its upper tail was
  one minus the lower, which gave `NaN` for a bound far above the mean
- Hurdle Poisson and negative binomial means stay finite as `mu`
  approaches zero. The inverse cloglog link keeps its precision for a
  predictor below -30, where it returned zero or a rounded value

## mvgam 2.0.0

CRAN release: 2026-11-27

mvgam now builds its models through ‘brms’. The observation model takes
the full ‘brms’ formula syntax. `trend_formula` specifies the latent
process. Most 1.1.x code needs rewriting. Start with
[`vignette("mvgam_overview")`](https://nicholasjclark.github.io/mvgam/articles/mvgam_overview.md)
and
[`vignette("data")`](https://nicholasjclark.github.io/mvgam/articles/data.md).
The [articles](https://nicholasjclark.github.io/mvgam/articles/) work
through each model class.

### Breaking changes

- Trend constructors go inside `trend_formula`, as in
  `trend_formula = ~ AR(p = 1)`. `n_lv` and `trend_map` are arguments of
  the trend constructors
- Removed arguments: `trend_model`, `use_lv`, `prior_simulation`,
  `return_model_data`, `save_all_pars`, `parallel`
- Data for a model with a trend need a factor series column, even for
  one series
- Renamed families: `nb()` is
  [`negbinomial()`](https://paulbuerkner.com/brms/reference/brmsfamily.html),
  `student_t()` is
  [`student()`](https://paulbuerkner.com/brms/reference/brmsfamily.html),
  `betar()` is
  [`Beta()`](https://paulbuerkner.com/brms/reference/brmsfamily.html)
- The default family is
  [`gaussian()`](https://rdrr.io/r/stats/family.html).
  [`jsdgam()`](https://nicholasjclark.github.io/mvgam/reference/jsdgam.md)
  defaults to [`binomial()`](https://rdrr.io/r/stats/family.html)
- Removed functions, with their replacements: `get_mvgam_priors()`
  ([`get_prior()`](https://nicholasjclark.github.io/mvgam/reference/get_prior.md)),
  `plot_mvgam_*()`
  ([`plot()`](https://rdrr.io/r/graphics/plot.default.html)),
  `compare_mvgams()`
  ([`loo_compare()`](https://mc-stan.org/loo/reference/loo_compare.html)),
  `eval_mvgam()` and `roll_eval_mvgam()`
  ([`lfo_cv()`](https://nicholasjclark.github.io/mvgam/reference/lfo_cv.mvgam.md)),
  `lv_correlations()`
  ([`residual_cor()`](https://nicholasjclark.github.io/mvgam/reference/residual_cor.md)),
  `add_residuals()`
  ([`augment()`](https://generics.r-lib.org/reference/augment.html)),
  `code()`
  ([`stancode()`](https://paulbuerkner.com/brms/reference/stancode.html)),
  `ppc()`
  ([`pp_check()`](https://nicholasjclark.github.io/mvgam/reference/pp_check.mvgam.md))
- `gp()` and `mo()` replace `GP()`, `dynamic()`, `s(bs = "moi")`,
  `s(bs = "mod")`
- Renamed arguments: `incl_autocor` (was `trend_state`), `process_error`
  (was `resample_innovations`), `centred` (was `noncentred`)
- Parameter names follow ‘brms’, as do
  [`summary()`](https://rdrr.io/r/base/summary.html),
  [`coef()`](https://rdrr.io/r/stats/coef.html),
  [`fixef()`](https://rdrr.io/pkg/nlme/man/fixed.effects.html). Trend
  parameters are indexed by series name, as in `sigma_trend[DM]`
- Posterior summaries by default from
  [`irf()`](https://nicholasjclark.github.io/mvgam/reference/irf.mvgam.md),
  [`fevd()`](https://nicholasjclark.github.io/mvgam/reference/fevd.mvgam.md),
  [`stability()`](https://nicholasjclark.github.io/mvgam/reference/stability.mvgam.md).
  Pass `summary = FALSE` for draws
- mvgam no longer re-exports `te()` and `ti()`.
  [`series_to_mvgam()`](https://nicholasjclark.github.io/mvgam/reference/series_to_mvgam.md)
  no longer takes `xts` input
- [`sim_mvgam()`](https://nicholasjclark.github.io/mvgam/reference/sim_mvgam.md)
  is built around named scenarios.
  [`series_to_mvgam()`](https://nicholasjclark.github.io/mvgam/reference/series_to_mvgam.md)
  returns one data frame unless `h` or `train_prop` is given

### New features

- `mvbind()` and `mvbf()` responses share one latent process. See the
  [multivariate](https://nicholasjclark.github.io/mvgam/articles/mvbf.html)
  and [integrated distribution
  model](https://nicholasjclark.github.io/mvgam/articles/idm.html)
  articles
- Imperfect detection through
  [`occ()`](https://nicholasjclark.github.io/mvgam/reference/occ.md) and
  [`nmix()`](https://nicholasjclark.github.io/mvgam/reference/nmix.md),
  each with a multi-season variant. `forecast(type = "latent_state")`
  forecasts occupancy or abundance. See the
  [occupancy](https://nicholasjclark.github.io/mvgam/articles/occupancy.html)
  and
  [N-mixture](https://nicholasjclark.github.io/mvgam/articles/nmix.html)
  articles
- [`jsdgam()`](https://nicholasjclark.github.io/mvgam/reference/jsdgam.md)
  takes traits, trait slopes, a phylogeny and the composition families
  ([`diri()`](https://nicholasjclark.github.io/mvgam/reference/diri.md),
  [`multi()`](https://nicholasjclark.github.io/mvgam/reference/multi.md),
  [`categ()`](https://nicholasjclark.github.io/mvgam/reference/categ.md)).
  Summaries of the fit:
  [`species_effects()`](https://nicholasjclark.github.io/mvgam/reference/species_effects.md),
  [`community()`](https://nicholasjclark.github.io/mvgam/reference/community.md),
  [`residual_cor()`](https://nicholasjclark.github.io/mvgam/reference/residual_cor.md).
  See the [JSDM
  article](https://nicholasjclark.github.io/mvgam/articles/jsdgam.html)
- New dynamics: moving average terms and coefficient pooling in
  [`AR()`](https://nicholasjclark.github.io/mvgam/reference/trend_constructors.md)
  and
  [`VAR()`](https://nicholasjclark.github.io/mvgam/reference/trend_constructors.md),
  hierarchical VARs, the local linear trend
  [`LLT()`](https://nicholasjclark.github.io/mvgam/reference/LLT.md), an
  extended
  [`CAR()`](https://nicholasjclark.github.io/mvgam/reference/trend_constructors.md).
  See the
  [VAR](https://nicholasjclark.github.io/mvgam/articles/var.html) and
  [hierarchical
  VAR](https://nicholasjclark.github.io/mvgam/articles/hierarchical_var.html)
  articles
- Structured factor loadings through `loadings_prior`. Tools to
  interpret the loadings:
  [`active_factors()`](https://nicholasjclark.github.io/mvgam/reference/active_factors.md),
  [`shared_variation()`](https://nicholasjclark.github.io/mvgam/reference/shared_variation.md),
  [`compare_loadings()`](https://nicholasjclark.github.io/mvgam/reference/compare_loadings.md),
  [`ordinate()`](https://nicholasjclark.github.io/mvgam/reference/ordinate.md).
  See
  [`vignette("dfm")`](https://nicholasjclark.github.io/mvgam/articles/dfm.md)
- New families:
  [`tweedie()`](https://nicholasjclark.github.io/mvgam/reference/tweedie.md),
  [`beta_nb()`](https://nicholasjclark.github.io/mvgam/reference/beta_nb.md),
  [`com_binomial()`](https://nicholasjclark.github.io/mvgam/reference/com_binomial.md)
  (mathematics by [@jbogomolovas2](https://github.com/jbogomolovas2)),
  [`mvn()`](https://nicholasjclark.github.io/mvgam/reference/mvn.md),
  [`mvt()`](https://nicholasjclark.github.io/mvgam/reference/mvt.md)
- The ‘brms’ post-processing methods work on mvgam fits. Examples:
  `posterior_predict()`,
  [`log_lik()`](https://mc-stan.org/rstantools/reference/log_lik.html),
  [`update()`](https://rdrr.io/r/stats/update.html),
  [`hypothesis()`](https://paulbuerkner.com/brms/reference/hypothesis.brmsfit.html),
  [`bridge_sampler()`](https://rdrr.io/pkg/bridgesampling/man/bridge_sampler.html)
- [`forecast_uncertainty()`](https://nicholasjclark.github.io/mvgam/reference/forecast_uncertainty.md)
  splits forecast variance by source and horizon.
  [`compare_scores()`](https://nicholasjclark.github.io/mvgam/reference/compare_scores.md)
  and
  [`compare_elpds()`](https://nicholasjclark.github.io/mvgam/reference/compare_elpds.md)
  compare models. See the [forecast evaluation
  article](https://nicholasjclark.github.io/mvgam/articles/forecast_evaluation.html)
- Checks of a model and its data before fitting or prediction:
  [`mvgam_formula()`](https://nicholasjclark.github.io/mvgam/reference/mvgam_formula.md),
  [`mvgam_data()`](https://nicholasjclark.github.io/mvgam/reference/mvgam_data.md),
  [`check_newdata()`](https://nicholasjclark.github.io/mvgam/reference/check_newdata.md)
- [`methods_md()`](https://nicholasjclark.github.io/mvgam/reference/methods_md.md)
  writes a model description.
  [`bibtex()`](https://nicholasjclark.github.io/mvgam/reference/bibtex.md)
  extracts the citation
- Fits with ‘cmdstanr’ 1.0, which drops `cmdstan_model(compile = FALSE)`
- [`pp_check()`](https://nicholasjclark.github.io/mvgam/reference/pp_check.mvgam.md)
  given a `group` draws the type’s `_grouped` variant, one panel per
  group ([\#49](https://github.com/nicholasjclark/mvgam/issues/49))

### Changed defaults

- The `posterior_*()` methods and
  [`fitted()`](https://rdrr.io/r/stats/fitted.values.html) default to
  `process_error = FALSE`, matching
  [`predict()`](https://rdrr.io/r/stats/predict.html)
- Predictions with `incl_autocor = TRUE` refuse times outside the fitted
  times. Use
  [`forecast()`](https://generics.r-lib.org/reference/forecast.html)
- Trend scale priors follow the response’s spread on the link scale, as
  ‘brms’ defaults do

### Deprecations

- `samples` and `burnin` (use `iter` and `warmup`), `lfo_cv(data = )`
  (use `newdata`), `incl_dynamics` (use `incl_autocor`), `by = trend`
  (use `by = lv_axis()`)

### Bug fixes

- Binomial predictions with varying trial counts stay within each
  observation’s total (thanks to
  [@jbogomolovas2](https://github.com/jbogomolovas2))
- [`ensemble()`](https://nicholasjclark.github.io/mvgam/reference/ensemble.mvgam_forecast.md)
  combines
  [`hindcast()`](https://nicholasjclark.github.io/mvgam/reference/hindcast.mvgam.md)
  results
- [`update()`](https://rdrr.io/r/stats/update.html) works when a trend
  argument came from a variable
- Fixes to the Brier and variogram scores
- Fixes to by-factor Gaussian Process predictions and to residual plots
  with missing values (thanks to
  [@StefanoMezzini](https://github.com/StefanoMezzini))

## mvgam 1.1.594

CRAN release: 2026-01-21

### New functionalities

- Restructured
  [`summary.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/summary.mvgam.md)
  to now return an object of class `mvgam_summary` that can be re-used
  for later purposes, or that can be printed with
  [`print.mvgam_summary()`](https://nicholasjclark.github.io/mvgam/reference/summary.mvgam.md)
  ([\#119](https://github.com/nicholasjclark/mvgam/issues/119))
- Added a new function `ordinate.jsdgam()` to plot two-dimensional
  ordinations of site and species scores from latent factor models
  estimated in
  [`jsdgam()`](https://nicholasjclark.github.io/mvgam/reference/jsdgam.md)
- [`residual_cor()`](https://nicholasjclark.github.io/mvgam/reference/residual_cor.md)
  now supports models fitted with
  [`mvgam()`](https://nicholasjclark.github.io/mvgam/reference/mvgam.md)
  in which latent factors were used or in which correlated dynamic
  processes were used
- Added a
  [`summary.mvgam_forecast()`](https://nicholasjclark.github.io/mvgam/reference/mvgam_forecast-class.md)
  function to compute and return prediction intervals of posterior
  hindcasts and forecasts in a `data.frame` format. This will make it
  easier for users to create their own custom plots of hindcast and
  forecast distributions
  ([\#108](https://github.com/nicholasjclark/mvgam/issues/108))
- Added a `mvgam_use_cases` help file to provide links to online
  resources that discuss how to use ‘mvgam’ in practice

### Changing defaults

- The [`forecast()`](https://generics.r-lib.org/reference/forecast.html)
  method is now imported from ‘generics’ to help avoid conflict issues
  with other forecasting packages
- Deprecated the `incl_dynamics` argument in the
  [`loo()`](https://mc-stan.org/loo/reference/loo.html) and
  [`loo_compare()`](https://mc-stan.org/loo/reference/loo_compare.html)
  functions to ensure better consistency in log-likelihood and resulting
  LOO estimates from models with different observation families
- Changed default `type` in
  [`conditional_effects()`](https://paulbuerkner.com/brms/reference/conditional_effects.brmsfit.html)
  to `expected` to match behaviour of ‘brms’

### Bug fixes

- Bug fix to ensure forecast scores are properly computed when plotting
  objects of class `mvgam_forecast` if only a single out-of-sample
  observation was included in `newdata`
  ([\#111](https://github.com/nicholasjclark/mvgam/issues/111))
- Bug fix to ensure offsets supplied with `offset(...)` in formulae are
  correctly incorporated when using `gp()` terms
- Bug fix to ensure piecewise trends are correctly predicted when using
  `process_error = TRUE` in
  [`predict()`](https://rdrr.io/r/stats/predict.html)
- Bug fix to ensure variance of continuous time autoregressive processes
  (using
  [`CAR()`](https://nicholasjclark.github.io/mvgam/reference/trend_constructors.md))
  scales appropriately with time lags
  ([\#107](https://github.com/nicholasjclark/mvgam/issues/107))

### Deprecations

- The `train_times` and `test_times` slots of an `mvgam_forecast` object
  are lists of length `n_series`. This allows for continuous time data
  to be better handled, where some series may have been sampled at
  different timepoints

## mvgam 1.1.51

CRAN release: 2025-03-14

### New functionalities

- Changed default priors for scale parameters (i.e. process errors
  `"sigma"` and observation errors `"sigma_obs"`) to inverse gammas to
  provide more sensible prior regularisation away from zero
- Improved messaging in
  [`summary()`](https://rdrr.io/r/base/summary.html) for better guidance
  on how to investigate poor HMC sampler behaviours
- Converted several more plotting functions to return `ggplot` objects
  in place of base R plots for broader customisation
- Added four new `type`s to the
  [`pp_check()`](https://nicholasjclark.github.io/mvgam/reference/pp_check.mvgam.md)
  function to allow more targeted investigations of randomized quantile
  residual distributions
- Added a
  [`plot.mvgam_residcor()`](https://nicholasjclark.github.io/mvgam/reference/mvgam_residcor-class.md)
  function for nicer plotting of estimated residual correlations from
  `jsdgam` objects
- Added [`summary()`](https://rdrr.io/r/base/summary.html) functions to
  calculate useful posterior summaries from objects of class `mvgam_irf`
  and `mvgam_fevd` (see
  [`?irf`](https://nicholasjclark.github.io/mvgam/reference/irf.mvgam.md)
  and
  [`?fevd`](https://nicholasjclark.github.io/mvgam/reference/fevd.mvgam.md)
  for examples)
- Improved efficiency of
  [`nmix()`](https://nicholasjclark.github.io/mvgam/reference/nmix.md)
  models with some slight restructuring of the model objects
  ([\#102](https://github.com/nicholasjclark/mvgam/issues/102))

### Bug fixes

- Bug fix to ensure piecewise trends are extrapolated the correct number
  of timepoints when forecasting using the
  [`forecast()`](https://generics.r-lib.org/reference/forecast.html)
  function

## mvgam 1.1.4

CRAN release: 2025-02-19

### New functionalities

- Added the
  [`how_to_cite.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/how_to_cite.mvgam.md)
  function to generate a scaffold methods description of fitted models,
  which can hopefully make it easier for users to fully describe their
  programming environment
- Improved various plotting functions by returning `ggplot` objects in
  place of base plots (thanks to
  [@mhollanders](https://github.com/mhollanders)
  [\#38](https://github.com/nicholasjclark/mvgam/issues/38))
- Added the brier score (`score = 'brier'`) as an option in
  [`score.mvgam_forecast()`](https://nicholasjclark.github.io/mvgam/reference/score.mvgam_forecast.md)
  for scoring forecasts of binary variables when using
  `family = bernoulli()`
  ([\#80](https://github.com/nicholasjclark/mvgam/issues/80))
- Added [`augment()`](https://generics.r-lib.org/reference/augment.html)
  function to add residuals and fitted values to an mvgam object’s
  observed data (thanks to [@swpease](https://github.com/swpease)
  [\#83](https://github.com/nicholasjclark/mvgam/issues/83))
- Added support for approximate `gp()` effects with more than one
  covariate and with different kernel functions
  ([\#79](https://github.com/nicholasjclark/mvgam/issues/79))
- Added function
  [`jsdgam()`](https://nicholasjclark.github.io/mvgam/reference/jsdgam.md)
  to estimate Joint Species Distribution Models in which both the latent
  factors and the observation model components can include any of
  mvgam’s complex linear predictor effects. Also added a function
  [`residual_cor()`](https://nicholasjclark.github.io/mvgam/reference/residual_cor.md)
  to compute residual correlation, covariance and precision matrices
  from `jsdgam` models. See
  [`?mvgam::jsdgam`](https://nicholasjclark.github.io/mvgam/reference/jsdgam.md)
  and
  [`?mvgam::residual_cor`](https://nicholasjclark.github.io/mvgam/reference/residual_cor.md)
  for details
- Added a
  [`stability.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/stability.mvgam.md)
  method to compute stability metrics from models fit with Vector
  Autoregressive dynamics
  ([\#21](https://github.com/nicholasjclark/mvgam/issues/21) and
  [\#76](https://github.com/nicholasjclark/mvgam/issues/76))
- Added functionality to estimate hierarchical error correlations when
  using multivariate latent process models and when the data are nested
  among levels of a relevant grouping factor
  ([\#75](https://github.com/nicholasjclark/mvgam/issues/75)); see
  [`?mvgam::AR`](https://nicholasjclark.github.io/mvgam/reference/trend_constructors.md)
  for an example
- Added
  [`ZMVN()`](https://nicholasjclark.github.io/mvgam/reference/ZMVN.md)
  error models for estimating Zero-Mean Multivariate Normal errors;
  convenient for working with non time-series data where latent
  residuals are expected to be correlated (such as when fitting Joint
  Species Distribution Models); see
  [`?mvgam::ZMVN`](https://nicholasjclark.github.io/mvgam/reference/ZMVN.md)
  for examples
- Added a
  [`fevd.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/fevd.mvgam.md)
  method to compute forecast error variance decompositions from models
  fit with Vector Autoregressive dynamics
  ([\#21](https://github.com/nicholasjclark/mvgam/issues/21) and
  [\#76](https://github.com/nicholasjclark/mvgam/issues/76))

### Deprecations

- Arguments removed from primary functions: `use_stan`, `jags_path`,
  `data_train`, `data_test`, `adapt_delta`, `max_treedepth`, `drift`.
  The removal streamlines documentation and reflects the package’s
  mission to deprecate ‘JAGS’ as a suitable backend. Both `adapt_delta`
  and `max_treedepth` should now be supplied in a named
  [`list()`](https://rdrr.io/r/base/list.html) to the new argument
  `control`

### Bug fixes

- Bug fix to ensure
  [`marginaleffects::comparisons`](https://rdrr.io/pkg/marginaleffects/man/comparisons.html)
  functions appropriately recognise internal `rowid` variables
- Updates to ensure `ensemble` provides appropriate weighting of
  forecast draws
  ([\#98](https://github.com/nicholasjclark/mvgam/issues/98))
- Not necessarily a “bug fix”, but this update removes several
  dependencies to lighten installation and improve efficiency of the
  workflow ([\#93](https://github.com/nicholasjclark/mvgam/issues/93))
- Fixed a minor bug in the way `trend_map` recognises levels of the
  `series` factor
- Bug fix to ensure `lfo_cv` recognises the actual times in `time`, just
  in case the user supplies data that doesn’t start at `t = 1`. Also
  updated documentation to better reflect this
- Bug fix to ensure `update.mvgam` captures any `knots` or `trend_knots`
  arguments that were passed to the original model call

## mvgam 1.1.3

CRAN release: 2024-09-04

### New functionalities

- Allow intercepts to be included in process models when `trend_formula`
  is supplied. This breaks the assumption that the process has to be
  zero-centred, adding more modelling flexibility but also potentially
  inducing nonidentifiabilities with respect to any observation model
  intercepts. Thoughtful priors are a must for these models
- Added methods for better alignment with ‘brms’ workflows:
  `standata.mvgam_prefit`, `stancode.mvgam`, `stancode.mvgam_prefit`
- Added ‘gratia’ to *Enhancements* to allow popular methods such as
  `draw()` to be used for ‘mvgam’ models if ‘gratia’ is already
  installed
- Added an
  [`ensemble.mvgam_forecast()`](https://nicholasjclark.github.io/mvgam/reference/ensemble.mvgam_forecast.md)
  method to generate evenly weighted combinations of probabilistic
  forecast distributions
- Added an
  [`irf.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/irf.mvgam.md)
  method to compute Generalized and Orthogonalized Impulse Response
  Functions (IRFs) from models fit with Vector Autoregressive dynamics

### Deprecations

- The `drift` argument has been deprecated. It is now recommended for
  users to include parametric fixed effects of “time” in their
  respective GAM formulae to capture any expected drift effects

### Bug fixes

- Added a new check to ensure that exception messages are only
  suppressed by the `silent` argument if the user’s version of
  ‘cmdstanr’ is adequate
- Updated dependency for ‘brms’ to version \>= ‘2.21.0’. Its
  `read_csv_as_stanfit` now converts ‘cmdstanr’ models to `stanfit`
  objects ([\#70](https://github.com/nicholasjclark/mvgam/issues/70))

## mvgam 1.1.2

CRAN release: 2024-07-01

### New functionalities

- Added options for silencing some of the ‘Stan’ compiler and modeling
  messages using the `silent` argument in
  [`mvgam()`](https://nicholasjclark.github.io/mvgam/reference/mvgam.md)
- Moved a number of packages from ‘Depends’ to ‘Imports’ for simpler
  package loading and fewer potential masking conflicts
- Improved efficiency of the model initialisation by tweaking parameters
  of the underlying ‘mgcv’ `gam` object’s convergence criteria,
  resulting in much faster model setups
- Added an option to use `trend_model = 'None'` in State-Space models,
  increasing flexibility by ensuring the process error evolves as white
  noise ([\#51](https://github.com/nicholasjclark/mvgam/issues/51))
- Added an option to use the non-centred parameterisation for some
  autoregressive trend models, which speeds up mixing most of the time
- Multithreading now supports all observation families apart from
  [`nmix()`](https://nicholasjclark.github.io/mvgam/reference/nmix.md)
- Changed default priors on autoregressive coefficients (AR1, AR2, AR3)
  to enforce stationarity, which is a much more sensible prior in the
  majority of contexts

### Bug fixes

- Fixed a small bug that prevented
  [`conditional_effects.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/conditional_effects.mvgam.md)
  from handling effects with three-way interactions

## mvgam 1.1.1

CRAN release: 2024-05-10

### New functionalities

- Changed indexing of an internal c++ function after Prof Brian
  Ripley’s  
  email: Dear maintainer, Please see the problems shown on
  <https://cran.r-project.org/web/checks/check_results_mvgam.html>.
  Please correct before 2024-05-22 to safely retain your package on
  CRAN. The CRAN Team

## mvgam 1.1.0

CRAN release: 2024-05-06

- First release of `mvgam` to CRAN
