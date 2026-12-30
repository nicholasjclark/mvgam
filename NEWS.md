# mvgam (development version)

* Every trend constructor takes `pooling`, which shares a per-series parameter across series or draws it from a population. `AR(pooling = "hierarchical")` pools each series' innovation scale and coefficients. `pooling = list(sigma = "hierarchical")` pools one component. A grouped trend pools within each level of `gr`. `pooling$ar` replaces `coef_sharing`, whose hierarchical scale `sigma_ar{lag}_trend` is renamed `tau_ar{lag}_trend`
* `distsamp()` fits hierarchical distance sampling models to counts binned by distance from a line or point, with half-normal, negative exponential or hazard-rate detection, availability from repeated visits and a latent trend on abundance. `detection_function()` plots the fitted curve and `bin_distances()` bins raw distances. Two datasets come with it: `bird_distances` (point counts of 16 species in distance bands) and `warbler_counts` (repeated counts of 12 species for `nmix()`)
* `conditional_effects()` takes `conditions`, holding other covariates at chosen values. An offset held at 1 draws a density per unit of area
* `mvgam_data()` plots a detection family's data as unit totals. Sites without an order take the proportion of units above zero and the mean per unit, as the plot of a fit does
* The observation formula takes `se()`, giving each observation a known standard error, as in a Fay-Herriot model of survey estimates
* The observation formula takes `rate()`, scaling a count's mean by an exposure
* `negbinomial2` draws take brms's size `1 / sigma`. Its log-likelihood, residuals and truncated mean run too
* Predictions and log-likelihoods accept a row whose response and addition term (`se()`, `trials()`, `rate()`, `weights()`) are both missing, returning `NA` draws there
* Predictions and forecasts work for a `by = lv_axis()` trend whose loadings `trend_map` fixes (thanks to @GilmourR #131)
* `AR()` factor models with estimated loadings fit with `backend = "rstan"` (thanks to @kletts #130)
* mvgam requires brms 2.22.0 or later. The declared minimum of 2.21.0 could not build mvgam models
* mvgam installs with a brms that lacks `inits()`. Its `inits()` method is registered whenever brms provides the generic
* `trend_effects = TRUE` in `ranef()`, `VarCorr()` or `coef()` reports the
  group-level terms of `trend_formula`.
* `centred = TRUE` samples each latent state with its level, the trend predictor plus the observation intercept. On informative data with every location term in `trend_formula` it mixes far better: a weekly AR(1) on large counts ran six times faster per effective draw (epiforecasts/cityforecasts#114)
* A sparse lag set such as `AR(p = c(1, 12))` starts from zero states before the first. Each early state takes the lags it has, where the first `max(p)` states were independent shocks. Fits of such models change
* `AR()` and `VAR()` refuse a series with no more time points than their largest lag
* `VAR(centred = TRUE)` samples each series' state around its mean, the observation intercept plus the `trend_formula` predictor. The default samples the states around zero, as in 2.0.0. Centring helps when large counts pin the states and every location term is in `trend_formula`
* The far upper tails of COM-Poisson and `tweedie()` are computed directly, where one minus the lower tail rounded to zero
* A `constant()` prior holds a trend parameter at its value, as in brms. `prior(constant(1), class = sigma_trend)` fixes the latent scales of a multivariate probit
* Fixes to `constant()` priors and `mo()` terms, mainly in `trend_formula`
* `conditional_effects(series = )` draws the series it names. It drew the first series whichever was named. Several names draw a panel each
* `species_effects()` takes a named list of fits and compares a covariate's effects across them. Its plots take `species`
* `plot(fit, type = "data")` draws the observed data of any fit
* `jsdgam(n_lv = 0)` fits the species without latent factors, to compare with a factor model
* `plot()` and `summary()` of `residual_cor()` take `series`, to show one species' correlations with every other
* The `Est.Error` of a correlation in `residual_cor()` is the posterior SD of the correlation. It was too large. Estimates and intervals are unchanged
* `lv_axis()` terms work in a model with one latent factor
* The ordered beta family of brms 2.24.0 (`"ordbeta"`) is supported
* A `time` covariate in `trend_formula`, as in `s(time)`, is fitted on the values of `time`. Models whose times are not 1, 2, 3, ... were fitted on the order of the times and should be refitted (thanks to @npatt01 #122)
* `trend_formula` takes matrix covariates, for distributed lag effects (thanks to @matt-w-rees #32)
* `hindcast()` and `forecast()` keep one prediction for each row when a series has several rows at one time
* `log_lik()` and `loo()` support ten more brms families, such as `skew_normal()` and `frechet()` (thanks to @noamross #124)
* mvgam no longer warns about a model's design: terms shared by the observation and trend formulas, a simplex `jsdgam()` formula without a species term, a phylogeny that is not ultrametric or an intercept-only `nmix("poisson_poisson")`
* `dpar` returns a distributional parameter, such as `sigma` in `bf(y ~ x, sigma ~ z)`, from `posterior_epred()`, `fitted()` and `conditional_effects()`. The marginaleffects functions take it too
* A `beta_nb()` response with a lower `trunc()` bound alone, or with right censoring, made `log_lik()`, `loo()` and `residuals()` loop forever. They now return (thanks to @chenyangsu #129)
* `posterior_epred()` of a truncated count response evaluates each count once. A heavy-tailed `beta_nb()` mean that ran for minutes takes under a second
* The mass functions of three families give an infinite or out-of-range count zero probability. COM-Poisson and `beta_nb()` returned `NaN` for an infinite count. `com_binomial()` indexed past its lookup table for a count outside its trials
* The `com_binomial()` distribution function sums each tail on its own. Its upper tail was one minus the lower, which gave `NaN` for a bound far above the mean
* Hurdle Poisson and negative binomial means stay finite as `mu` approaches zero. The inverse cloglog link keeps its precision for a predictor below -30, where it returned zero or a rounded value

# mvgam 2.0.0

mvgam now builds its models through 'brms'. The observation model takes the full 'brms' formula syntax. `trend_formula` specifies the latent process. Most 1.1.x code needs rewriting. Start with `vignette("mvgam_overview")` and `vignette("data")`. The [articles](https://nicholasjclark.github.io/mvgam/articles/) work through each model class.

## Breaking changes
* Trend constructors go inside `trend_formula`, as in `trend_formula = ~ AR(p = 1)`. `n_lv` and `trend_map` are arguments of the trend constructors
* Removed arguments: `trend_model`, `use_lv`, `prior_simulation`, `return_model_data`, `save_all_pars`, `parallel`
* Data for a model with a trend need a factor series column, even for one series
* Renamed families: `nb()` is `negbinomial()`, `student_t()` is `student()`, `betar()` is `Beta()`
* The default family is `gaussian()`. `jsdgam()` defaults to `binomial()`
* Removed functions, with their replacements: `get_mvgam_priors()` (`get_prior()`), `plot_mvgam_*()` (`plot()`), `compare_mvgams()` (`loo_compare()`), `eval_mvgam()` and `roll_eval_mvgam()` (`lfo_cv()`), `lv_correlations()` (`residual_cor()`), `add_residuals()` (`augment()`), `code()` (`stancode()`), `ppc()` (`pp_check()`)
* `gp()` and `mo()` replace `GP()`, `dynamic()`, `s(bs = "moi")`, `s(bs = "mod")`
* Renamed arguments: `incl_autocor` (was `trend_state`), `process_error` (was `resample_innovations`), `centred` (was `noncentred`)
* Parameter names follow 'brms', as do `summary()`, `coef()`, `fixef()`. Trend parameters are indexed by series name, as in `sigma_trend[DM]`
* Posterior summaries by default from `irf()`, `fevd()`, `stability()`. Pass `summary = FALSE` for draws
* mvgam no longer re-exports `te()` and `ti()`. `series_to_mvgam()` no longer takes `xts` input
* `sim_mvgam()` is built around named scenarios. `series_to_mvgam()` returns one data frame unless `h` or `train_prop` is given

## New features
* `mvbind()` and `mvbf()` responses share one latent process. See the [multivariate](https://nicholasjclark.github.io/mvgam/articles/mvbf.html) and [integrated distribution model](https://nicholasjclark.github.io/mvgam/articles/idm.html) articles
* Imperfect detection through `occ()` and `nmix()`, each with a multi-season variant. `forecast(type = "latent_state")` forecasts occupancy or abundance. See the [occupancy](https://nicholasjclark.github.io/mvgam/articles/occupancy.html) and [N-mixture](https://nicholasjclark.github.io/mvgam/articles/nmix.html) articles
* `jsdgam()` takes traits, trait slopes, a phylogeny and the composition families (`diri()`, `multi()`, `categ()`). Summaries of the fit: `species_effects()`, `community()`, `residual_cor()`. See the [JSDM article](https://nicholasjclark.github.io/mvgam/articles/jsdgam.html)
* New dynamics: moving average terms and coefficient pooling in `AR()` and `VAR()`, hierarchical VARs, the local linear trend `LLT()`, an extended `CAR()`. See the [VAR](https://nicholasjclark.github.io/mvgam/articles/var.html) and [hierarchical VAR](https://nicholasjclark.github.io/mvgam/articles/hierarchical_var.html) articles
* Structured factor loadings through `loadings_prior`. Tools to interpret the loadings: `active_factors()`, `shared_variation()`, `compare_loadings()`, `ordinate()`. See `vignette("dfm")`
* New families: `tweedie()`, `beta_nb()`, `com_binomial()` (mathematics by @jbogomolovas2), `mvn()`, `mvt()`
* The 'brms' post-processing methods work on mvgam fits. Examples: `posterior_predict()`, `log_lik()`, `update()`, `hypothesis()`, `bridge_sampler()`
* `forecast_uncertainty()` splits forecast variance by source and horizon. `compare_scores()` and `compare_elpds()` compare models. See the [forecast evaluation article](https://nicholasjclark.github.io/mvgam/articles/forecast_evaluation.html)
* Checks of a model and its data before fitting or prediction: `mvgam_formula()`, `mvgam_data()`, `check_newdata()`
* `methods_md()` writes a model description. `bibtex()` extracts the citation
* Fits with 'cmdstanr' 1.0, which drops `cmdstan_model(compile = FALSE)`
* `pp_check()` given a `group` draws the type's `_grouped` variant, one panel per group (#49)

## Changed defaults
* The `posterior_*()` methods and `fitted()` default to `process_error = FALSE`, matching `predict()`
* Predictions with `incl_autocor = TRUE` refuse times outside the fitted times. Use `forecast()`
* Trend scale priors follow the response's spread on the link scale, as 'brms' defaults do

## Deprecations
* `samples` and `burnin` (use `iter` and `warmup`), `lfo_cv(data = )` (use `newdata`), `incl_dynamics` (use `incl_autocor`), `by = trend` (use `by = lv_axis()`)

## Bug fixes
* Binomial predictions with varying trial counts stay within each observation's total (thanks to @jbogomolovas2)
* `ensemble()` combines `hindcast()` results
* `update()` works when a trend argument came from a variable
* Fixes to the Brier and variogram scores
* Fixes to by-factor Gaussian Process predictions and to residual plots with missing values (thanks to @StefanoMezzini)

# mvgam 1.1.594

## New functionalities
* Restructured `summary.mvgam()` to now return an object of class `mvgam_summary` that can be re-used for later purposes, or that can be printed with `print.mvgam_summary()` (#119)
* Added a new function `ordinate.jsdgam()` to plot two-dimensional ordinations of site and species scores from latent factor models estimated in `jsdgam()`
* `residual_cor()` now supports models fitted with `mvgam()` in which latent factors were used or in which correlated dynamic processes were used
* Added a `summary.mvgam_forecast()` function to compute and return prediction intervals of posterior hindcasts and forecasts in a `data.frame` format. This will make it easier for users to create their own custom plots of hindcast and forecast distributions (#108)
* Added a `mvgam_use_cases` help file to provide links to online resources that discuss how to use 'mvgam' in practice

## Changing defaults
* The `forecast()` method is now imported from 'generics' to help avoid conflict issues with other forecasting packages
* Deprecated the `incl_dynamics` argument in the `loo()` and `loo_compare()` functions to ensure better consistency in log-likelihood and resulting LOO estimates from models with different observation families
* Changed default `type` in `conditional_effects()` to `expected` to match behaviour of 'brms'

## Bug fixes
* Bug fix to ensure forecast scores are properly computed when plotting objects of class `mvgam_forecast` if only a single out-of-sample observation was included in `newdata` (#111)
* Bug fix to ensure offsets supplied with `offset(...)` in formulae are correctly incorporated when using `gp()` terms
* Bug fix to ensure piecewise trends are correctly predicted when using `process_error = TRUE` in `predict()`
* Bug fix to ensure variance of continuous time autoregressive processes (using `CAR()`) scales appropriately with time lags (#107)

## Deprecations
* The `train_times` and `test_times` slots of an `mvgam_forecast` object are lists of length `n_series`. This allows for continuous time data to be better handled, where some series may have been sampled at different timepoints

# mvgam 1.1.51

## New functionalities
* Changed default priors for scale parameters (i.e. process errors `"sigma"` and observation errors `"sigma_obs"`) to inverse gammas to provide more sensible prior regularisation away from zero
* Improved messaging in `summary()` for better guidance on how to investigate poor HMC sampler behaviours
* Converted several more plotting functions to return `ggplot` objects in place of base R plots for broader customisation
* Added four new `type`s to the `pp_check()` function to allow more targeted investigations of randomized quantile residual distributions
* Added a `plot.mvgam_residcor()` function for nicer plotting of estimated residual correlations from `jsdgam` objects 
* Added `summary()` functions to calculate useful posterior summaries from objects of class `mvgam_irf` and `mvgam_fevd` (see `?irf` and `?fevd` for examples)
* Improved efficiency of `nmix()` models with some slight restructuring of the model objects (#102)

## Bug fixes
* Bug fix to ensure piecewise trends are extrapolated the correct number of timepoints when forecasting using the `forecast()` function

# mvgam 1.1.4
## New functionalities
* Added the `how_to_cite.mvgam()` function to generate a scaffold methods description of fitted models, which can hopefully make it easier for users to fully describe their programming environment 
* Improved various plotting functions by returning `ggplot` objects in place of base plots (thanks to @mhollanders #38)
* Added the brier score (`score = 'brier'`) as an option in `score.mvgam_forecast()` for scoring forecasts of binary variables when using `family = bernoulli()` (#80)
* Added `augment()` function to add residuals and fitted values to an mvgam object's observed data (thanks to @swpease #83)
* Added support for approximate `gp()` effects with more than one covariate and with different kernel functions (#79) 
* Added function `jsdgam()` to estimate Joint Species Distribution Models in which both the latent factors and the observation model components can include any of mvgam's complex linear predictor effects. Also added a function `residual_cor()` to compute residual correlation, covariance and precision matrices from `jsdgam` models. See `?mvgam::jsdgam` and `?mvgam::residual_cor` for details
* Added a `stability.mvgam()` method to compute stability metrics from models fit with Vector Autoregressive dynamics (#21 and #76)
* Added functionality to estimate hierarchical error correlations when using multivariate latent process models and when the data are nested among levels of a relevant grouping factor (#75); see `?mvgam::AR` for an example
* Added `ZMVN()` error models for estimating Zero-Mean Multivariate Normal errors; convenient for working with non time-series data where latent residuals are expected to be correlated (such as when fitting Joint Species Distribution Models); see `?mvgam::ZMVN` for examples
* Added a `fevd.mvgam()` method to compute forecast error variance decompositions from models fit with Vector Autoregressive dynamics (#21 and #76)

## Deprecations
* Arguments removed from primary functions: `use_stan`, `jags_path`, `data_train`, `data_test`, `adapt_delta`, `max_treedepth`, `drift`. The removal streamlines documentation and reflects the package's mission to deprecate 'JAGS' as a suitable backend. Both `adapt_delta` and `max_treedepth` should now be supplied in a named `list()` to the new argument `control`

## Bug fixes
* Bug fix to ensure `marginaleffects::comparisons` functions appropriately recognise internal `rowid` variables
* Updates to ensure `ensemble` provides appropriate weighting of forecast draws (#98)
* Not necessarily a "bug fix", but this update removes several dependencies to lighten installation and improve efficiency of the workflow (#93)
* Fixed a minor bug in the way `trend_map` recognises levels of the `series` factor
* Bug fix to ensure `lfo_cv` recognises the actual times in `time`, just in case the user supplies data that doesn't start at `t = 1`. Also updated documentation to better reflect this
* Bug fix to ensure `update.mvgam` captures any `knots` or `trend_knots` arguments that were passed to the original model call

# mvgam 1.1.3
## New functionalities
* Allow intercepts to be included in process models when `trend_formula` is supplied. This breaks the assumption that the process has to be zero-centred, adding more modelling flexibility but also potentially inducing nonidentifiabilities with respect to any observation model intercepts. Thoughtful priors are a must for these models
* Added methods for better alignment with 'brms' workflows: `standata.mvgam_prefit`, `stancode.mvgam`, `stancode.mvgam_prefit`
* Added 'gratia' to *Enhancements* to allow popular methods such as `draw()` to be used for 'mvgam' models if 'gratia' is already installed
* Added an `ensemble.mvgam_forecast()` method to generate evenly weighted combinations of probabilistic forecast distributions
* Added an `irf.mvgam()` method to compute Generalized and Orthogonalized Impulse Response Functions (IRFs) from models fit with Vector Autoregressive dynamics

## Deprecations
* The `drift` argument has been deprecated. It is now recommended for users to include parametric fixed effects of "time" in their respective GAM formulae to capture any expected drift effects

## Bug fixes
* Added a new check to ensure that exception messages are only suppressed by the `silent` argument if the user's version of 'cmdstanr' is adequate
* Updated dependency for 'brms' to version >= '2.21.0'. Its `read_csv_as_stanfit` now converts 'cmdstanr' models to `stanfit` objects (#70)

# mvgam 1.1.2
## New functionalities
* Added options for silencing some of the 'Stan' compiler and modeling messages using the `silent` argument in `mvgam()`
* Moved a number of packages from 'Depends' to 'Imports' for simpler package loading and fewer potential masking conflicts
* Improved efficiency of the model initialisation by tweaking parameters of the underlying 'mgcv' `gam` object's convergence criteria, resulting in much faster model setups
* Added an option to use `trend_model = 'None'` in State-Space models, increasing flexibility by ensuring the process error evolves as white noise (#51)
* Added an option to use the non-centred parameterisation for some autoregressive trend models,
which speeds up mixing most of the time
* Multithreading now supports all observation families apart from `nmix()`
* Changed default priors on autoregressive coefficients (AR1, AR2, AR3) to enforce
stationarity, which is a much more sensible prior in the majority of contexts

## Bug fixes
* Fixed a small bug that prevented `conditional_effects.mvgam()` from handling effects with three-way interactions

# mvgam 1.1.1
## New functionalities
* Changed indexing of an internal c++ function after Prof Brian Ripley’s   
  email: Dear maintainer, Please see the problems shown on 
  https://cran.r-project.org/web/checks/check_results_mvgam.html. Please correct   before 2024-05-22 to safely retain your package on CRAN. The CRAN Team
  
# mvgam 1.1.0
* First release of `mvgam` to CRAN
