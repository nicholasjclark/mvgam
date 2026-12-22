# MCMC plots of mvgam parameters with bayesplot

Draws any bayesplot MCMC plot of the posterior, as
[`brms::mcmc_plot()`](https://paulbuerkner.com/brms/reference/mcmc_plot.brmsfit.html)
does. Without `variable`, the plot shows the parameters
[`pairs.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/pairs.mvgam.md)
shows: the population coefficients, the family parameters, the variance
components and the trend parameters. The default `"intervals"` and
`"areas"` plots then stack one panel per group, each on its own axis.
The factor loadings are drawn when `variable` names them, such as
`variable = "Z_tilde"`.

## Usage

``` r
# S3 method for class 'mvgam'
mcmc_plot(object, type = "intervals", variable = NULL, regex = FALSE, ...)
```

## Arguments

- object:

  A fitted `mvgam` object.

- type:

  The plot type, the name of a bayesplot `mcmc_*()` function without its
  prefix.
  [`bayesplot::available_mcmc()`](https://mc-stan.org/bayesplot/reference/available_ppc.html)
  lists them. The default `"intervals"` shows posterior intervals.
  `"trace"` and `"rank_overlay"` check mixing. `"nuts_energy"` and the
  other `"nuts_*"` types diagnose the sampler.

- variable:

  Either a keyword shortcut, a character vector of parameter names, or
  (when `regex = TRUE`) a vector of regular expressions. Recognised
  keywords:

  - `"betas"`: population-level coefficients, the set
    [`brms::fixef()`](https://paulbuerkner.com/brms/reference/fixef.brmsfit.html)
    reports (`b_*`, `bs_*`, `bsp_*` and `bcs_*`).

  - `"obs_params"`: observation-family distributional parameters
    (`sigma`, `phi`, `shape`, ...).

  - `"smooth_params"`: smooth-term standard deviations (`sds_*`).

  - `"trend_betas"`: the trend formula's population-level coefficients
    (`b_*_trend`, `bs_*_trend` and `bsp_*_trend`).

  - `"trend_params"`: trend-dynamics parameters (autoregressive
    coefficients, innovation SDs, ...).

  - `"trend_smooth_params"`: trend-side smooth SDs.

  `NULL` (the default) returns every parameter. A bare vector name, such
  as `"sigma_trend"`, selects every element. Group-level effects, factor
  loadings and latent states have no keyword. Select them by name.
  [`variables.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/index-mvgam.md)
  lists the names a fit holds.

- regex:

  Logical. When `TRUE`, each entry of `variable` is treated as a regular
  expression and any parameter matching at least one pattern is
  selected. Keyword shortcuts are still honoured. Defaults to `FALSE`.

- ...:

  Further arguments to the bayesplot function, such as `prob` for
  `"intervals"` or `true` for the `"recover_*"` types.

## Value

A `ggplot` object, a `patchwork` of stacked panels for the default
`"intervals"` and `"areas"` plots of several groups, or a
`bayesplot_grid` for `"pairs"` and `"combo"`.

## See also

[mvgam_draws](https://nicholasjclark.github.io/mvgam/reference/mvgam_draws.md)
lists the shortcuts `variable` accepts, such as `"trend_params"`.
[`pairs.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/pairs.mvgam.md)
plots the joint posterior. See the [bayesplot MCMC
overview](https://mc-stan.org/bayesplot/reference/MCMC-overview.html).

Other posterior summaries:
[`VarCorr.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/VarCorr.mvgam.md),
[`bibtex()`](https://nicholasjclark.github.io/mvgam/reference/bibtex.md),
[`how_to_cite.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/how_to_cite.mvgam.md),
[`hypothesis.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/hypothesis.mvgam.md),
[`index-mvgam`](https://nicholasjclark.github.io/mvgam/reference/index-mvgam.md),
[`methods_md()`](https://nicholasjclark.github.io/mvgam/reference/methods_md.md),
[`mvgam_draws`](https://nicholasjclark.github.io/mvgam/reference/mvgam_draws.md),
[`pairs.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/pairs.mvgam.md),
[`posterior_interval.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/posterior_interval.mvgam.md),
[`ranef.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/ranef.mvgam.md),
[`smooths.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/smooths.mvgam.md),
[`summary.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/summary.mvgam.md)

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

# Posterior intervals of the trend parameters
mcmc_plot(mod, variable = "trend_params", type = "intervals")


# Rank histograms of the same parameters check that the chains mix
mcmc_plot(mod, variable = "trend_params", type = "rank_overlay")


# Next, pairs() shows how the parameters covary
# }
```
