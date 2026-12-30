# Display conditional effects of predictors for mvgam models

Plots how the prediction changes with each predictor, holding the other
predictors at typical values. Predictors of the observation and trend
formulas both count, as do interactions of up to three terms. Each
effect gets one panel, drawn by
[`marginaleffects::plot_predictions()`](https://rdrr.io/pkg/marginaleffects/man/plot_predictions.html).

[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) returns
the numbers the panels plot, one row per grid point of each effect. Use
it to build a custom plot, overlay several fits or compare with a known
truth. The columns are:

- `resp`, the response, for a multivariate fit alone.

- `effect`, the predictor the panel varies.

- `estimate__`, `lower__` and `upper__`, the prediction and its
  interval, named as in brms and
  [`conditional_smooths.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/conditional_smooths.mvgam.md).

- The other grid columns that marginaleffects filled.

## Usage

``` r
# S3 method for class 'mvgam'
conditional_effects(
  x,
  effects = NULL,
  type = "expected",
  points = FALSE,
  rug = FALSE,
  process_error = FALSE,
  series = NULL,
  resp = NULL,
  dpar = NULL,
  ...,
  conditions = NULL
)

# S3 method for class 'mvgam_conditional_effects'
plot(x, plot = TRUE, ask = FALSE, ...)

# S3 method for class 'mvgam_conditional_effects'
print(x, ...)

# S3 method for class 'mvgam_conditional_effects'
as.data.frame(x, row.names = NULL, optional = FALSE, ...)
```

## Arguments

- x:

  A fitted `mvgam` object. The
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html),
  [`print()`](https://rdrr.io/r/base/print.html) and
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) methods
  take the `mvgam_conditional_effects` object that
  [`conditional_effects()`](https://paulbuerkner.com/brms/reference/conditional_effects.brmsfit.html)
  returns.

- effects:

  Optional character vector of effects to plot. If `NULL` (the default),
  all main effects and interactions in the formulas are detected
  automatically. A panel of the detection probability, the latent state
  or a `dpar` takes only the effects of that quantity's own formulas.
  The state's formulas include the trend formula.

- type:

  Scale of predictions. One of `"response"` (outcome scale with
  observation-process noise), `"link"` (link-scale linear predictor),
  `"expected"` (E\[Y\]; default), or one of the family-specific scales
  handled by
  [`predict.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/predict.mvgam.md):
  `"variance"`, `"latent_state"`, `"detection"`. For
  [`occ()`](https://nicholasjclark.github.io/mvgam/reference/occ.md),
  [`nmix()`](https://nicholasjclark.github.io/mvgam/reference/nmix.md)
  and
  [`distsamp()`](https://nicholasjclark.github.io/mvgam/reference/distsamp.md),
  `"latent_state"` plots the state apart from detection: the probability
  of occupancy `psi`, or the expected abundance `lambda`. `"detection"`
  plots the detection probability: `p`, or the probability of recording
  an individual in a
  [`distsamp()`](https://nicholasjclark.github.io/mvgam/reference/distsamp.md)
  strip.

- points:

  Logical or numeric. If `TRUE` (or a non-zero alpha between 0 and 1),
  raw observations are overlaid on the plot. The overlay applies where
  the drawn quantity shares the observations' scale, which covers
  `type = "response"` and `type = "expected"`.

- rug:

  Logical. If `TRUE`, rug tick marks are drawn along the axes, on the
  same scales the points overlay applies to.

- process_error:

  Logical. Passed to
  [`plot_predictions()`](https://rdrr.io/pkg/marginaleffects/man/plot_predictions.html)
  / `get_predict.mvgam`. With the default `FALSE` the trend contributes
  its covariate part. The panel then shows the covariate effect with the
  latent process held out. `TRUE` adds innovations drawn from the
  trend's long-run spread. The band then widens by that spread.

- series:

  Which series the panels show. `NULL` (the default) draws one panel per
  effect at the reference series, as brms does for a grouping factor. A
  factor model whose `trend_formula` uses
  [`lv_axis()`](https://nicholasjclark.github.io/mvgam/reference/lv_axis.md)
  gives each series its own effect. `NULL` then draws a panel per
  series. `"all"` draws a panel per series for any model. Names or
  integer positions choose the series to draw. One series fills the
  panel. Several take a panel each. `points` then shows the observations
  of the series drawn.

- resp:

  Character specifying which response variable for multivariate models.
  NULL (default) returns predictions for all responses.

- dpar:

  Character naming a distributional parameter with a formula of its own,
  such as `sigma` in `bf(y ~ x, sigma ~ z)`. The panels then draw that
  parameter in place of the response, as
  [`posterior_epred.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/posterior_epred.mvgam.md)
  returns it. `type = "expected"` (the default) and `"response"` draw it
  on its own scale, `"link"` on its link scale. The parameter is off the
  observations' scale. `points` and `rug` then draw nothing.

- ...:

  For
  [`conditional_effects()`](https://paulbuerkner.com/brms/reference/conditional_effects.brmsfit.html),
  further arguments of
  [`marginaleffects::plot_predictions()`](https://rdrr.io/pkg/marginaleffects/man/plot_predictions.html).
  A name that function does not take is refused. The
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) and
  [`print()`](https://rdrr.io/r/base/print.html) methods ignore them.
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) refuses
  them.

- conditions:

  Optional named list of values at which to hold other covariates, such
  as `list(area = 1)`. Each panel predicts at these values in place of
  the covariate's mean or most common level. A covariate given several
  values draws a line for each, as a second effect does. An offset held
  at 1 puts a density on a per-unit scale.

- plot:

  Logical. If `TRUE` (default), draws each plot; otherwise returns the
  list invisibly so callers can post-process.

- ask:

  Logical. If `TRUE`, prompts before each new plot.

- row.names, optional:

  Ignored.

## Value

An object of class `mvgam_conditional_effects`: a named list with one
`ggplot` per effect, drawn by the `plot` and `print` methods.

The [`plot()`](https://rdrr.io/r/graphics/plot.default.html) method
returns, invisibly, a flat named list of ggplot objects, as
[`brms::conditional_effects()`](https://paulbuerkner.com/brms/reference/conditional_effects.brmsfit.html)
plots return one. A multivariate fit's panels are named
`<response>.<effect>`, response by response.

## References

Arel-Bundock, V., Greifer, N. and Heiss, A. (2024). How to interpret
statistical models using marginaleffects for R and Python. *Journal of
Statistical Software*, 111(9):1-32.
[doi:10.18637/jss.v111.i09](https://doi.org/10.18637/jss.v111.i09)

## See also

[`marginaleffects::predictions()`](https://rdrr.io/pkg/marginaleffects/man/predictions.html)
returns the plotted values as a data frame.
[`marginaleffects::avg_slopes()`](https://rdrr.io/pkg/marginaleffects/man/slopes.html)
and
[`marginaleffects::avg_comparisons()`](https://rdrr.io/pkg/marginaleffects/man/comparisons.html)
summarise effects as numbers.
[`posterior_epred.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/posterior_epred.mvgam.md)
computes the expected values the panels draw.
[`pp_check.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/pp_check.mvgam.md)
checks the fit against the data. The [overview
vignette](https://nicholasjclark.github.io/mvgam/articles/mvgam_overview.html)
interprets effects in both formulas.

Other predictions:
[`conditional_smooths.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/conditional_smooths.mvgam.md),
[`fitted.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/fitted.mvgam.md),
[`hindcast()`](https://nicholasjclark.github.io/mvgam/reference/hindcast.mvgam.md),
[`posterior_epred.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/posterior_epred.mvgam.md),
[`posterior_linpred.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/posterior_linpred.mvgam.md),
[`posterior_predict.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/posterior_predict.mvgam.md),
[`posterior_smooths.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/posterior_smooths.mvgam.md),
[`predict.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/predict.mvgam.md),
[`predictive_error.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/predictive_error.mvgam.md),
[`predictive_interval.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/predictive_interval.mvgam.md)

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

# The effect of x on the expected count, with the observations
conditional_effects(mod, points = TRUE)


# The same effect on the log link scale
conditional_effects(mod, type = "link")


# A covariate of the observation SD, drawn as the SD itself
gaus <- sim_mvgam(family = gaussian(), n_series = 1L,
                  n_timepoints = 120L, trend_model = AR())$data_train
gaus$weather <- rnorm(nrow(gaus))
mod_sigma <- mvgam(bf(y ~ 1, sigma ~ weather),
                   trend_formula = ~ s(x, k = 5) + AR(p = 1),
                   data = gaus, family = gaussian(),
                   chains = 2, silent = 2)
#> Warning: 157 of 2000 (7.8%) transitions ended with a divergence.
#> See https://mc-stan.org/misc/warnings for details.
#> Warning: 2 of 2 chains had an E-BFMI less than 0.3.
#> See https://mc-stan.org/misc/warnings for details.
conditional_effects(mod_sigma, effects = "weather", dpar = "sigma")


# The average slope of the expected count with respect to x
marginaleffects::avg_slopes(mod, variables = "x", type = "expected")
#> 
#>  Estimate 2.5 % 97.5 %
#>     -1.07 -1.99 -0.264
#> 
#> Term: x
#> Type: expected
#> Comparison: dY/dX
#> 

# Next: marginaleffects::plot_predictions() draws custom effect
# displays, such as one covariate conditional on another
# }
```
