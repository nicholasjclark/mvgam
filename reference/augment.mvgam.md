# Augment an `mvgam` object's training data with fitted values and residuals

The training data with posterior summaries of the fitted value and
residual of each row, under broom's column names.

## Usage

``` r
# S3 method for class 'mvgam'
augment(
  x,
  robust = FALSE,
  conf.int = TRUE,
  conf.level = 0.95,
  resp = NULL,
  ...
)
```

## Arguments

- x:

  A fitted `mvgam` object.

- robust:

  Logical. If `FALSE` (the default), uses mean and standard deviation
  for summaries. If `TRUE`, uses median and median absolute deviation
  (MAD).

- conf.int:

  Logical. `TRUE` (the default) adds the credible interval columns
  `.lower`, `.upper`, `.resid.lower` and `.resid.upper`.

- conf.level:

  Numeric. Probability covered by the credible interval reported in
  `conf.low` / `conf.high`. Defaults to `0.95`.

- resp:

  Character specifying which response variable for multivariate models.
  NULL (default) returns predictions for all responses.

- ...:

  Unused. Anything passed here is refused.

## Value

A tibble (or `list`, when `class(x$data) == "list"`) with the original
training data plus:

- `.observed` – the response value.

- `.fitted` – the posterior mean (or median) fitted value.

- `.se.fit` – the posterior standard deviation (or MAD) of the fitted
  value.

- `.lower`, `.upper` – the lower / upper bound of the `conf.level`
  credible interval for `.fitted`. Present only when `conf.int = TRUE`.

- `.resid` – the posterior mean (or median) residual.

- `.resid.se` – the posterior standard deviation (or MAD) of the
  residual.

- `.resid.lower`, `.resid.upper` – the residual credible interval
  bounds. Present only when `conf.int = TRUE`.

- `.unit` – only for closure-unit families
  ([`nmix()`](https://nicholasjclark.github.io/mvgam/reference/nmix.md),
  [`occ()`](https://nicholasjclark.github.io/mvgam/reference/occ.md),
  [`distsamp()`](https://nicholasjclark.github.io/mvgam/reference/distsamp.md)):
  the closure-unit ID this row belongs to. Rows sharing the same `.unit`
  share the same `.resid*` columns (see below).

## Closure-unit families ([`nmix()`](https://nicholasjclark.github.io/mvgam/reference/nmix.md), [`occ()`](https://nicholasjclark.github.io/mvgam/reference/occ.md), [`distsamp()`](https://nicholasjclark.github.io/mvgam/reference/distsamp.md))

`.fitted` is the expected count of each row: `psi * p` for
[`occ()`](https://nicholasjclark.github.io/mvgam/reference/occ.md),
`lambda * p` for
[`nmix()`](https://nicholasjclark.github.io/mvgam/reference/nmix.md) and
`lambda` times the band's cell probability for
[`distsamp()`](https://nicholasjclark.github.io/mvgam/reference/distsamp.md).
[`residuals.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/residuals.mvgam.md)
computes one residual per closure unit, a site in a season, from the PIT
of the summed visit counts. Each visit row of a unit repeats that
residual. The `.unit` column names the unit.

## See also

[`fitted.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/fitted.mvgam.md),
[`residuals.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/residuals.mvgam.md)

Other tidiers:
[`glance.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/glance.mvgam.md),
[`tidy.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/tidy.mvgam.md)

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

# The training data with fitted values and residuals appended
aug <- augment(mod)
head(aug)
#> # A tibble: 6 × 13
#>       y series    time      x .observed .fitted .se.fit .lower .upper  .resid
#>   <int> <fct>    <int>  <dbl>     <int>   <dbl>   <dbl>  <dbl>  <dbl>   <dbl>
#> 1     2 series_1     1  0.841         2    2.24   0.981  0.855   4.51  0.0327
#> 2    14 series_1     2 -1.02         14   12.8    3.09   7.50   19.8   0.433 
#> 3     6 series_1     3 -0.441         6    6.07   1.88   3.09   10.2   0.111 
#> 4     1 series_1     4 -1.63          1    4.29   1.52   1.88    7.87 -1.68  
#> 5     5 series_1     5  1.85          5    3.78   1.45   1.60    7.28  0.758 
#> 6     5 series_1     6 -1.96          5    5.13   1.73   2.39    9.08  0.0998
#> # ℹ 3 more variables: .resid.se <dbl>, .resid.lower <dbl>, .resid.upper <dbl>

# Residuals against fitted values, from one tibble
library(ggplot2)
ggplot(aug, aes(.fitted, .resid)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_point(colour = "#8F2727", alpha = 0.6) +
  labs(x = "Fitted", y = "Residual") +
  mvgam_theme()


# Next, glance() summarises the whole fit in one row
# }
```
