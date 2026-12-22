# Posterior detection function of a distance-sampling fit

The detection function \\g(x)\\ of a
[`distsamp()`](https://nicholasjclark.github.io/mvgam/reference/distsamp.md)
fit gives the probability of detecting an individual at distance \\x\\
from the line or point. `detection_function()` returns its posterior
median and interval over a grid of distances.

## Usage

``` r
detection_function(
  object,
  newdata = NULL,
  distance = NULL,
  probs = c(0.025, 0.975),
  ndraws = NULL,
  draw_ids = NULL
)

# S3 method for class 'mvgam_detection_function'
plot(x, ...)
```

## Arguments

- object:

  A fitted `mvgam` with a
  [`distsamp()`](https://nicholasjclark.github.io/mvgam/reference/distsamp.md)
  family

- newdata:

  Optional `data.frame` holding the covariates of the `sigma` and
  `shape` formulas, one curve per row. `NULL` (the default) averages
  over the fitted visits.

- distance:

  Optional numeric distances at which to evaluate the curve. Defaults to
  101 points from 0 to the widest strip.

- probs:

  Interval probabilities. Defaults to `c(0.025, 0.975)`.

- ndraws, draw_ids:

  The number of posterior draws to use, or their indices. Give at most
  one. `NULL` for both uses every draw.

- x:

  An `mvgam_detection_function` object

- ...:

  Unused

## Value

A `data.frame` of class `mvgam_detection_function` with one row per
curve and distance: `curve`, `distance`, the posterior median `Q50` and
the interval bounds, as `Q2.5` and `Q97.5` for the default `probs`. With
`newdata`, `curve` labels each row by its `sigma` and `shape`
covariates. Without `newdata`, the attribute `bands` holds the histogram
that [`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws.

## Details

Without `newdata` the function averages \\g(x)\\ over the fitted visits
in each draw. A `sigma` or `shape` formula gives each visit its own
curve. The average is then the detection function of the surveys as a
whole. [`plot()`](https://rdrr.io/r/graphics/plot.default.html) adds the
observed counts as a histogram: the bar of a band is its count divided
by the proportion of the strip it covers, scaled to the average
detection probability. Bars that follow the curve support the key
(Buckland et al. 2001).

With `newdata` each row gives one curve, from the covariates of `sigma`
and `shape` in that row.

## References

Buckland, S. T., Anderson, D. R., Burnham, K. P., Laake, J. L.,
Borchers, D. L. and Thomas, L. (2001). *Introduction to Distance
Sampling*. Oxford University Press.

## See also

[`distsamp()`](https://nicholasjclark.github.io/mvgam/reference/distsamp.md).
The [distance sampling
article](https://nicholasjclark.github.io/mvgam/articles/distance.html)
checks a fitted detection function against band counts.

## Author

Nicholas J Clark

## Examples

``` r
# \dontrun{
simdat <- sim_closure_unit_data(family = distsamp(), n_sites = 60L,
                                n_visits = 1L, seed = 3L)
mod <- mvgam(bf(y ~ env, sigma ~ tod_c), data = simdat$data_train,
             family = distsamp(), chains = 2, silent = 2)
# The detection function averaged over the surveys, with the counts
plot(detection_function(mod))


# Early and late in the day
plot(detection_function(mod, newdata = data.frame(tod_c = c(-4, 4))))

# }
```
