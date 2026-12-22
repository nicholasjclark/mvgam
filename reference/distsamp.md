# Distance sampling family for counts by distance band

For surveys that record how far each detected individual was from a line
or a point, binned into distance bands. Detection falls with distance.
The band counts then estimate both the detection function and the
abundance (Buckland et al. 2001). The data hold one row per band and
visit. The rows sharing a `series` and a `time` belong to one closure
unit, whose abundance `M` is Poisson with mean `mu`. The likelihood
marginalises each unit's abundance (Royle, Dawson and Bates 2004). The
abundance can follow an mvgam trend through `trend_formula`.

## Usage

``` r
distsamp(
  transect = c("line", "point"),
  key = c("halfnormal", "negexp", "hazard"),
  availability = FALSE,
  multi_season = FALSE
)
```

## Arguments

- transect:

  `"line"` (the default) or `"point"`, the survey geometry. An
  individual within the strip is placed uniformly along a line, or
  uniformly over the disc around a point.

- key:

  The detection function: `"halfnormal"` (the default) \\g(x) =
  \exp(-x^2 / 2\sigma^2)\\, `"negexp"` \\g(x) = \exp(-x / \sigma)\\, or
  `"hazard"` \\g(x) = 1 - \exp(-(x / \sigma)^{-b})\\ with a shape `b`
  estimated as the parameter `shape`.

- availability:

  Logical. `TRUE` estimates `phi`, the probability that an individual
  present is available for detection on a visit. Animals that dive, call
  intermittently or leave the plot between visits are available on only
  some of them (Chandler, Royle and King 2011). It needs repeated
  visits.

- multi_season:

  Logical. `TRUE` keys a closure unit on `(series, site, time)`, for
  several seasons of visits to each site. The data then need a `site`
  column, which
  [`pivot_detection_array()`](https://nicholasjclark.github.io/mvgam/reference/pivot_detection_array.md)
  creates from a four-dimensional array with
  `multi_season = "hierarchical"`. Each unit holds the visits of one
  site in one season.

## Value

A family object to pass to
[`mvgam()`](https://nicholasjclark.github.io/mvgam/reference/mvgam.md).

## Details

`bf(y ~ habitat, sigma ~ observer)` models abundance and the scale of
the detection function, each with its own formula. `mu` takes the log
link. `offset(log(area))` in the abundance formula turns it into a
density. [`predict()`](https://rdrr.io/r/stats/predict.html) with
`type = "latent_state"` gives each unit's abundance given its counts.
`type = "detection"` gives the probability that an individual in the
strip is recorded on a visit.

## Data layout

Each row holds the count `y` of individuals detected in one distance
band on one visit. Two columns give the band: `dist_lo` and `dist_hi`,
in the same units. Every band of a unit appears on every visit, with a
zero where nothing was seen. The largest `dist_hi` of a unit is its
strip width `w`. Detections beyond it are truncated. A unit surveyed
more than once needs a `visit` column numbering its visits.

The abundance covers the whole strip, from the line or point out to `w`.
A unit whose nearest band starts above 0 recorded no individual closer
than that band. The likelihood then counts those individuals as
undetected.

## Visits and availability

A unit surveyed once takes the closed form. Each band count is Poisson
with mean `mu * phi * pi`, where `pi` is the band's detection
probability. Several visits to a unit share its abundance. The
likelihood then sums over the abundance up to the cap, as
[`nmix()`](https://nicholasjclark.github.io/mvgam/reference/nmix.md)
does. Each visit's counts are multinomial given the abundance. A `cap`
column sets the cap. Without one the cap is a unit's largest visit total
plus 100.
[`latent_N_saturation()`](https://nicholasjclark.github.io/mvgam/reference/latent_N_saturation.md)
reports a cap that binds. With `availability = FALSE`, `phi` is 1 and
every individual present is available on every visit.

## Priors

`sigma` is on the scale of the distances, with a log link. Its default
prior centres it on half the widest strip `w`:
`lognormal(log(w / 2), 1)` as a scalar, or `normal(log(w / 2), 1)` on
its intercept with a formula. `phi` takes the priors of the detection
probability of
[`nmix()`](https://nicholasjclark.github.io/mvgam/reference/nmix.md).
The hazard-rate `shape` takes `lognormal(log(2), 0.5)`.
[`get_prior()`](https://nicholasjclark.github.io/mvgam/reference/get_prior.md)
lists the defaults for the data.

## Identification

The distances identify the detection function. The detection probability
follows from it. One survey per unit then separates abundance from
detection. Only repeated visits identify `phi`. `availability = TRUE` is
refused when no unit has more than one visit.

## Threading

The density sums over units through Stan's `reduce_sum()`. Fitting with
`threads = 2` or more splits the units across threads.

## References

Buckland, S. T., Anderson, D. R., Burnham, K. P., Laake, J. L.,
Borchers, D. L. and Thomas, L. (2001). *Introduction to Distance
Sampling*. Oxford University Press.

Royle, J. A., Dawson, D. K. and Bates, S. (2004). Modeling abundance
effects in distance sampling. *Ecology*, 85, 1591-1597.
[doi:10.1890/03-3127](https://doi.org/10.1890/03-3127)

Chandler, R. B., Royle, J. A. and King, D. I. (2011). Inference about
density and temporary emigration in unmarked populations. *Ecology*, 92,
1429-1435. [doi:10.1890/10-2433.1](https://doi.org/10.1890/10-2433.1)

## See also

[`nmix()`](https://nicholasjclark.github.io/mvgam/reference/nmix.md) and
[`occ()`](https://nicholasjclark.github.io/mvgam/reference/occ.md) for
the other detection families.
[`bin_distances()`](https://nicholasjclark.github.io/mvgam/reference/bin_distances.md)
bins a table of detection distances.
[`detection_function()`](https://nicholasjclark.github.io/mvgam/reference/detection_function.md)
plots the fitted detection function. The [distance sampling
article](https://nicholasjclark.github.io/mvgam/articles/distance.html)
fits one species, a community and a multi-year survey.

Other observation families:
[`beta_nb()`](https://nicholasjclark.github.io/mvgam/reference/beta_nb.md),
[`categ()`](https://nicholasjclark.github.io/mvgam/reference/categ.md),
[`com_binomial()`](https://nicholasjclark.github.io/mvgam/reference/com_binomial.md),
[`diri()`](https://nicholasjclark.github.io/mvgam/reference/diri.md),
[`multi()`](https://nicholasjclark.github.io/mvgam/reference/multi.md),
[`mvgam_families`](https://nicholasjclark.github.io/mvgam/reference/mvgam_families.md),
[`mvn()`](https://nicholasjclark.github.io/mvgam/reference/mvn.md),
[`mvt()`](https://nicholasjclark.github.io/mvgam/reference/mvt.md),
[`nmix()`](https://nicholasjclark.github.io/mvgam/reference/nmix.md),
[`occ()`](https://nicholasjclark.github.io/mvgam/reference/occ.md),
[`tweedie()`](https://nicholasjclark.github.io/mvgam/reference/tweedie.md)

## Examples

``` r
# Counts in four distance bands from 60 line transects, each walked
# once. The state `mu` is the expected number of individuals in the
# strip and `sigma` the scale of the detection function.
simdat <- sim_closure_unit_data(
  family = distsamp(), n_species = 1L, n_sites = 60L, n_visits = 1L,
  dist_breaks = c(0, 10, 25, 45, 70), seed = 3L
)
head(simdat$data_train)
#>   visit site series time dist_lo dist_hi y cap        env    tod_c
#> 1     1    1   sp_1    1       0      10 1  30 -0.9619334 2.602237
#> 2     1    1   sp_1    1      10      25 0  30 -0.9619334 2.602237
#> 3     1    1   sp_1    1      25      45 1  30 -0.9619334 2.602237
#> 4     1    1   sp_1    1      45      70 2  30 -0.9619334 2.602237
#> 5     1    2   sp_1    2       0      10 2  30 -0.2925257 3.866257
#> 6     1    2   sp_1    2      10      25 1  30 -0.2925257 3.866257

# \dontrun{
mod <- mvgam(
  bf(y ~ env, sigma ~ tod_c),
  data   = simdat$data_train,
  family = distsamp(),
  chains = 2,
  silent = 2
)
summary(mod)
#>  Family: distsamp 
#>   Links: mu = log; sigma = log 
#> Formula: y ~ env 
#>          sigma ~ tod_c 
#>    Data: simdat$data_train (Number of observations: 240) 
#>   Draws: 2 chains, each with iter = 2000; warmup = 1000; thin = 1; 
#>          total post-warmup draws = 2000
#> 
#> == Observation Model ==
#> Regression Coefficients:
#>                 Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
#> Intercept           1.44      0.12     1.21     1.67 1.00     1144      988
#> sigma_Intercept     3.64      0.10     3.45     3.86 1.00     1205      917
#> env                -0.61      0.08    -0.76    -0.45 1.00     1302     1130
#> sigma_tod_c         0.01      0.02    -0.03     0.06 1.00     1533     1063
#> 
#> Draws were sampled using sampling(NUTS). For each parameter, Bulk_ESS
#> and Tail_ESS are effective sample size measures, and Rhat is the potential
#> scale reduction factor on split chains (at convergence, Rhat = 1).
#> 
#> Next steps:
#>   - `pp_check(fit, type = "fit_stat")`: goodness of fit of unit totals
#>   - `plot(hindcast(fit, type = "latent_state"))`: posterior abundance of each unit
#>   - `forecast(fit, newdata = ...)`: out-of-sample forecasts
#>   - `loo(fit)` / `loo_compare(...)`: model fit + comparison
#>   - `conditional_effects(fit)`: covariate effects
#> Use `how_to_cite(fit)` for a methods paragraph and `methods_md(fit)` for its equations.

# The detection function, with the counts scaled to it
plot(detection_function(mod))


# Abundance in the strip, given each transect's counts
head(predict(mod, type = "latent_state"))
#>      Estimate Est.Error Q2.5 Q97.5
#> [1,]   6.6920  1.756610    4    11
#> [2,]   6.7265  1.380815    5    10
#> [3,]   5.2585  1.151234    4     8
#> [4,]   7.3135  1.986250    4    12
#> [5,]   5.3420  1.227514    4     8
#> [6,]   4.5465  1.291384    3     7

# A hazard-rate key integrates numerically. Compiling with the
# first stanc optimisation level shortens each gradient.
mod_hz <- mvgam(
  bf(y ~ env, sigma ~ tod_c),
  data   = simdat$data_train,
  family = distsamp(key = "hazard"),
  backend = "cmdstanr",
  stanc_options = list("O1"),
  chains = 2,
  silent = 2
)
loo_compare(loo(mod), loo(mod_hz))
#>   model elpd_diff se_diff p_worse diag_diff diag_elpd
#>  model1       0.0     0.0      NA                    
#>  model2      -0.5     0.3    0.92   N < 100          
#> 
#> Diagnostic flags present.
#> See ?`loo-glossary` (sections `diag_diff` and `diag_elpd`)
#> or https://mc-stan.org/loo/reference/loo-glossary.html.
# }
```
