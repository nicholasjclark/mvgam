# How each species responds to covariates

Gives each species' response to each named covariate, draw by draw, with
the posterior probability of its sign. A
[`jsdgam()`](https://nicholasjclark.github.io/mvgam/reference/jsdgam.md)
fit with `trait_slopes` also gives each trait's effect on those
responses, the fourth-corner coefficients. The heatmaps show which
species respond positively, which negatively and which the data leave
uncertain.

## Usage

``` r
species_effects(object, ...)

# S3 method for class 'mvgam'
species_effects(
  object,
  variables,
  ...,
  prob_threshold = 0.95,
  probs = c(0.025, 0.975),
  robust = FALSE,
  ndraws = NULL,
  draw_ids = NULL,
  resp = NULL
)

# S3 method for class 'list'
species_effects(object, variables, ...)

# S3 method for class 'mvgam_species_effects'
summary(object, type = c("species", "traits"), ...)

# S3 method for class 'mvgam_species_effects'
print(x, digits = 2L, ...)

# S3 method for class 'mvgam_species_effects_list'
summary(object, type = c("species", "traits"), ...)

# S3 method for class 'mvgam_species_effects_list'
print(x, digits = 2L, ...)

# S3 method for class 'mvgam_species_effects'
plot(
  x,
  type = c("species", "traits"),
  supported_only = FALSE,
  species = NULL,
  ...
)

# S3 method for class 'mvgam_species_effects_list'
plot(
  x,
  type = c("species", "traits"),
  supported_only = FALSE,
  species = NULL,
  ...
)
```

## Arguments

- object:

  A fitted `mvgam` object of several series. A named list of such fits
  compares their effects. For
  [`summary()`](https://rdrr.io/r/base/summary.html), the object
  `species_effects()` returned.

- ...:

  Unused. Anything passed here is refused.

- variables:

  Character vector of the covariates to report, each a column of the
  data that a formula of the model uses.

- prob_threshold:

  A cutoff on `prob_nonzero`, at least 0.5 and below 1. Defaults to
  0.95. It sets the `sig` column of
  [`summary()`](https://rdrr.io/r/base/summary.html), the counts
  [`print()`](https://rdrr.io/r/base/print.html) shows and the effects
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) outlines. Set
  it to suit your own question.

- probs:

  Two probabilities for the lower and upper bounds of the credible
  interval. Defaults to `c(0.025, 0.975)`.

- robust:

  Logical. `TRUE` summarises each effect by its median and median
  absolute deviation. Defaults to `FALSE`, the mean and the standard
  deviation.

- ndraws, draw_ids:

  The posterior draws to use, as
  [`hindcast.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/hindcast.mvgam.md)
  takes them. `NULL` for both uses every draw.

- resp:

  The response to report, needed on a model with several.

- type:

  `"species"` (the default) for the species by covariate panel, or
  `"traits"` for the trait by covariate panel of a `trait_slopes` fit.

- x:

  An `mvgam_species_effects` object.

- digits:

  Integer number of significant digits. Defaults to 2.

- supported_only:

  Logical. `TRUE` leaves blank every effect whose `prob_nonzero` is at
  most `prob_threshold`. Defaults to `FALSE`.

- species:

  Character vector of the species to draw. `NULL` (the default) draws
  every species.

## Value

An object of class `mvgam_species_effects`.
[`print()`](https://rdrr.io/r/base/print.html) counts the positive and
negative responses to each covariate whose `prob_nonzero` exceeds
`prob_threshold`. [`summary()`](https://rdrr.io/r/base/summary.html)
returns a tibble of each effect's estimate, interval and sign
probabilities, with `sig` marking those above `prob_threshold`.
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws a heatmap
of species by covariate, or of trait by covariate with
`type = "traits"`. A single effect draws each species' estimate and
interval, ordered by estimate. The `species` element holds the summary
matrices, `[species, effect]`. The `draws` element holds the
`[draws, species, effect]` array. A `trait_slopes` fit adds a `traits`
element of the same form.

## Details

*Species effects*. A species' response to a numeric covariate is the
average slope of its linear predictor, over the rows the species was
fitted to, as
[`marginaleffects::avg_slopes()`](https://rdrr.io/pkg/marginaleffects/man/slopes.html)
gives it with `type = "link"`. A linear term gives the species' own
coefficient, such as `b_env` plus `b_env:seriessp_2` in
`y ~ env * series`. A smooth or an interaction gives the slope averaged
over the species' rows. A smooth that rises and falls can average to a
slope near zero.
[`conditional_effects.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/conditional_effects.mvgam.md)
shows its shape. A covariate in `trend_formula`, including one written
with
[`lv_axis()`](https://nicholasjclark.github.io/mvgam/reference/lv_axis.md),
reaches each species through its loadings. A factor covariate gives one
effect per level, its difference from the reference level.

A [`diri()`](https://nicholasjclark.github.io/mvgam/reference/diri.md),
[`multi()`](https://nicholasjclark.github.io/mvgam/reference/multi.md)
or
[`categ()`](https://nicholasjclark.github.io/mvgam/reference/categ.md)
fit gives each species' share through a softmax, which ignores a slope
every species shares. Each draw is then centred across the species. An
effect is the slope of the species' log share relative to the geometric
mean of the shares, the centred log-ratio scale.

An effect is on the link scale, per unit of the covariate. Effects of
covariates measured in different units compare better when the
covariates are standardised. A covariate that only a distributional
formula uses, such as the detection formula of
[`occ()`](https://nicholasjclark.github.io/mvgam/reference/occ.md),
moves no species' linear predictor and is refused.

*Trait effects*. `trait_slopes = ~ trait` in
[`jsdgam()`](https://nicholasjclark.github.io/mvgam/reference/jsdgam.md)
makes each species' response depend on its traits. A trait effect is how
far the response moves per unit of the trait, with each species' own
deviation held. A linear term gives its coefficient, such as
`b_env:size`. A smooth of the covariate or of the trait gives the effect
averaged over the fitted rows. A factor trait gives one effect per
level, its difference from the reference level. A covariate of
`factor_formula` reaches no trait. Its trait effects are zero.

*Comparing fits*. A covariate's effect can change when latent factors or
other terms join a model. Free factors can line up with a covariate and
leave its effects uncertain. A list of fits shows this. Its
[`print()`](https://rdrr.io/r/base/print.html) counts the clear
responses in each fit, its
[`summary()`](https://rdrr.io/r/base/summary.html) gains a `model`
column and its [`plot()`](https://rdrr.io/r/graphics/plot.default.html)
gives each fit a panel.

*Sign probability*. `prob_nonzero` is the larger of the posterior
probabilities that an effect is positive and that it is negative.

## References

Ovaskainen, O. and Abrego, N. (2020). *Joint Species Distribution
Modelling: With Applications in R*. Cambridge University Press.
[doi:10.1017/9781108591720](https://doi.org/10.1017/9781108591720)

## See also

[`residual_cor()`](https://nicholasjclark.github.io/mvgam/reference/residual_cor.md)
for the associations the covariates leave,
[`conditional_effects.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/conditional_effects.mvgam.md)
for the shape of an effect,
[`variance_partition()`](https://nicholasjclark.github.io/mvgam/reference/variance_partition.md)
for how much each source moves a species,
[`compare_loadings()`](https://nicholasjclark.github.io/mvgam/reference/compare_loadings.md)
to compare the loadings of two fits

## Author

Nicholas J Clark

## Examples

``` r
# \dontrun{
# Detections of 6 species at 80 sites, 4 visits each. Occupancy
# responds to the site covariate `env` and detection to the time of
# day `tod_c`. Two latent factors drive the species associations.
simdat <- sim_closure_unit_data(
  family    = occ(),
  n_species = 6L,
  n_sites   = 80L,
  n_visits  = 4L,
  n_lv      = 2L,
  seed      = 1L
)

# A joint occupancy model. Each species has its own occupancy
# intercept and `env` slope, plus its own detection intercept. Two
# latent factors take up the residual association.
mod <- jsdgam(
  formula        = bf(y ~ series * env, p ~ series + tod_c),
  factor_formula = ~ -1,
  data           = simdat$data_train,
  family         = occ(),
  n_lv           = 2L,
  chains         = 2,
  silent         = 2
)

summary(mod)
#>  Family: occ 
#>   Links: mu = logit; p = logit 
#> Formula: y ~ series * env 
#>          p ~ series + tod_c 
#>    Data: simdat$data_train (Number of observations: 1920) 
#> Species: 6 
#>  Trends: 2 latent factors 
#>   Draws: 2 chains, each with iter = 2000; warmup = 1000; thin = 1; 
#>          total post-warmup draws = 2000
#> 
#> == Observation Model ==
#> Regression Coefficients:
#>                Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
#> Intercept          1.06      0.57     0.19     2.37 1.01      634      715
#> p_Intercept       -0.22      0.17    -0.57     0.12 1.00     1344     1476
#> seriessp_2        -0.41      0.69    -1.94     0.83 1.00      734      758
#> seriessp_3        -1.28      0.65    -2.72    -0.23 1.00      728      843
#> seriessp_4        -1.45      1.20    -3.34     1.09 1.00      506      455
#> seriessp_5        -0.17      0.68    -1.54     1.08 1.00      755      916
#> seriessp_6        -3.27      0.81    -5.20    -1.89 1.00      788      932
#> env               -2.27      0.80    -4.15    -1.03 1.00      612      645
#> seriessp_2:env     1.55      0.91     0.02     3.59 1.00      635      632
#> seriessp_3:env     2.17      0.87     0.70     4.08 1.00      651      704
#> seriessp_4:env    -0.07      1.41    -3.15     2.39 1.00      590      629
#> seriessp_5:env     1.86      0.90     0.33     3.94 1.00      712      661
#> seriessp_6:env     0.24      1.03    -1.74     2.36 1.00      804      897
#> p_seriessp_2       0.55      0.25     0.04     1.05 1.00     1811     1644
#> p_seriessp_3       1.12      0.27     0.61     1.67 1.00     1832     1344
#> p_seriessp_4      -1.06      0.41    -1.86    -0.25 1.00      871      903
#> p_seriessp_5       0.52      0.24     0.06     0.98 1.00     1602     1586
#> p_seriessp_6       0.62      0.34    -0.03     1.28 1.00     2194     1695
#> p_tod_c            0.01      0.02    -0.03     0.05 1.00     3032     1214
#> 
#> == Trend Model ==
#> Factor Loadings:
#>                 Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
#> Z_tilde[sp_1,1]     1.10      0.62     0.19     2.59 1.00      612      913
#> Z_tilde[sp_2,1]     0.27      0.94    -1.60     2.11 1.00     1108     1406
#> Z_tilde[sp_3,1]    -0.04      0.72    -1.47     1.51 1.00     1234     1508
#> Z_tilde[sp_4,1]     0.31      0.95    -1.75     2.04 1.00     1466     1661
#> Z_tilde[sp_5,1]     0.47      1.00    -1.56     2.31 1.00     1008     1686
#> Z_tilde[sp_6,1]     0.40      0.88    -1.48     2.12 1.00      990     1207
#> Z_tilde[sp_2,2]     1.05      0.67     0.06     2.61 1.00      798     1542
#> Z_tilde[sp_3,2]     0.51      0.77    -1.21     2.06 1.00     1433     1230
#> Z_tilde[sp_4,2]     0.29      0.95    -1.66     2.11 1.00     1577     1660
#> Z_tilde[sp_5,2]    -0.95      0.90    -2.62     1.06 1.00      991     1723
#> Z_tilde[sp_6,2]    -0.27      0.86    -1.90     1.58 1.00     1324     1609
#> 
#> Draws were sampled using sampling(NUTS). For each parameter, Bulk_ESS
#> and Tail_ESS are effective sample size measures, and Rhat is the potential
#> scale reduction factor on split chains (at convergence, Rhat = 1).
#> 
#> Next steps:
#>   - `pp_check(fit, type = "fit_stat")`: goodness of fit of unit totals
#>   - `plot(hindcast(fit, type = "latent_state"))`: posterior occupancy of each unit
#>   - `shared_variation(fit)`: covariance the factors imply, unchanged by rotation
#>   - `residual_cor(fit)`: implied correlations among species
#>   - `ordinate(fit)`: biplot of the factor scores and loadings
#>   - `loo(fit)` / `loo_compare(...)`: model fit + comparison
#> Use `how_to_cite(fit)` for a methods paragraph and `methods_md(fit)` for its equations.

# The effect of `env` on the chance of a detection, occupancy times
# detection
conditional_effects(mod)





# Each species' response to env, outlined where its sign is clear
plot(species_effects(mod, variables = "env"))


# The residual correlations among species the factors imply
plot(residual_cor(mod))


# Site scores and species loadings on the two factors
ordinate(mod, rotation = "varimax")


# Expected richness along `env`. The second plot marks the pairs of
# species found together more often than `env` predicts.
gradient <- datagrid(model = mod, env = seq(-2, 2, length.out = 20))
cm <- community(mod, newdata = gradient)
plot(cm)

plot(cm, type = "cooccurrence")


# The draws, for any contrast: richness at the end of the gradient
# less that at its start
rv <- as_draws_rvars(cm)
rv$richness[20] - rv$richness[1]
#> rvar<2000>[1] mean ± sd:
#> [1] -3.3 ± 0.45 

# Next, compare n_lv = 1 with update(mod, n_lv = 1L) and loo()
# }
```
