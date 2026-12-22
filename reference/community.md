# Community quantities from a fitted model

Computes quantities of a whole community, draw by draw, from a model of
many series. A community is every series at one site and time. Each gets
its expected number of species, its diversity and its community-weighted
mean traits. Each species gets its probability of presence. Each pair of
species gets how often it occurs together beyond what the covariates
predict. Pass `newdata` as a covariate gradient, such as one from
[`datagrid()`](https://rdrr.io/pkg/marginaleffects/man/datagrid.html),
to see how the community changes along it.

## Usage

``` r
community(object, ...)

# S3 method for class 'mvgam'
community(
  object,
  newdata = NULL,
  ...,
  threshold = NULL,
  traits = NULL,
  latent = c("marginal", "conditional", "forecast", "zero"),
  n_nodes = 100L,
  ndraws = NULL,
  draw_ids = NULL,
  resp = NULL,
  prob_threshold = 0.95
)

# S3 method for class 'mvgam_community'
summary(object, probs = c(0.025, 0.975), ...)

# S3 method for class 'mvgam_community'
as_draws_rvars(x, ...)

# S3 method for class 'mvgam_community'
as_draws_df(x, ...)

# S3 method for class 'mvgam_community'
print(x, digits = 2L, ...)

# S3 method for class 'mvgam_community'
plot(
  x,
  type = c("richness", "diversity", "cooccurrence"),
  along = NULL,
  supported_only = FALSE,
  ...
)
```

## Arguments

- object:

  A fitted `mvgam` object.

- ...:

  Unused. Anything passed here is refused.

- newdata:

  Data frame with one row per community, holding its covariates. Each
  row is crossed with every fitted series, which replaces any series
  column it holds. `NULL` takes the communities of the training data, or
  under `latent = "forecast"` those of the data held out at fit time.
  Such a community is the rows sharing a time and any other key of the
  family's units, such as the site of a multi-season
  [`occ()`](https://nicholasjclark.github.io/mvgam/reference/occ.md)
  fit.

- threshold:

  A species counts as present when its response exceeds `threshold`.
  `NULL` (the default) takes zero, which a count or binary family needs.
  A continuous family needs a value, such as a biomass. Under
  [`nmix()`](https://nicholasjclark.github.io/mvgam/reference/nmix.md)
  and
  [`distsamp()`](https://nicholasjclark.github.io/mvgam/reference/distsamp.md)
  it applies to the latent abundance.

- traits:

  Species traits for community-weighted means: a data frame with one row
  per species, matched as
  [`jsdgam()`](https://nicholasjclark.github.io/mvgam/reference/jsdgam.md)
  matches its `traits`, or `"auto"` for the traits the fit was built
  with, those of `traits` or else of `trait_slopes`. `NULL` (the
  default) computes none.

- latent:

  How the latent state enters. `"marginal"` (the default) averages over
  it. `"conditional"` takes the state the model fitted, for communities
  in the training data. `"forecast"` propagates the fitted state to
  communities after the training data. `"zero"` sets it to zero, a
  typical site. See *Latent state*.

- n_nodes:

  Number of latent states each draw averages over under
  `latent = "marginal"` or `"forecast"`.

- ndraws, draw_ids:

  The posterior draws to use, as
  [`hindcast.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/hindcast.mvgam.md)
  takes them. `NULL` for both uses every draw.

- resp:

  The response to report, needed on a model with several.

- prob_threshold:

  A cutoff on the posterior probability of the sign of a pair's excess
  co-occurrence, at least 0.5 and below 1. Defaults to 0.95. It sets the
  `sig` column of the co-occurrence table and the pairs
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) outlines. Set
  it to suit your own question.

- probs:

  Interval probabilities of the tables. Defaults to `c(0.025, 0.975)`.

- x:

  An `mvgam_community` object from `community()`.

- digits:

  Integer number of significant digits. Defaults to 2.

- type:

  `"richness"` (the default) draws richness along a column of the
  communities. `"diversity"` draws each diversity measure.
  `"cooccurrence"` draws each pair's median excess co-occurrence,
  outlining a pair whose `prob_nonzero` exceeds `prob_threshold`.

- along:

  The column of the communities to draw along. `NULL` takes time where
  the fit has a time axis. Otherwise it takes the first numeric
  covariate that varies over the communities, such as the habitat of the
  sites a single-season survey visited.

- supported_only:

  Logical, for `type = "cooccurrence"`. `TRUE` leaves blank every pair
  whose `prob_nonzero` is at most `prob_threshold`. Defaults to `FALSE`.

## Value

An object of class `mvgam_community`.
[`print()`](https://rdrr.io/r/base/print.html) gives each community's
richness. [`summary()`](https://rdrr.io/r/base/summary.html) takes
`probs` and returns a list of tibbles, each with its median and
interval. `richness` and `diversity` hold one row per community,
`presence` one per community and series and `cooccurrence` one per pair
of species. [`plot()`](https://rdrr.io/r/graphics/plot.default.html)
draws richness or diversity along a column of `newdata`, or the excess
co-occurrence of each pair.

[`as_draws_rvars()`](https://mc-stan.org/posterior/reference/draws_rvars.html)
returns the posterior draws as
[`posterior::rvar()`](https://mc-stan.org/posterior/reference/rvar.html)s,
ready for arithmetic between communities and for
[`posterior::summarise_draws()`](https://mc-stan.org/posterior/reference/draws_summary.html).
Community `i` is row `i` of the object's `communities` element.

- `richness`:

  one per community

- `presence`:

  `[community, species]`, `NA` where a community lacks the species

- `diversity`:

  `[community, measure]`, one measure per Hill number and trait, when
  there are any

- `cooccurrence`:

  `[species, species]` excess co-occurrence

[`as_draws_df()`](https://mc-stan.org/posterior/reference/draws_df.html)
returns the same draws as a data frame, one column per element.

## Details

*Richness*. Each draw sums the species' probabilities of presence,
giving the expected number present. A count family's probability is one
less its probability of a zero, which covers zero inflation and hurdles.
Under [`occ()`](https://nicholasjclark.github.io/mvgam/reference/occ.md)
it is the occupancy probability and under
[`nmix()`](https://nicholasjclark.github.io/mvgam/reference/nmix.md) or
[`distsamp()`](https://nicholasjclark.github.io/mvgam/reference/distsamp.md)
the probability that the latent abundance exceeds `threshold`. Richness
counts the species the model holds.

*Latent state*. Species share their latent factors or trends, which move
them together. Because presence is a non-linear function of the latent
state, a typical site differs from an average one. Under
`latent = "marginal"` each draw averages presence over `n_nodes` latent
states drawn from the trend's stationary covariance across series. The
draws of the latent state are shared by every community, which makes a
difference between communities free of their noise. A
[`RW()`](https://nicholasjclark.github.io/mvgam/reference/trend_constructors.md)
or [`LLT()`](https://nicholasjclark.github.io/mvgam/reference/LLT.md)
trend has no stationary covariance. Each draw then averages over the
latent states it fitted at the training times.

Under `latent = "forecast"` each draw propagates its last fitted state
`n_nodes` times with fresh innovations, as
[`forecast_uncertainty()`](https://nicholasjclark.github.io/mvgam/reference/forecast_uncertainty.md)
does. Presence is averaged over these paths. The communities need times
after the training data. Communities at one time share the paths. A
pair's excess co-occurrence then comes from the uncertainty in the
forecast state, which grows with the horizon.

*Diversity*. A family with an abundance, such as a count or a biomass,
weights each species by its expected value. Under
[`nmix()`](https://nicholasjclark.github.io/mvgam/reference/nmix.md) and
[`distsamp()`](https://nicholasjclark.github.io/mvgam/reference/distsamp.md)
the weight is the latent abundance. Hill numbers of order one and two
(the exponential of Shannon entropy and inverse Simpson) follow from the
relative weights. A binary or occupancy family has no abundance. Its
weight is the probability of presence, which gives the expected trait of
the species present. Hill numbers are then left out. Each measure is
averaged over the latent states, giving the expected value at one site.
Under a count family the weights confound abundance with detection.

A factor trait gives one column per level, whose weighted mean is the
share of that level.

*Co-occurrence*. Species sharing a latent state appear together more or
less often than their covariates alone predict. A pair's excess
co-occurrence is the probability that both are present less the product
of their probabilities, averaged over the communities. A pair the latent
state moves independently has none. Neither does any pair under
`latent = "conditional"` or `"zero"`, which fix the state.

## See also

[`residual_cor()`](https://nicholasjclark.github.io/mvgam/reference/residual_cor.md)
for the associations between species,
[`species_effects()`](https://nicholasjclark.github.io/mvgam/reference/species_effects.md)
for each species' response to the covariates,
[`variance_partition()`](https://nicholasjclark.github.io/mvgam/reference/variance_partition.md)
for what moves each species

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
#> Intercept          1.15      0.66     0.19     2.81 1.00      329      300
#> p_Intercept       -0.22      0.17    -0.55     0.12 1.00     1063     1316
#> seriessp_2        -0.49      0.77    -2.33     0.81 1.00      376      343
#> seriessp_3        -1.37      0.72    -3.12    -0.24 1.00      378      289
#> seriessp_4        -1.54      1.15    -3.64     1.14 1.00      454      564
#> seriessp_5        -0.27      0.77    -2.02     1.08 1.00      378      341
#> seriessp_6        -3.34      0.87    -5.29    -1.92 1.00      493      552
#> env               -2.41      0.95    -4.71    -1.03 1.00      322      327
#> seriessp_2:env     1.69      1.04     0.01     4.03 1.00      320      394
#> seriessp_3:env     2.33      1.01     0.77     4.57 1.00      324      398
#> seriessp_4:env     0.05      1.50    -3.52     2.85 1.00      369      562
#> seriessp_5:env     1.99      1.04     0.29     4.40 1.00      321      328
#> seriessp_6:env     0.41      1.16    -1.68     2.94 1.00      366      465
#> p_seriessp_2       0.56      0.24     0.08     1.00 1.00     1258     1137
#> p_seriessp_3       1.12      0.25     0.63     1.62 1.00     1389     1461
#> p_seriessp_4      -1.06      0.40    -1.83    -0.29 1.00     1121     1145
#> p_seriessp_5       0.53      0.23     0.07     1.00 1.00     1466     1309
#> p_seriessp_6       0.61      0.34    -0.05     1.28 1.00     2353     1560
#> p_tod_c            0.01      0.02    -0.03     0.05 1.00     4647     1502
#> 
#> == Trend Model ==
#> Factor Loadings:
#>                 Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
#> Z_tilde[sp_1,1]     1.20      0.68     0.20     2.77 1.00      420      644
#> Z_tilde[sp_2,1]     0.25      0.90    -1.50     2.01 1.00     1119     1492
#> Z_tilde[sp_3,1]    -0.06      0.71    -1.61     1.34 1.00     1516     1407
#> Z_tilde[sp_4,1]     0.42      0.94    -1.58     2.31 1.00     1313     1626
#> Z_tilde[sp_5,1]     0.53      0.98    -1.63     2.36 1.00     1271     1756
#> Z_tilde[sp_6,1]     0.41      0.88    -1.35     2.13 1.00      971     1438
#> Z_tilde[sp_2,2]     1.10      0.68     0.06     2.61 1.00     1186     1483
#> Z_tilde[sp_3,2]     0.55      0.76    -1.09     2.13 1.00     1269     1192
#> Z_tilde[sp_4,2]     0.29      0.96    -1.77     2.15 1.00     1847     1826
#> Z_tilde[sp_5,2]    -0.98      0.90    -2.71     0.98 1.00     1327     1568
#> Z_tilde[sp_6,2]    -0.25      0.82    -1.87     1.50 1.00     1825     1535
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
#> Registered S3 methods overwritten by 'ggpp':
#>   method                  from   
#>   heightDetails.titleGrob ggplot2
#>   widthDetails.titleGrob  ggplot2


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
