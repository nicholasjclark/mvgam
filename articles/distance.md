# Distance sampling with mvgam

Every point count misses birds. An observer at a point detects most of
the birds close by, but misses more of them the further away they are. A
raw count reflects the observer’s hearing as much as the birds
themselves. Buckland et al. (2001) showed how to recover what was
missed. If we record how far away each detected bird was, the way those
distances thin out traces the decay of detection itself. From that decay
we can work out how many birds the observer failed to count.

Royle, Dawson and Bates ([2004](https://doi.org/10.1890/03-3127)) took
the idea further by treating the abundance at each site as a latent
variable with its own regression. Ecologists could then ask habitat
questions directly, estimating how density responds to vegetation while
the detection function absorbs what the observer missed. Chandler, Royle
and King ([2011](https://doi.org/10.1890/10-2433.1)) later added
repeated visits. With several visits to a site, a model can tell a bird
that was absent from one that was present but silent on the day.

We built the
[`distsamp()`](https://nicholasjclark.github.io/mvgam/reference/distsamp.md)
family to bring these models into mvgam. Both of its formulas, one for
abundance and one for detection, accept the full brms syntax. Either can
include smooths, random effects or Gaussian processes. Because mvgam
models the abundance as a latent state, it can also follow a trend
through time, load on latent factors shared with other species or be
forecast.

This article works through three examples of increasing scope. We start
with a single bird species from a real survey. We then fit all 16
species from that survey together. Finally we simulate a population that
we follow for twelve years.

## Detection decays with distance from the observer

We write $`M_{i,t}`$ for the number of animals within distance $`w`$ of
the observer at site $`i`$ in season $`t`$. On any one visit, each of
these animals is available for detection with probability $`\phi`$. An
available animal at distance $`x`$ is then detected with probability
$`g(x)`$. Integrating $`g`$ over each distance band gives the
probability $`\pi_b`$ that an animal turns up in band $`b`$. The band
counts on a visit follow from there:

``` math
\begin{align*}
M_{i,t} & \sim \text{Poisson}(\lambda_{i,t}) \\
\log \lambda_{i,t} & = \mathbf{x}_{i,t}^\top \boldsymbol{\beta} + z_t \\
(y_{i,t,r,1}, \ldots, y_{i,t,r,B}) \mid M_{i,t} & \sim \text{Multinomial}(M_{i,t}, \; \phi \, \pi_{1}, \ldots, \phi \, \pi_{B}) \\
\pi_b & = \int_{d_{b}}^{d_{b+1}} g(x) \, f(x) \, dx
\end{align*}
```

Any animal not counted in a band falls into the multinomial’s remaining
category. The term $`z_t`$ is an optional latent trend on log abundance.

A key function sets the shape of $`g(x)`$. The half-normal key gives
$`g(x) = \exp(-x^2 / 2\sigma^2)`$. The hazard-rate key gives
$`g(x) = 1 - \exp(-(x / \sigma)^{-b})`$, where the extra shape parameter
$`b`$ lets detection stay near 1 for a while before it drops. The
integral also depends on where animals can be. We assume they are spread
evenly over the surveyed area. Around a point that gives
$`f(x) = 2x / w^2`$, because more ground lies at larger radii. Along a
line it gives $`f(x) = 1 / w`$.

Availability can only be estimated from repeated visits. A single visit
gives no way to tell a bird that was unavailable from one that was never
there. For a survey with one visit per season we fix $`\phi`$ at 1. The
band counts then reduce to independent Poisson draws with mean
$`\lambda_{i,t} \pi_b`$. When a site is visited several times in a
season, every visit counts from the same $`M_{i,t}`$. mvgam sums that
abundance out of the likelihood up to a cap, just as it does for
N-mixture models.

## Sixteen species counted at 90 Florida points

The `bird_distances` data come from point counts made in 2018 by
observers of the National Ecological Observatory Network (NEON). They
surveyed 90 points in the Disney Wilderness Preserve, Florida. At each
point an observer counted birds for six minutes while measuring the
distance to every bird detected. Doser et al.
([2024](https://doi.org/10.1111/2041-210X.14332)) later binned those
distances into four bands out to 250 m for their spAbundance package. We
take the data from there:

``` r

birds <- transform(bird_distances, forest_z = as.vector(scale(forest)))
head(birds[, c("series", "site", "time", "y", "dist_lo", "dist_hi",
               "forest", "wind", "area_ha")])
#>   series site time y dist_lo dist_hi     forest wind  area_ha
#> 1   EATO    1    1 0       0      25 0.18000000    0 19.63495
#> 2   EATO    1    1 0      25      50 0.18000000    0 19.63495
#> 3   EATO    1    1 2      50     100 0.18000000    0 19.63495
#> 4   EATO    1    1 0     100     250 0.18000000    0 19.63495
#> 5   EATO    2    2 0       0      25 0.09615385    0 19.63495
#> 6   EATO    2    2 0      25      50 0.09615385    0 19.63495
```

Each row holds the count `y` of one species at one point in one distance
band. The band runs from `dist_lo` to `dist_hi` metres. A band where the
species was not recorded holds a zero, which gives every species four
rows at every point. Those four rows form a closure unit, the set of
counts that share one latent abundance. mvgam identifies a unit by two
columns. `series` holds the species. `time` holds the point.

The remaining columns describe the points. `forest` is the proportion of
forest cover around each point, which we standardise as `forest_z`.
`wind` is the wind score the observer recorded, from 0 to 3. `area_ha`
is the area of the 250 m circle, 19.6 ha. If your own data hold one row
per detected animal with its distance,
[`bin_distances()`](https://nicholasjclark.github.io/mvgam/reference/bin_distances.md)
will build this layout for you.

[`mvgam_data()`](https://nicholasjclark.github.io/mvgam/reference/mvgam_data.md)
checks the frame against the family before any model is fitted. It also
plots the counts summed over the bands of each unit. The points have no
natural order. The plot instead shows, for each species, the proportion
of points where observers recorded it beside its mean count per point:

``` r

checked <- mvgam_data(birds, family = distsamp("point"))
```

![Proportion of the 90 points where each species was recorded. Dots give
its mean count per point. Lines span the middle 80% of
points.](figures/distance-data-plot-1.png)

Proportion of the 90 points where each species was recorded. Dots give
its mean count per point. Lines span the middle 80% of points.

Eastern Towhee is the most widespread species in the survey. Several
others were recorded at only a handful of points.

## Towhees grow denser with forest cover

We start with the Eastern Towhee (`EATO`). Observers recorded it at 68
of the 90 points, more often than any other species. Summing its counts
by band already hints at a detection problem. These totals mix two
effects, though. Outer bands cover more ground, which puts more birds in
them. Detection meanwhile falls as distance grows.

``` r

towhee <- droplevels(subset(birds, series == "EATO"))
tapply(towhee$y, towhee$dist_lo, sum)
#>   0  25  50 100 
#>   5  51  86   7
```

We ask two questions of these counts at once. The first is whether
towhees are denser where there is more forest. Forest cover goes into
the abundance formula to test it. The second concerns detection. Wind
seems the likeliest thing to change how far an observer can hear a bird.
We put the wind score in a second formula, for the detection scale
`sigma`. The offset `offset(log(area_ha))` turns the abundance predictor
into a log density per hectare. We place `std_normal()` priors on the
slopes, which keeps the effects of standardised covariates within
plausible bounds on the log scale. Our first fit uses the default
half-normal key:

``` r

form <- bf(y ~ forest_z + offset(log(area_ha)), sigma ~ wind)
priors <- c(prior(std_normal(), class = b),
            prior(std_normal(), class = b, dpar = sigma))
mod_hn <- mvgam(form, data = towhee, family = distsamp("point"),
                prior = priors, chains = 4, seed = 2, silent = 2,
                backend = "cmdstanr")
```

The half-normal key forces detection to start falling as soon as we move
away from the observer. Many bird surveys suggest instead that detection
stays close to 1 for some distance before it drops. We also fit the
hazard-rate key, whose shape parameter allows exactly that kind of
shoulder. This key has no closed-form integral. mvgam integrates it
numerically inside Stan instead. Compiling with the stanc option `"O1"`
speeds up each gradient evaluation:

``` r

mod_hz <- mvgam(form, data = towhee,
                family = distsamp("point", key = "hazard"),
                prior = priors, chains = 4, seed = 2, silent = 2,
                backend = "cmdstanr", stanc_options = list("O1"))
summary(mod_hz)
#>  Family: distsamp 
#>   Links: mu = log; sigma = log; shape = log 
#> Formula: y ~ forest_z + offset(log(area_ha)) 
#>          sigma ~ wind 
#>    Data: towhee (Number of observations: 360) 
#>   Draws: 4 chains, each with iter = 2000; warmup = 1000; thin = 1; 
#>          total post-warmup draws = 4000
#> 
#> == Observation Model ==
#> Regression Coefficients:
#>                 Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
#> Intercept          -0.21      0.13    -0.47     0.03 1.00     2668     2767
#> sigma_Intercept     4.31      0.06     4.19     4.43 1.00     2391     2270
#> forest_z            0.23      0.08     0.07     0.38 1.00     3055     2136
#> sigma_wind         -0.11      0.04    -0.19    -0.04 1.00     3025     2568
#> 
#> Further Distributional Parameters:
#>       Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
#> shape     6.94      1.03     5.35     9.39 1.00     2559     1838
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
```

Both estimates have the signs we expected. Towhee density rises with
forest cover, with a slope of 0.23 \[0.07, 0.38\] on the log scale for
each standard deviation of cover. Wind narrows the detection function.
Its slope on log `sigma` is -0.11 \[-0.19, -0.04\] for each step of the
wind score.

## Few towhees were recorded within 25 m

Before trusting these estimates, we check whether the fitted detection
function matches the data.
[`detection_function()`](https://nicholasjclark.github.io/mvgam/reference/detection_function.md)
evaluates $`g(x)`$ across the posterior. Its
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) method draws
the curve over a histogram of the band counts. To make the bars
comparable with the curve, each count is divided by the proportion of
the surveyed area its band covers. A single constant then puts every bar
on the scale of the curve:

``` r

plot(detection_function(mod_hz))
```

![Posterior median and 95% credible interval of the hazard-rate
detection function for Eastern Towhee. Bars are the band counts scaled
to the curve.](figures/distance-detfun-1.png)

Posterior median and 95% credible interval of the hazard-rate detection
function for Eastern Towhee. Bars are the band counts scaled to the
curve.

The curve tracks the outer bars well, but the first bar falls far short
of it. Per hectare of band, observers recorded 25.5 towhees within 25 m.
Between 25 m and 50 m they recorded 86.6. Distance sampling assumes that
every bird right at the observer is detected. Towhees seem to break that
assumption. They may slip away as the observer approaches, or stay quiet
while someone is close by.

A `newdata` frame draws the curve for chosen covariate values. Here we
compare calm air with the strongest wind score:

``` r

plot(detection_function(mod_hz, newdata = data.frame(wind = c(0, 3))))
```

![Posterior median and 95% credible interval of the hazard-rate
detection function for Eastern Towhee in calm air and at the strongest
wind score.](figures/distance-detfun-wind-1.png)

Posterior median and 95% credible interval of the hazard-rate detection
function for Eastern Towhee in calm air and at the strongest wind score.

In strong wind the curve drops off noticeably closer to the observer.
That matches the negative wind effect on `sigma`.

## A hazard-rate key beats the half-normal

We now have two fits that differ only in their key.
[`loo_compare()`](https://mc-stan.org/loo/reference/loo_compare.html)
ranks them by how well each predicts the band counts:

``` r

keys <- loo_compare(list(halfnormal = loo(mod_hn), hazard = loo(mod_hz)))
keys
#>       model elpd_diff se_diff p_worse diag_diff diag_elpd
#>      hazard       0.0     0.0      NA                    
#>  halfnormal      -7.5     2.1    1.00   N < 100
```

The hazard-rate key wins by 7.5 units of expected log predictive
density, with a standard error of 2.1. Its flat shoulder holds detection
near 1 out to about 50 m. The half-normal curve cannot bend that way.
That extra flexibility lets the hazard-rate key cope better with the odd
pattern near the observer. We use the hazard-rate fit for the rest of
the towhee analysis.

## Up to 1.4 towhees per hectare in the most forested points

The offset already puts abundance on a per-hectare scale. Holding
`area_ha` at 1 through `conditions` makes
[`conditional_effects()`](https://paulbuerkner.com/brms/reference/conditional_effects.brmsfit.html)
draw density directly:

``` r

dens <- conditional_effects(mod_hz, effects = "forest_z",
                            type = "latent_state",
                            conditions = list(area_ha = 1))
plot(dens)
```

![Expected density of Eastern Towhee per hectare against standardised
forest cover, with its 95% credible
interval.](figures/distance-density-1.png)

Expected density of Eastern Towhee per hectare against standardised
forest cover, with its 95% credible interval.

Towhee density climbs from 0.51 birds per hectare at the most open
points to 1.39 at the most forested ones.

## Band counts expose the near-observer shortfall

The detection function plot showed a problem near the observer. We want
a formal check of how much it matters. `pp_check(type = "fit_stat")`
sums observed and replicated counts into cells, then compares their
chi-squared discrepancies from the expected sums. By default each cell
is a closure unit, which tests whether the model gets abundance right.
Setting `group = "dist_lo"` makes each distance band a cell instead.
That version tests the shape of the detection function:

``` r

fit_units <- pp_check(mod_hz, type = "fit_stat")
fit_bands <- pp_check(mod_hz, type = "fit_stat", group = "dist_lo")
c(units = fit_units$bayes_p, bands = fit_bands$bayes_p)
#> units bands 
#> 0.576 0.042
```

The two checks disagree. The totals per point look entirely consistent
with the model. The band check returns a Bayesian p-value of 0.04.
Replicated data rarely stray as far from expectation as the observed
bands do. This is the shortfall within 25 m again. The abundance
estimates look sound, but anyone after a careful density estimate from
these data should think about how observers and towhees behave in the
first few metres.

## Sixteen species share two latent factors

The same observers counted all 16 species at the same points. A
towhee-only model ignores whatever the other 15 species reveal about the
points.
[`jsdgam()`](https://nicholasjclark.github.io/mvgam/reference/jsdgam.md)
lets us fit them together. We give each species its own deviation from
the community’s average response to forest. It also gets its own
deviation from the average detection scale. Both enter as random
effects. Two latent factors then absorb any variation in abundance that
the species hold in common beyond forest cover:

``` r

form_com <- bf(
  y ~ forest_z + (1 + forest_z | series) + offset(log(area_ha)),
  sigma ~ wind + (1 | series)
)
priors_com <- c(prior(std_normal(), class = b),
                prior(std_normal(), class = sd),
                prior(std_normal(), class = b, dpar = sigma),
                prior(std_normal(), class = sd, dpar = sigma))
mod_com <- jsdgam(form_com, data = birds, family = distsamp("point"),
                  prior = priors_com, n_lv = 2, chains = 4, seed = 3,
                  silent = 2, backend = "cmdstanr")
```

The raw draws of a factor model can flip sign or swap order between
chains. [`rhat()`](https://mc-stan.org/posterior/reference/rhat.html)
reports the loadings and factors after the rotation that identifies
them. The largest R-hat across the whole model is then a fair
convergence check:

``` r

max(rhat(mod_com))
#> [1] 1.006021
```

Here the largest R-hat is 1.006, under the threshold of 1.01 that
Vehtari et al. ([2021](https://doi.org/10.1214/20-BA1221)) recommend.

With convergence confirmed, we turn to how each species responds to
forest.
[`species_effects()`](https://nicholasjclark.github.io/mvgam/reference/species_effects.md)
combines the community mean with each species’ deviation to give one
slope per species:

``` r

plot(species_effects(mod_com, variables = "forest_z"))
```

![Each species' slope of log density on standardised forest cover, with
its 95% credible interval.](figures/distance-species-effects-1.png)

Each species’ slope of log density on standardised forest cover, with
its 95% credible interval.

Responses vary widely across the community. Eastern Towhee and Eastern
Meadowlark grow denser where there is more forest. Red-headed
Woodpecker, Common Ground Dove and Mourning Dove become scarcer. The
intervals of most other species span slopes of both signs.

Forest cover explains only part of how this community is structured. The
latent factors capture the rest.
[`residual_cor()`](https://nicholasjclark.github.io/mvgam/reference/residual_cor.md)
converts them into correlations between species. With `cluster = TRUE`,
species whose densities rise and fall together are drawn next to each
other:

``` r

plot(residual_cor(mod_com), cluster = TRUE)
```

![Posterior mean residual correlations between species. Outlined cells
have a sign whose posterior probability exceeds
0.95.](figures/distance-rescor-1.png)

Posterior mean residual correlations between species. Outlined cells
have a sign whose posterior probability exceeds 0.95.

Two groups emerge. Carolina Wren, White-eyed Vireo and Northern Cardinal
tend to be abundant at the same points. So do Bachman’s Sparrow, Common
Nighthawk, Common Yellowthroat and Eastern Bluebird. The model already
accounts for forest cover. Each group must be tracking some other
feature of the points, one the model leaves out.

## Forested points hold fewer species

A species’ abundance at a point also gives the probability that at least
one bird of that species is there.
[`community()`](https://nicholasjclark.github.io/mvgam/reference/community.md)
turns each species’ abundance into that probability. It then adds the
probabilities up to give the expected number of species at each point:

``` r

cm <- community(mod_com)
plot(cm)
```

![Expected species richness of a point against standardised forest
cover, with 50%, 80% and 95% credible
intervals.](figures/distance-community-1.png)

Expected species richness of a point against standardised forest cover,
with 50%, 80% and 95% credible intervals.

Richness falls by about one species from the most open points to the
most forested ones. That follows from the species-level slopes, where
more species declined with forest than increased.

## Four visits a season separate availability from abundance

Everything so far has relied on a single visit to each point. That
design leaves availability out of the picture. We also want to check
that
[`distsamp()`](https://nicholasjclark.github.io/mvgam/reference/distsamp.md)
can separate availability from abundance when we know the truth.
[`sim_closure_unit_data()`](https://nicholasjclark.github.io/mvgam/reference/sim_closure_unit_data.md)
simulates such a survey. We ask it for 25 points, each visited four
times a season for twelve years. Abundance at each point depends on a
covariate `env` and follows an AR(1) trend from year to year. On each
visit a bird present is available for detection with probability 0.6.
The scale of the half-normal detection function moves with `tod_c`, the
time of day of the visit:

``` r

sim <- sim_closure_unit_data(
  family = distsamp("point", availability = TRUE, multi_season = TRUE),
  n_sites = 25, n_seasons = 12, K_max = 60,
  dist_breaks = c(0, 20, 45, 75, 110), seed = 7
)
head(sim$data_train)
#>   visit site series time dist_lo dist_hi y cap      env     tod_c
#> 1     1    1   sp_1    1       0      20 0  60 2.287247 0.8768266
#> 2     1    1   sp_1    1      20      45 0  60 2.287247 0.8768266
#> 3     1    1   sp_1    1      45      75 0  60 2.287247 0.8768266
#> 4     1    1   sp_1    1      75     110 0  60 2.287247 0.8768266
#> 5     2    1   sp_1    1       0      20 0  60 2.287247 1.2124900
#> 6     2    1   sp_1    1      20      45 0  60 2.287247 1.2124900
```

All four visits to a point in a given year share one abundance. mvgam
groups them into one closure unit by keying on `site` as well as on
`series` and `time`. The `cap` column bounds the sum over $`N`$ in each
unit. The largest simulated abundance is 33, well below the cap of 60.
We hold out the last two years to test the forecasts:

``` r

train <- subset(sim$data_train, time <= 10)
test <- subset(sim$data_train, time > 10)
```

Three settings adapt the model to this design. `availability = TRUE`
asks the family to estimate `phi` from the repeated visits.
`multi_season = TRUE` keys each closure unit on the site as well as the
year. Each point then gets its own abundance every season. Counts from
25 points constrain each year’s latent state well. For data like these,
[`?AR`](https://nicholasjclark.github.io/mvgam/reference/trend_constructors.md)
recommends the centred form of the trend:

``` r

mod_dyn <- mvgam(
  bf(y ~ env, sigma ~ tod_c),
  trend_formula = ~ AR(centred = TRUE),
  data = train,
  newdata = test,
  family = distsamp("point", availability = TRUE, multi_season = TRUE),
  prior = c(prior(normal(1.5, 1), class = Intercept),
            prior(std_normal(), class = b)),
  chains = 4, seed = 4, silent = 2, backend = "cmdstanr"
)
summary(mod_dyn)
#>  Family: distsamp 
#>   Links: mu = log; sigma = log; phi = logit 
#> Formula: y ~ env 
#>          sigma ~ tod_c 
#>    Data: train (Number of observations: 4000) 
#>  Trends: AR(1) 
#>   Draws: 4 chains, each with iter = 2000; warmup = 1000; thin = 1; 
#>          total post-warmup draws = 4000
#> 
#> == Observation Model ==
#> Regression Coefficients:
#>                 Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
#> Intercept           2.01      0.31     1.36     2.58 1.00      759      822
#> sigma_Intercept     3.85      0.02     3.81     3.89 1.00     2724     2169
#> env                -0.54      0.03    -0.60    -0.47 1.00     2721     2964
#> sigma_tod_c         0.00      0.00    -0.01     0.01 1.00     5540     3060
#> 
#> Further Distributional Parameters:
#>     Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
#> phi     0.50      0.09     0.33     0.68 1.01      341      391
#> 
#> == Trend Model ==
#> Trend Specific Parameters:
#>                   Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
#> sigma_trend[sp_1]     0.32      0.09     0.19     0.54 1.00     2249     2146
#> ar1_trend[sp_1]       0.50      0.28    -0.13     0.92 1.00     2291     2215
#> 
#> Draws were sampled using sampling(NUTS). For each parameter, Bulk_ESS
#> and Tail_ESS are effective sample size measures, and Rhat is the potential
#> scale reduction factor on split chains (at convergence, Rhat = 1).
#> 
#> Next steps:
#>   - `pp_check(fit, type = "fit_stat")`: goodness of fit of unit totals
#>   - `plot(hindcast(fit, type = "latent_state"))`: posterior abundance of each unit
#>   - `forecast(fit, newdata = ...)`: out-of-sample forecasts
#>   - `lfo_cv(fit)`: leave-future-out model comparison
#>   - `conditional_effects(fit)`: covariate effects
#> Use `how_to_cite(fit)` for a methods paragraph and `methods_md(fit)` for its equations.
```

The model recovers the detection scale closely. At the mean time of day
it estimates `sigma` at 47.05 \[45.25, 49.13\] m against a true 48 m.
Availability is harder to estimate. Its estimate of 0.50 \[0.33, 0.68\]
against a true 0.6 has a much wider interval. Only the repeated visits
inform it.

To compare the latent abundance with the truth, we call
`forecast(type = "latent_state")`. It projects the AR(1) state through
the two held-out years. Its plot shows the mean abundance across points
in each year. We overlay the simulated means as points:

``` r

fc <- forecast(mod_dyn, type = "latent_state")
truth <- data.frame(time = 1:12, N = colMeans(sim$truth$N[1, , ]))
plot(fc) + geom_point(data = truth, aes(x = time, y = N), size = 1.6)
```

![Mean abundance per point over the ten training years and the two
held-out years, with 50%, 80% and 95% credible intervals. Points are the
simulated means.](figures/distance-forecast-1.png)

Mean abundance per point over the ten training years and the two
held-out years, with 50%, 80% and 95% credible intervals. Points are the
simulated means.

The 95% intervals cover the true mean in 10 of the 10 training years.
They cover 2 of the 2 held-out years. Most of the posterior medians
still lie above the true means. Availability causes that bias. The four
visits constrain the product of availability and abundance far more
tightly than either one alone. Because the model underestimates
availability, it compensates by overestimating abundance. More visits
per season would help separate the two. So would prior knowledge of how
often the species is available.

## Distance sampling with your own surveys

If you have distance data of your own,
[`bin_distances()`](https://nicholasjclark.github.io/mvgam/reference/bin_distances.md)
will turn a table of measured distances into the band layout used here.
From there it pays to fit two or three keys. Let
[`loo_compare()`](https://mc-stan.org/loo/reference/loo_compare.html)
and the band check choose among them, as we did for the towhee. Most
surveys record more than one species. Moving to
[`jsdgam()`](https://nicholasjclark.github.io/mvgam/reference/jsdgam.md)
changes a single call while keeping both formulas as they are. A design
with repeated visits lets you estimate availability. Adding a
`trend_formula` lets abundance change across years.

Every post-fit tool in mvgam works on these models.
[`forecast()`](https://generics.r-lib.org/reference/forecast.html)
projects abundance forward.
[`community()`](https://nicholasjclark.github.io/mvgam/reference/community.md)
turns species abundances into richness.
[`how_to_cite()`](https://nicholasjclark.github.io/mvgam/reference/how_to_cite.mvgam.md)
writes the methods paragraph for your paper, with
[`methods_md()`](https://nicholasjclark.github.io/mvgam/reference/methods_md.md)
supplying the equations.
[`?distsamp`](https://nicholasjclark.github.io/mvgam/reference/distsamp.md)
documents the data layout and the default priors in full.

Related articles:

- [N-mixture
  models](https://nicholasjclark.github.io/mvgam/articles/nmix.md)
  estimate abundance from repeated counts without distances.
- [Joint species distribution
  models](https://nicholasjclark.github.io/mvgam/articles/jsdgam.md)
  cover latent factors and residual correlations.
- [Occupancy
  models](https://nicholasjclark.github.io/mvgam/articles/occupancy.md)
  fit detection and non-detection data in the same layout.
- [Forecast
  evaluation](https://nicholasjclark.github.io/mvgam/articles/forecast_evaluation.md)
  scores and compares forecasts.

## References

Buckland ST, Anderson DR, Burnham KP, Laake JL, Borchers DL and Thomas L
(2001). *Introduction to Distance Sampling*. Oxford University Press.

Chandler RB, Royle JA and King DI (2011). Inference about density and
temporary emigration in unmarked populations. *Ecology* 92(7),
1429-1435. [doi:10.1890/10-2433.1](https://doi.org/10.1890/10-2433.1)

Doser JW, Finley AO, Kery M and Zipkin EF (2024). spAbundance: an R
package for single-species and multi-species spatially explicit
abundance models. *Methods in Ecology and Evolution* 15, 1024-1033.
[doi:10.1111/2041-210X.14332](https://doi.org/10.1111/2041-210X.14332)

Royle JA, Dawson DK and Bates S (2004). Modeling abundance effects in
distance sampling. *Ecology* 85(6), 1591-1597.
[doi:10.1890/03-3127](https://doi.org/10.1890/03-3127)

Vehtari A, Gelman A, Simpson D, Carpenter B and Bürkner P-C (2021).
Rank-normalization, folding, and localization: an improved R-hat for
assessing convergence of MCMC. *Bayesian Analysis* 16(2), 667-718.
[doi:10.1214/20-BA1221](https://doi.org/10.1214/20-BA1221)
