# Repeated point counts of 12 forest bird species at Hubbard Brook

Counts of 12 foliage-gleaning bird species at 373 points of the
valleywide bird survey of the Hubbard Brook Experimental Forest, New
Hampshire, USA, in the 2015 breeding season. Each point was visited up
to three times. Each visit was a 10-minute count of the birds within 100
m of the observer. A bird present at a point can be missed on a visit.
The repeat visits then separate abundance from detection in an
[`nmix()`](https://nicholasjclark.github.io/mvgam/reference/nmix.md)
model.

## Usage

``` r
warbler_counts
```

## Format

A `data.frame` with 13,272 rows, one per species, point and visit:

- series:

  factor of species codes: `AMRE` American Redstart, `BAWW`
  Black-and-white Warbler, `BHVI` Blue-headed Vireo, `BLBW` Blackburnian
  Warbler, `BLPW` Blackpoll Warbler, `BTBW` Black-throated Blue Warbler,
  `BTNW` Black-throated Green Warbler, `CAWA` Canada Warbler, `MAWA`
  Magnolia Warbler, `NAWA` Nashville Warbler, `OVEN` Ovenbird, `REVI`
  Red-eyed Vireo.

- site:

  integer point number, 1 to 373.

- time:

  integer, equal to `site`. Every point was surveyed in a single season.
  A closure unit is then a species at a point, which mvgam keys on
  `series` and `time`.

- visit:

  integer visit number, 1 to 3.

- y:

  integer count of the species on the visit.

- elev:

  numeric elevation of the point, in metres.

- day:

  integer day of the year of the visit.

- tod:

  integer time of day of the visit, as the source records it. It runs
  from 330 to 611, consistent with minutes after midnight.

- easting, northing:

  numeric coordinates of the point in metres, UTM zone 19N, NAD83.

## Source

Rodenhouse, N. and Sillett, S. (2019). Valleywide Bird Survey, Hubbard
Brook Experimental Forest, 1999-2016 (ongoing), version 3. Environmental
Data Initiative.
[doi:10.6073/pasta/faca2b2cf2db9d415c39b695cc7fc217](https://doi.org/10.6073/pasta/faca2b2cf2db9d415c39b695cc7fc217)
. Licensed under CC BY 4.0.

## Details

The frame reshapes the `hbefCount2015` object of the spAbundance
package, version 0.2.1 (Doser et al. 2024). That object holds a species
x point x visit array of counts, with the elevation, day and time of day
of each visit. Doser et al. (2022) prepared it from the valleywide
survey data of Rodenhouse and Sillett (2019). The script
`data-raw/build_bird_surveys.R` in the package source builds this frame
in three steps:

- It writes one row for each species, point and visit, copying each
  count as the source holds it.

- It drops the 13 visits that were never made. The source records their
  counts and covariates as missing for every species. A point then holds
  one, two or three visits.

- It adds the point's elevation and coordinates and the visit's day and
  time of day to each row.

The script checks that the frame's total count equals that of the source
array.

## References

Doser, J. W., Finley, A. O., Kery, M. and Zipkin, E. F. (2024).
spAbundance: an R package for single-species and multi-species spatially
explicit abundance models. *Methods in Ecology and Evolution*, 15,
1024-1033.
[doi:10.1111/2041-210X.14332](https://doi.org/10.1111/2041-210X.14332)

Doser, J. W., Leuenberger, W., Sillett, T. S., Hallworth, M. T. and
Zipkin, E. F. (2022). Integrated community occupancy models: a framework
to assess occurrence and biodiversity dynamics using multiple data
sources. *Methods in Ecology and Evolution*, 13, 919-932.
[doi:10.1111/2041-210X.13811](https://doi.org/10.1111/2041-210X.13811)

## See also

[`nmix()`](https://nicholasjclark.github.io/mvgam/reference/nmix.md) for
the model,
[`jsdgam()`](https://nicholasjclark.github.io/mvgam/reference/jsdgam.md)
for all species at once,
[bird_distances](https://nicholasjclark.github.io/mvgam/reference/bird_distances.md)
for distance-sampling data.

## Examples

``` r
data(warbler_counts)
ovenbird <- subset(warbler_counts, series == "OVEN")
ovenbird$series <- droplevels(ovenbird$series)
# The largest count at each point bounds its abundance from below
summary(tapply(ovenbird$y, ovenbird$site, max))
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>   0.000   0.000   1.000   1.088   2.000   4.000 

# \dontrun{
ovenbird$elev_z <- as.numeric(scale(ovenbird$elev))
ovenbird$tod_z <- as.numeric(scale(ovenbird$tod))
mod <- mvgam(
  bf(y ~ elev_z + I(elev_z^2), p ~ tod_z),
  family = nmix(),
  data = ovenbird,
  chains = 2, silent = 2
)
summary(mod)
#>  Family: nmix 
#>   Links: mu = log; p = logit 
#> Formula: y ~ elev_z + I(elev_z^2) 
#>          p ~ tod_z 
#>    Data: ovenbird (Number of observations: 1106) 
#>   Draws: 2 chains, each with iter = 2000; warmup = 1000; thin = 1; 
#>          total post-warmup draws = 2000
#> 
#> == Observation Model ==
#> Regression Coefficients:
#>             Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
#> Intercept       0.66      0.10     0.47     0.88 1.00     1341     1110
#> p_Intercept    -0.49      0.15    -0.80    -0.23 1.00     1125     1028
#> elev_z         -0.54      0.06    -0.67    -0.42 1.00     1337     1098
#> Ielev_zE2      -0.21      0.05    -0.30    -0.13 1.00     1573     1231
#> p_tod_z        -0.03      0.05    -0.12     0.07 1.00     1672     1158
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
# }
```
