# Distance-sampling point counts of 16 bird species in Florida

Counts of 16 bird species at 90 points of the National Ecological
Observatory Network (NEON) in the Disney Wilderness Preserve, Florida,
USA, in the 2018 breeding season. Each point was surveyed once, in a
six-minute count. The observer measured each bird's distance with a
laser rangefinder. The counts are binned into four distance bands out to
250 m. Detection falls with distance. The band counts then estimate the
detection function and the abundance together in a
[`distsamp()`](https://nicholasjclark.github.io/mvgam/reference/distsamp.md)
model with `transect = "point"`.

## Usage

``` r
bird_distances
```

## Format

A `data.frame` with 5,760 rows, one per species, point and distance
band:

- series:

  factor of species codes: `EATO` Eastern Towhee, `EAME` Eastern
  Meadowlark, `AMCR` American Crow, `BACS` Bachman's Sparrow, `CARW`
  Carolina Wren, `COGD` Common Ground Dove, `CONI` Common Nighthawk,
  `COYE` Common Yellowthroat, `EABL` Eastern Bluebird, `GCFL` Great
  Crested Flycatcher, `MODO` Mourning Dove, `NOCA` Northern Cardinal,
  `NOMO` Northern Mockingbird, `RBWO` Red-bellied Woodpecker, `RHWO`
  Red-headed Woodpecker, `WEVI` White-eyed Vireo.

- site:

  integer point number, 1 to 90.

- time:

  integer, equal to `site`. Every point was surveyed in a single season.
  A closure unit is then a species at a point, which mvgam keys on
  `series` and `time`.

- y:

  integer count of the species in the band.

- dist_lo, dist_hi:

  numeric edges of the band, in metres. The four bands are 0-25, 25-50,
  50-100 and 100-250 m.

- forest, grass:

  numeric proportions of forest and grassland cover around the point.

- wind:

  integer wind score the observer recorded, from 0 (calm) to 3.

- day:

  integer day of the year of the survey.

- area_ha:

  numeric area of the 250 m circle around the point, 19.63 ha.
  `offset(log(area_ha))` in the abundance formula turns abundance into
  density per hectare.

- easting, northing:

  numeric coordinates of the point in metres, UTM zone 17N (EPSG 32617).

## Source

NEON (National Ecological Observatory Network). Breeding landbird point
counts (DP1.10003.001), RELEASE-2023.
[doi:10.48443/00pg-vm19](https://doi.org/10.48443/00pg-vm19) . Licensed
under CC BY 4.0.

## Details

The frame reshapes the `neonDWP` object of the spAbundance package,
version 0.2.1 (Doser et al. 2024). The authors of that package took the
NEON breeding landbird point counts of 2018, binned each distance into
the four bands and dropped birds beyond 250 m. They also attached the
cover, wind and day covariates. spAbundance 0.1.1 reassigned counts to
their correct points, after NEON found that it had transposed point
identifiers within its sampling grids. The script
`data-raw/build_bird_surveys.R` in the package source builds this frame
in three steps:

- It writes one row for each species, point and band, copying each count
  as the source holds it. A band where the species was not seen holds 0.

- It converts the band edges from kilometres to metres.

- It adds the point's covariates, area and coordinates to each row.

The script checks that the frame's total count equals that of the source
array.

## References

Doser, J. W., Finley, A. O., Kery, M. and Zipkin, E. F. (2024).
spAbundance: an R package for single-species and multi-species spatially
explicit abundance models. *Methods in Ecology and Evolution*, 15,
1024-1033.
[doi:10.1111/2041-210X.14332](https://doi.org/10.1111/2041-210X.14332)

## See also

[`distsamp()`](https://nicholasjclark.github.io/mvgam/reference/distsamp.md)
for the model,
[`jsdgam()`](https://nicholasjclark.github.io/mvgam/reference/jsdgam.md)
for all species at once,
[warbler_counts](https://nicholasjclark.github.io/mvgam/reference/warbler_counts.md)
for repeated-count data. The [distance sampling
article](https://nicholasjclark.github.io/mvgam/articles/distance.html)
analyses these data.

## Examples

``` r
data(bird_distances)
# Eastern Towhee detections per hectare of each band. Few birds were
# recorded within 25 m of the observer. Beyond 25 m the rate falls
# with distance.
towhee <- subset(bird_distances, series == "EATO")
band_ha <- with(towhee, pi * (dist_hi^2 - dist_lo^2) / 1e4)
round(tapply(towhee$y / band_ha, towhee$dist_lo, sum), 1)
#>    0   25   50  100 
#> 25.5 86.6 36.5  0.4 

# \dontrun{
towhee$series <- droplevels(towhee$series)
towhee$forest_z <- as.numeric(scale(towhee$forest))
towhee$wind_f <- factor(towhee$wind)
mod <- mvgam(
  bf(y ~ forest_z + offset(log(area_ha)), sigma ~ wind_f),
  family = distsamp(transect = "point"),
  data = towhee,
  chains = 2, silent = 2
)
summary(mod)
#>  Family: distsamp 
#>   Links: mu = log; sigma = log 
#> Formula: y ~ forest_z + offset(log(area_ha)) 
#>          sigma ~ wind_f 
#>    Data: towhee (Number of observations: 360) 
#>   Draws: 2 chains, each with iter = 2000; warmup = 1000; thin = 1; 
#>          total post-warmup draws = 2000
#> 
#> == Observation Model ==
#> Regression Coefficients:
#>                 Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
#> Intercept           0.22      0.12    -0.01     0.46 1.00     1706     1346
#> sigma_Intercept     3.88      0.05     3.78     3.98 1.00     1890     1525
#> forest_z            0.23      0.08     0.08     0.39 1.00     2608     1248
#> sigma_wind_f1      -0.13      0.07    -0.28     0.01 1.00     2239     1382
#> sigma_wind_f2      -0.49      0.18    -0.83    -0.14 1.00     2463     1541
#> sigma_wind_f3      -0.20      0.13    -0.46     0.05 1.00     2228     1405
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
