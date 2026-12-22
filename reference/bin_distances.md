# Count detections by distance band for distance sampling

Field data for distance sampling usually hold one row per detection,
with its distance from the line or point.
[`distsamp()`](https://nicholasjclark.github.io/mvgam/reference/distsamp.md)
takes counts by distance band instead, with one row per species, survey
and band. This function counts the detections in each band. Every survey
keeps all of its bands: a band without a detection takes a count of
zero.

## Usage

``` r
bin_distances(
  detections,
  surveys,
  dist_breaks,
  by = NULL,
  distance_col = "distance",
  series_col = "series",
  count_col = NULL,
  y_col = "y"
)
```

## Arguments

- detections:

  A `data.frame` with one row per detection. It holds the distance, the
  columns that identify the survey and, for several species, the
  species.

- surveys:

  A `data.frame` with one row per survey, including the surveys without
  a detection. Its other columns are copied to the survey's rows, as
  covariates.

- dist_breaks:

  Numeric, increasing edges of the distance bands. Each band includes
  its lower edge. The last band also includes its upper edge. A
  detection outside the first and last edges is dropped, which truncates
  the data at those distances.

- by:

  Character, the columns that identify a survey in both data frames,
  such as `c("site", "visit")`. Defaults to the columns the two frames
  share, other than the distance, species and count columns.

- distance_col:

  Name of the distance column in `detections`. Defaults to `"distance"`.

- series_col:

  Name of the species column. Defaults to `"series"`. When `detections`
  has no such column, every detection belongs to one species, labelled
  `sp1`.

- count_col:

  Optional name of a column of `detections` holding the number of
  individuals in each detection, such as a group size. `NULL` (the
  default) counts each row as one individual.

- y_col:

  Name of the count column in the output. Defaults to `"y"`.

## Value

A long `data.frame` with one row per survey, species and band: the
species in `series`, the survey columns, the band edges in `dist_lo` and
`dist_hi`, the count in `y`, then the other columns of `surveys`. A
factor species column keeps its level order.

## See also

[`distsamp()`](https://nicholasjclark.github.io/mvgam/reference/distsamp.md)
for the family.
[`pivot_detection_array()`](https://nicholasjclark.github.io/mvgam/reference/pivot_detection_array.md)
converts counts already held as a sites-by-bands matrix. The [distance
sampling
article](https://nicholasjclark.github.io/mvgam/articles/distance.html)
fits binned counts.

Other model fitting:
[`check_newdata()`](https://nicholasjclark.github.io/mvgam/reference/check_newdata.md),
[`jsdgam()`](https://nicholasjclark.github.io/mvgam/reference/jsdgam.md),
[`mvgam()`](https://nicholasjclark.github.io/mvgam/reference/mvgam.md),
[`mvgam_data()`](https://nicholasjclark.github.io/mvgam/reference/mvgam_data.md),
[`mvgam_multiple()`](https://nicholasjclark.github.io/mvgam/reference/mvgam_multiple.md),
[`pivot_detection_array()`](https://nicholasjclark.github.io/mvgam/reference/pivot_detection_array.md),
[`pivot_species_matrix()`](https://nicholasjclark.github.io/mvgam/reference/pivot_species_matrix.md),
[`print.mvgam_formula()`](https://nicholasjclark.github.io/mvgam/reference/mvgam_formula.md),
[`series_to_mvgam()`](https://nicholasjclark.github.io/mvgam/reference/series_to_mvgam.md),
[`stancode.mvgam_formula()`](https://nicholasjclark.github.io/mvgam/reference/stancode.mvgam_formula.md),
[`update.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/update.mvgam.md)

## Author

Nicholas J Clark

## Examples

``` r
# Five detections at three points. Point 3 has none
detections <- data.frame(
  site = c(1, 1, 1, 2, 2),
  distance = c(12, 30, 61, 8, 140)
)
surveys <- data.frame(site = 1:3, forest = c(0.2, 0.7, 0.4))
# The 140 m detection is beyond the last edge and is dropped
binned <- bin_distances(detections, surveys,
                        dist_breaks = c(0, 25, 50, 100))
#> Dropped 1 detection(s) outside the distance bands [0, 100].
binned
#>   series site dist_lo dist_hi y forest
#> 1    sp1    1       0      25 1    0.2
#> 2    sp1    1      25      50 1    0.2
#> 3    sp1    1      50     100 1    0.2
#> 4    sp1    2       0      25 1    0.7
#> 5    sp1    2      25      50 0    0.7
#> 6    sp1    2      50     100 0    0.7
#> 7    sp1    3       0      25 0    0.4
#> 8    sp1    3      25      50 0    0.4
#> 9    sp1    3      50     100 0    0.4

# Each point is one closure unit, keyed on time
binned$time <- binned$site
```
