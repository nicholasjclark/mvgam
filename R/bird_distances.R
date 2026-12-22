#' Distance-sampling point counts of 16 bird species in Florida
#'
#' Counts of 16 bird species at 90 points of the National Ecological
#' Observatory Network (NEON) in the Disney Wilderness Preserve,
#' Florida, USA, in the 2018 breeding season. Each point was surveyed
#' once, in a six-minute count. The observer measured each bird's
#' distance with a laser rangefinder. The counts are binned into four
#' distance bands out to 250 m. Detection falls with distance. The
#' band counts then estimate the detection function and the abundance
#' together in a [distsamp()] model with `transect = "point"`.
#'
#' @format A `data.frame` with 5,760 rows, one per species, point and
#'   distance band:
#' \describe{
#'   \item{series}{factor of species codes: `EATO` Eastern Towhee,
#'     `EAME` Eastern Meadowlark, `AMCR` American Crow, `BACS`
#'     Bachman's Sparrow, `CARW` Carolina Wren, `COGD` Common
#'     Ground Dove, `CONI` Common Nighthawk, `COYE` Common
#'     Yellowthroat, `EABL` Eastern Bluebird, `GCFL` Great Crested
#'     Flycatcher, `MODO` Mourning Dove, `NOCA` Northern Cardinal,
#'     `NOMO` Northern Mockingbird, `RBWO` Red-bellied Woodpecker,
#'     `RHWO` Red-headed Woodpecker, `WEVI` White-eyed Vireo.}
#'   \item{site}{integer point number, 1 to 90.}
#'   \item{time}{integer, equal to `site`. Every point was surveyed in a
#'     single season. A closure unit is then a species at a point, which
#'     mvgam keys on `series` and `time`.}
#'   \item{y}{integer count of the species in the band.}
#'   \item{dist_lo, dist_hi}{numeric edges of the band, in metres. The
#'     four bands are 0-25, 25-50, 50-100 and 100-250 m.}
#'   \item{forest, grass}{numeric proportions of forest and grassland
#'     cover around the point.}
#'   \item{wind}{integer wind score the observer recorded, from 0 (calm)
#'     to 3.}
#'   \item{day}{integer day of the year of the survey.}
#'   \item{area_ha}{numeric area of the 250 m circle around the point,
#'     19.63 ha. `offset(log(area_ha))` in the abundance formula turns
#'     abundance into density per hectare.}
#'   \item{easting, northing}{numeric coordinates of the point in metres,
#'     UTM zone 17N (EPSG 32617).}
#' }
#'
#' @details
#' The frame reshapes the `neonDWP` object of the spAbundance package,
#' version 0.2.1 (Doser et al. 2024). The authors of that package took
#' the NEON breeding landbird point counts of 2018, binned each
#' distance into the four bands and dropped birds beyond 250 m. They
#' also attached the cover, wind and day covariates. spAbundance 0.1.1
#' reassigned counts to their correct points, after NEON found that it
#' had transposed point identifiers within its sampling grids. The script
#' `data-raw/build_bird_surveys.R` in the package source builds this
#' frame in three steps:
#' * It writes one row for each species, point and band, copying each
#'   count as the source holds it. A band where the species was not
#'   seen holds 0.
#' * It converts the band edges from kilometres to metres.
#' * It adds the point's covariates, area and coordinates to each row.
#'
#' The script checks that the frame's total count equals that of the
#' source array.
#'
#' @source NEON (National Ecological Observatory Network). Breeding
#'   landbird point counts (DP1.10003.001), RELEASE-2023.
#'   \doi{10.48443/00pg-vm19}. Licensed under CC BY 4.0.
#'
#' @references
#' Doser, J. W., Finley, A. O., Kery, M. and Zipkin, E. F. (2024).
#'   spAbundance: an R package for single-species and multi-species
#'   spatially explicit abundance models. *Methods in Ecology and
#'   Evolution*, 15, 1024-1033. \doi{10.1111/2041-210X.14332}
#'
#' @seealso [distsamp()] for the model, [jsdgam()] for all species at
#'   once, [warbler_counts] for repeated-count data. The
#'   `r mvgam_article("distance", "distance sampling article")` analyses
#'   these data.
#'
#' @examples
#' data(bird_distances)
#' # Eastern Towhee detections per hectare of each band. Few birds were
#' # recorded within 25 m of the observer. Beyond 25 m the rate falls
#' # with distance.
#' towhee <- subset(bird_distances, series == "EATO")
#' band_ha <- with(towhee, pi * (dist_hi^2 - dist_lo^2) / 1e4)
#' round(tapply(towhee$y / band_ha, towhee$dist_lo, sum), 1)
#'
#' \dontrun{
#' towhee$series <- droplevels(towhee$series)
#' towhee$forest_z <- as.numeric(scale(towhee$forest))
#' towhee$wind_f <- factor(towhee$wind)
#' mod <- mvgam(
#'   bf(y ~ forest_z + offset(log(area_ha)), sigma ~ wind_f),
#'   family = distsamp(transect = "point"),
#'   data = towhee,
#'   chains = 2, silent = 2
#' )
#' summary(mod)
#' }
"bird_distances"
