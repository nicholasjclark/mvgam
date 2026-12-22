#' Repeated point counts of 12 forest bird species at Hubbard Brook
#'
#' Counts of 12 foliage-gleaning bird species at 373 points of the
#' valleywide bird survey of the Hubbard Brook Experimental Forest, New
#' Hampshire, USA, in the 2015 breeding season. Each point was visited
#' up to three times. Each visit was a 10-minute count of the birds
#' within 100 m of the observer. A bird present at a point can be missed
#' on a visit. The repeat visits then separate abundance from detection
#' in an [nmix()] model.
#'
#' @format A `data.frame` with 13,272 rows, one per species, point and
#'   visit:
#' \describe{
#'   \item{series}{factor of species codes: `AMRE` American Redstart,
#'     `BAWW` Black-and-white Warbler, `BHVI` Blue-headed Vireo, `BLBW`
#'     Blackburnian Warbler, `BLPW` Blackpoll Warbler, `BTBW`
#'     Black-throated Blue Warbler, `BTNW` Black-throated Green Warbler,
#'     `CAWA` Canada Warbler, `MAWA` Magnolia Warbler, `NAWA` Nashville
#'     Warbler, `OVEN` Ovenbird, `REVI` Red-eyed Vireo.}
#'   \item{site}{integer point number, 1 to 373.}
#'   \item{time}{integer, equal to `site`. Every point was surveyed in a
#'     single season. A closure unit is then a species at a point, which
#'     mvgam keys on `series` and `time`.}
#'   \item{visit}{integer visit number, 1 to 3.}
#'   \item{y}{integer count of the species on the visit.}
#'   \item{elev}{numeric elevation of the point, in metres.}
#'   \item{day}{integer day of the year of the visit.}
#'   \item{tod}{integer time of day of the visit, as the source records
#'     it. It runs from 330 to 611, consistent with minutes after
#'     midnight.}
#'   \item{easting, northing}{numeric coordinates of the point in metres,
#'     UTM zone 19N, NAD83.}
#' }
#'
#' @details
#' The frame reshapes the `hbefCount2015` object of the spAbundance
#' package, version 0.2.1 (Doser et al. 2024). That object holds a
#' species x point x visit array of counts, with the elevation, day and
#' time of day of each visit. Doser et al. (2022) prepared it from the
#' valleywide survey data of Rodenhouse and Sillett (2019). The script
#' `data-raw/build_bird_surveys.R` in the package source builds this
#' frame in three steps:
#' * It writes one row for each species, point and visit, copying each
#'   count as the source holds it.
#' * It drops the 13 visits that were never made. The source records
#'   their counts and covariates as missing for every species. A point
#'   then holds one, two or three visits.
#' * It adds the point's elevation and coordinates and the visit's day
#'   and time of day to each row.
#'
#' The script checks that the frame's total count equals that of the
#' source array.
#'
#' @source Rodenhouse, N. and Sillett, S. (2019). Valleywide Bird
#'   Survey, Hubbard Brook Experimental Forest, 1999-2016 (ongoing),
#'   version 3. Environmental Data Initiative.
#'   \doi{10.6073/pasta/faca2b2cf2db9d415c39b695cc7fc217}. Licensed
#'   under CC BY 4.0.
#'
#' @references
#' Doser, J. W., Finley, A. O., Kery, M. and Zipkin, E. F. (2024).
#'   spAbundance: an R package for single-species and multi-species
#'   spatially explicit abundance models. *Methods in Ecology and
#'   Evolution*, 15, 1024-1033. \doi{10.1111/2041-210X.14332}
#'
#' Doser, J. W., Leuenberger, W., Sillett, T. S., Hallworth, M. T. and
#'   Zipkin, E. F. (2022). Integrated community occupancy models: a
#'   framework to assess occurrence and biodiversity dynamics using
#'   multiple data sources. *Methods in Ecology and Evolution*, 13,
#'   919-932. \doi{10.1111/2041-210X.13811}
#'
#' @seealso [nmix()] for the model, [jsdgam()] for all species at once,
#'   [bird_distances] for distance-sampling data.
#'
#' @examples
#' data(warbler_counts)
#' ovenbird <- subset(warbler_counts, series == "OVEN")
#' ovenbird$series <- droplevels(ovenbird$series)
#' # The largest count at each point bounds its abundance from below
#' summary(tapply(ovenbird$y, ovenbird$site, max))
#'
#' \dontrun{
#' ovenbird$elev_z <- as.numeric(scale(ovenbird$elev))
#' ovenbird$tod_z <- as.numeric(scale(ovenbird$tod))
#' mod <- mvgam(
#'   bf(y ~ elev_z + I(elev_z^2), p ~ tod_z),
#'   family = nmix(),
#'   data = ovenbird,
#'   chains = 2, silent = 2
#' )
#' summary(mod)
#' }
"warbler_counts"
