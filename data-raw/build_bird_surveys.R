# Build script for data/warbler_counts.rda and data/bird_distances.rda.
#
# Both datasets reshape objects that the spAbundance package (version
# 0.2.1, Doser et al. 2024) ships. They reshape the counts into the
# long layout of mvgam's detection families and leave every count as
# the source holds it. Run from the package root with spAbundance
# installed. mvgam does not depend on spAbundance.
#
# warbler_counts <- spAbundance::hbefCount2015
#   Repeated point counts of 12 bird species at 373 points of the
#   Hubbard Brook valleywide bird survey in 2015 (Rodenhouse and
#   Sillett 2019). One row per species, point and visit. 13 point
#   visits were never made: their counts and covariates are all
#   missing in the source. Their rows are dropped.
#
# bird_distances <- spAbundance::neonDWP
#   Point counts of 16 bird species at 90 NEON points in the Disney
#   Wilderness Preserve in 2018, each surveyed once, with every bird's
#   distance binned into four bands out to 250 m by the spAbundance
#   authors. One row per species, point and band. The band edges are
#   converted from kilometres to metres.
#
# Each point was surveyed in one season. mvgam keys a single-season
# closure unit on `time`, so `time` numbers the points. `site` holds
# the same number under its own name.

stopifnot(requireNamespace("spAbundance", quietly = TRUE))
stopifnot(utils::packageVersion("spAbundance") == "0.2.1")

utils::data("hbefCount2015", package = "spAbundance", envir = environment())
utils::data("neonDWP", package = "spAbundance", envir = environment())

# Long rows from a species x point x replicate array, species-major
long_counts <- function(y, replicate_name) {
  grid <- expand.grid(
    replicate = seq_len(dim(y)[3L]),
    point = seq_len(dim(y)[2L]),
    species = seq_len(dim(y)[1L])
  )
  grid$y <- y[cbind(grid$species, grid$point, grid$replicate)]
  names(grid)[names(grid) == "replicate"] <- replicate_name
  grid
}

# ---- warbler_counts ------------------------------------------------
hb <- hbefCount2015
spp <- dimnames(hb$y)[[1L]]
wc <- long_counts(hb$y, "visit")
visit_cell <- cbind(wc$point, wc$visit)
wc$day <- hb$det.covs$day[visit_cell]
wc$tod <- hb$det.covs$tod[visit_cell]
# The visits the source records as not made
stopifnot(identical(is.na(wc$y), is.na(wc$tod)))
wc <- wc[!is.na(wc$y), , drop = FALSE]
warbler_counts <- data.frame(
  series = factor(spp[wc$species], levels = spp),
  site = as.integer(wc$point),
  time = as.integer(wc$point),
  visit = as.integer(wc$visit),
  y = as.integer(wc$y),
  elev = hb$abund.covs$elev[wc$point],
  day = as.integer(wc$day),
  tod = as.integer(wc$tod),
  easting = unname(hb$coords[wc$point, 1L]),
  northing = unname(hb$coords[wc$point, 2L])
)
rownames(warbler_counts) <- NULL

# ---- bird_distances ------------------------------------------------
nd <- neonDWP
spp <- dimnames(nd$y)[[1L]]
bd <- long_counts(nd$y, "band")
breaks_m <- 1000 * nd$dist.breaks
bird_distances <- data.frame(
  series = factor(spp[bd$species], levels = spp),
  site = as.integer(bd$point),
  time = as.integer(bd$point),
  y = as.integer(bd$y),
  dist_lo = breaks_m[bd$band],
  dist_hi = breaks_m[bd$band + 1L],
  forest = nd$covs$forest[bd$point],
  grass = nd$covs$grass[bd$point],
  wind = as.integer(nd$covs$wind[bd$point]),
  day = as.integer(nd$covs$day[bd$point]),
  area_ha = nd$offset,
  easting = unname(nd$coords[bd$point, 1L]),
  northing = unname(nd$coords[bd$point, 2L])
)
rownames(bird_distances) <- NULL

# The reshape keeps every count the source holds
stopifnot(
  sum(warbler_counts$y) == sum(hb$y, na.rm = TRUE),
  sum(bird_distances$y) == sum(nd$y),
  !anyNA(warbler_counts), !anyNA(bird_distances)
)

save(warbler_counts, file = "data/warbler_counts.rda", compress = "xz")
save(bird_distances, file = "data/bird_distances.rda", compress = "xz")

message("data/warbler_counts.rda: ", nrow(warbler_counts), " rows. ",
        "data/bird_distances.rda: ", nrow(bird_distances), " rows.")
