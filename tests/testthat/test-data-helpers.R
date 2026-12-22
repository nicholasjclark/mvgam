# Tests for the data conversion helpers `pivot_detection_array()`,
# `pivot_species_matrix()` and `series_to_mvgam()`. Four layers:
#   1. Layout dispatch: 2D matrix, 3D array, 4D array (multi-season),
#      and named list of matrices (unmarkedFrameOccuMulti) all produce
#      a correctly-shaped long-format data.frame.
#   2. Covariate broadcasting: site_covs, season_covs,
#      site_season_covs, obs_covs (both list and long-data.frame
#      forms) broadcast across the (site, season, visit, species)
#      grid as expected.
#   3. Downstream compatibility: the pivoted frames pass through
#      mvgam's own validators (`build_closure_unit_arrays()`,
#      `mvgam_formula()` parse, `stancode()` codegen with
#      `family = occ()` / `family = nmix()`).
#   4. Time series conversion: ts, msts, tsibble and wide data.frame
#      inputs to the (series, time) layout.

# 1. Layout dispatch ----------------------------------------------------

test_that("2D matrix y pivots to (time, visit, y) long format", {
  set.seed(1L)
  y <- matrix(rbinom(20L, 1L, 0.4), nrow = 5L, ncol = 4L)
  out <- pivot_detection_array(y)
  expect_s3_class(out, "data.frame")
  expect_equal(nrow(out), 5L * 4L)
  expect_true(all(c("site", "visit", "time", "y") %in% colnames(out)))
  # One species keeps a one-level series, which the families need.
  # One season drops the season column.
  expect_identical(levels(out$series), "sp1")
  expect_false("season" %in% colnames(out))
  # time == site for single-season.
  expect_equal(out$time, out$site)
})

test_that("a [J, B] band matrix pivots to the distsamp() layout", {
  # The `y` slot of unmarked's distance frame: four points, three bands
  y <- matrix(c(4L, 2L, 1L, 3L, 3L, 0L, 5L, 1L, 2L, 2L, 2L, 1L),
              nrow = 4L, byrow = TRUE)
  out <- pivot_detection_array(y, dist_breaks = c(0, 25, 50, 100))
  expect_identical(out$y, as.vector(t(y)))
  expect_identical(out$dist_lo, rep(c(0, 25, 50), 4L))
  expect_identical(out$dist_hi, rep(c(25, 50, 100), 4L))
  expect_identical(out$time, rep(1:4, each = 3L))
  # The frame passes the family's own checks
  expect_true(validate_closure_unit_data(out, distsamp(), "y"))
  expect_error(pivot_detection_array(y, dist_breaks = c(0, 50, 100)),
               "distance bands on its last dimension", fixed = TRUE)
})

test_that("bin_distances() counts detections by band and survey", {
  detections <- data.frame(
    site = c(1L, 1L, 1L, 2L, 2L, 2L),
    series = factor(c("wren", "wren", "kite", "wren", "kite", "kite"),
                    levels = c("wren", "kite")),
    # 25 opens the second band and 100 closes the last. 140 is dropped
    distance = c(25, 3, 100, 60, 140, 10),
    group = c(1L, 2L, 3L, 1L, 4L, 2L)
  )
  surveys <- data.frame(site = 1:3, time = 1:3, forest = c(0.2, 0.7, 0.4))
  expect_message(
    out <- bin_distances(detections, surveys, dist_breaks = c(0, 25, 100),
                         count_col = "group"),
    "Dropped 1 detection(s)", fixed = TRUE
  )
  # Site 3 has no detections and keeps its four zero cells
  expect_identical(out$y, c(2L, 1L, 0L, 3L, 0L, 1L, 2L, 0L, 0L, 0L, 0L, 0L))
  expect_identical(levels(out$series), c("wren", "kite"))
  expect_identical(out$forest, rep(surveys$forest, each = 4L))
  expect_true(validate_closure_unit_data(out, distsamp(), "y"))
  detections$series[1L] <- NA
  expect_error(bin_distances(detections, surveys, c(0, 100)),
               "'series' failed: Contains missing values", fixed = TRUE)
  expect_error(bin_distances(detections, surveys[-2L, ], c(0, 100)),
               "Detections outside 'surveys': 3", fixed = TRUE)
})

test_that("3D array y pivots to (series, site, visit, y) long format", {
  set.seed(2L)
  y <- array(rbinom(60L, 1L, 0.4), dim = c(3L, 5L, 4L))
  out <- pivot_detection_array(
    y, species = c("sp1", "sp2", "sp3")
  )
  expect_equal(nrow(out), 3L * 5L * 4L)
  expect_true("series" %in% colnames(out))
  expect_false("season" %in% colnames(out))
  expect_equal(levels(out$series), c("sp1", "sp2", "sp3"))
  # time still equals site for single-season multi-species.
  expect_equal(out$time, out$site)
})

test_that("3D array y picks up species names from dimnames", {
  set.seed(3L)
  y <- array(rbinom(60L, 1L, 0.4), dim = c(3L, 5L, 4L),
              dimnames = list(c("alpha", "beta", "gamma"),
                              NULL, NULL))
  out <- pivot_detection_array(y)
  expect_equal(levels(out$series), c("alpha", "beta", "gamma"))
})

test_that("4D array y emits fused time and side-car season", {
  set.seed(4L)
  N <- 3L; J <- 5L; T_ <- 2L; K <- 4L
  y <- array(rbinom(N * J * T_ * K, 1L, 0.4),
             dim = c(N, J, T_, K))
  out <- pivot_detection_array(
    y, species = c("sp1", "sp2", "sp3")
  )
  expect_equal(nrow(out), N * J * T_ * K)
  expect_true(all(c("series", "site", "season", "visit", "time", "y")
                  %in% colnames(out)))
  # `time = (site - 1) * T + season` is the closure-unit identifier.
  expect_equal(out$time, (out$site - 1L) * T_ + out$season)
  # Each (site, season) pair is exactly one unique `time` value.
  uniq <- unique(out[, c("site", "season", "time")])
  expect_equal(nrow(uniq), J * T_)
  expect_equal(length(unique(uniq$time)), J * T_)
})

test_that("4D array with multi_season = 'hierarchical' emits time = season", {
  set.seed(4L)
  N <- 3L; J <- 5L; T_ <- 4L; K <- 3L
  y <- array(rbinom(N * J * T_ * K, 1L, 0.4),
             dim = c(N, J, T_, K))
  out <- pivot_detection_array(
    y, species = c("sp1", "sp2", "sp3"),
    multi_season = "hierarchical"
  )
  expect_equal(nrow(out), N * J * T_ * K)
  # `time = season` rather than the fused encoding. `site` is
  # retained as a side-car covariate for use in obs_formula.
  expect_equal(out$time, out$season)
  expect_true("site" %in% colnames(out))
  # Distinct `time` values match the number of seasons, not
  # (site, season) pairs.
  expect_equal(length(unique(out$time)), T_)
  # Closure-unit grouping (series, site, time): one unit per
  # (species, site, season).
  arrays <- mvgam:::build_closure_unit_arrays(
    out, response_var = "y", compute_y_max = FALSE,
    unit_grouping_vars = c("series", "site", "time")
  )
  expect_equal(arrays$N_unit, N * J * T_)
  expect_true(all(arrays$n_rep == K))
})

test_that("multi_season is ignored for single-season inputs", {
  # 2D and 3D inputs have only one season; both modes should give
  # identical output.
  set.seed(4L)
  y3 <- array(rbinom(60L, 1L, 0.4), dim = c(3L, 5L, 4L))
  out_default <- pivot_detection_array(
    y3, species = c("sp1", "sp2", "sp3")
  )
  out_hier <- pivot_detection_array(
    y3, species = c("sp1", "sp2", "sp3"),
    multi_season = "hierarchical"
  )
  expect_identical(out_default, out_hier)
})

test_that("invalid multi_season choice errors via match.arg", {
  y <- matrix(rbinom(20L, 1L, 0.4), 5L, 4L)
  expect_error(
    pivot_detection_array(y, multi_season = "bogus"),
    "should be one of"
  )
})

test_that("named list of matrices is OccuMulti-style multi-species", {
  set.seed(5L)
  y <- list(
    sp1 = matrix(rbinom(20L, 1L, 0.4), 5L, 4L),
    sp2 = matrix(rbinom(20L, 1L, 0.4), 5L, 4L)
  )
  out <- pivot_detection_array(y)
  expect_equal(nrow(out), 2L * 5L * 4L)
  expect_equal(levels(out$series), c("sp1", "sp2"))
})

test_that("list y errors when entries are unnamed", {
  y <- list(
    matrix(rbinom(20L, 1L, 0.4), 5L, 4L),
    matrix(rbinom(20L, 1L, 0.4), 5L, 4L)
  )
  expect_error(pivot_detection_array(y), "fully named")
})

test_that("unsupported y layout errors cleanly", {
  # 5D array isn't a recognised shape.
  y <- array(0, dim = c(2L, 3L, 4L, 5L, 6L))
  expect_error(pivot_detection_array(y), "unsupported layout")
})

test_that("NA cells drop from the output", {
  y <- matrix(c(1, 0, NA, 1,
                1, 1, 0,  0,
                NA, NA, NA, NA),
              nrow = 3L, byrow = TRUE)
  out <- pivot_detection_array(y)
  expect_equal(nrow(out), sum(!is.na(y)))
  expect_false(any(is.na(out$y)))
})

# 2. Covariate broadcasting --------------------------------------------

test_that("site_covs broadcast across visits + species", {
  set.seed(6L)
  J <- 5L; K <- 3L; N <- 2L
  y <- array(rbinom(N * J * K, 1L, 0.4), dim = c(N, J, K))
  sc <- data.frame(env = rnorm(J), habitat = letters[seq_len(J)])
  out <- pivot_detection_array(y, site_covs = sc)
  expect_equal(nrow(out), N * J * K)
  # Per-site env value is identical across the J replicate rows.
  for (i in seq_len(J)) {
    expect_equal(
      length(unique(out$env[out$site == i])), 1L
    )
    expect_equal(out$env[out$site == i][1L], sc$env[i])
  }
})

test_that("obs_covs as list broadcasts across (site, visit)", {
  set.seed(7L)
  J <- 5L; K <- 3L; N <- 2L
  y <- array(rbinom(N * J * K, 1L, 0.4), dim = c(N, J, K))
  obs <- list(temp = matrix(rnorm(J * K), J, K))
  out <- pivot_detection_array(y, obs_covs = obs)
  # Check one (site, visit, species) cell matches the source matrix.
  one <- out[out$site == 2L & out$visit == 3L & out$series == "sp1", ]
  expect_equal(one$temp, obs$temp[2L, 3L])
})

test_that("obs_covs as long-format data.frame matches unmarked layout", {
  set.seed(8L)
  J <- 4L; K <- 3L
  y <- matrix(rbinom(J * K, 1L, 0.4), J, K)
  # unmarked stores obsCovs site-major + visit-fastest:
  # row1.visit1, row1.visit2, ..., row1.visitK, row2.visit1, ...
  obs_df <- data.frame(
    temp = as.vector(t(matrix(rnorm(J * K), J, K)))
  )
  # Capture the matrix that produced obs_df so we can check
  # round-trip recovery.
  src <- matrix(obs_df$temp, J, K, byrow = TRUE)
  out <- pivot_detection_array(y, obs_covs = obs_df)
  one <- out[out$site == 3L & out$visit == 2L, ]
  expect_equal(one$temp, src[3L, 2L])
})

test_that("multi-season covariate args broadcast correctly", {
  set.seed(9L)
  N <- 2L; J <- 4L; T_ <- 3L; K <- 2L
  y <- array(rbinom(N * J * T_ * K, 1L, 0.4),
              dim = c(N, J, T_, K))
  sc <- data.frame(elev = rnorm(J))
  cc <- data.frame(year = seq_len(T_))
  ssc <- list(
    habitat_score = matrix(rnorm(J * T_), J, T_)
  )
  obs <- list(
    effort = array(rnorm(J * T_ * K), dim = c(J, T_, K))
  )
  out <- pivot_detection_array(
    y, site_covs = sc, season_covs = cc,
    site_season_covs = ssc, obs_covs = obs
  )
  expect_equal(nrow(out), N * J * T_ * K)
  # Check broadcasts on one cell.
  row1 <- out[out$series == "sp1" & out$site == 2L &
                out$season == 3L & out$visit == 1L, ]
  expect_equal(row1$elev,           sc$elev[2L])
  expect_equal(row1$year,           cc$year[3L])
  expect_equal(row1$habitat_score,  ssc$habitat_score[2L, 3L])
  expect_equal(row1$effort,         obs$effort[2L, 3L, 1L])
})

test_that("reserved-name overlap on covariate args is rejected", {
  y <- matrix(rbinom(20L, 1L, 0.4), 5L, 4L)
  bad_site_covs <- data.frame(time = rnorm(5L))
  expect_error(
    pivot_detection_array(y, site_covs = bad_site_covs),
    "reserved output columns"
  )
})

# 3. Downstream compatibility ------------------------------------------

test_that("3D pivot output passes through build_closure_unit_arrays", {
  set.seed(10L)
  N <- 3L; J <- 6L; K <- 4L
  y <- array(rbinom(N * J * K, 1L, 0.4), dim = c(N, J, K))
  long <- pivot_detection_array(y, species = paste0("sp", 1:N))
  # `build_closure_unit_arrays()` is mvgam's internal closure-unit
  # validator + index builder. Default grouping is (series, time)
  # for closure-unit families; long$series + long$time should give
  # N * J unique closure units, each with K visits.
  arrays <- mvgam:::build_closure_unit_arrays(
    long, response_var = "y", compute_y_max = FALSE,
    unit_grouping_vars = c("series", "time")
  )
  expect_equal(arrays$N_unit, N * J)
  expect_true(all(arrays$n_rep == K))
})

test_that("4D multi-season pivot passes build_closure_unit_arrays", {
  set.seed(11L)
  N <- 3L; J <- 5L; T_ <- 2L; K <- 4L
  y <- array(rbinom(N * J * T_ * K, 1L, 0.4),
              dim = c(N, J, T_, K))
  long <- pivot_detection_array(y, species = paste0("sp", 1:N))
  arrays <- mvgam:::build_closure_unit_arrays(
    long, response_var = "y", compute_y_max = FALSE,
    unit_grouping_vars = c("series", "time")
  )
  # Multi-season: closure units = N species * J sites * T seasons.
  expect_equal(arrays$N_unit, N * J * T_)
  expect_true(all(arrays$n_rep == K))
})


# 4. series_to_mvgam() --------------------------------------------------

test_that("a ts converts with its cycle as the season", {
  x <- window(AirPassengers, start = c(1950, 4))
  out <- series_to_mvgam(x)
  expect_identical(out$y, as.numeric(x))
  expect_identical(out$season, as.integer(stats::cycle(x)))

  # Each column of an mts is a series, rows ordered by time
  m <- cbind(male = mdeaths, female = fdeaths)
  out <- series_to_mvgam(m)
  expect_identical(levels(out$series), c("male", "female"))
  expect_identical(out$time, rep(1:72, each = 2L))
  expect_identical(out$y[out$series == "female"], as.numeric(fdeaths))
})

test_that("an msts gives one season column per period", {
  x <- stats::ts(rnorm(30), frequency = 7)
  attr(x, "msts") <- c(7, 10.5)
  out <- series_to_mvgam(x)
  expect_identical(out$season_7, as.integer(stats::cycle(x)))
  expect_identical(
    out$season_10.5, as.integer(floor(round(stats::time(x) * 7) %% 10.5) + 1)
  )
})


test_that("a wide data.frame pivots with series in column order", {
  skip_if_not_installed("tsibble")
  wide <- data.frame(
    date = as.Date("2024-01-01") + c(0:1, 4:9),
    zeta = 1:8, alpha = 11:18
  )
  out <- series_to_mvgam(wide, h = 2L)
  expect_identical(levels(out$data_train$series), c("zeta", "alpha"))
  expect_identical(sum(is.na(out$data_train$y)), 4L)
  expect_identical(unique(out$data_test$time), 9:10)
})

test_that("series_to_mvgam() refuses a calendar month held as a Date", {
  skip_if_not_installed("tsibble")
  x <- tsibble::tsibble(
    date = seq(as.Date("2020-01-01"), by = "month", length.out = 6L),
    y = 1:6, index = "date"
  )
  expect_error(series_to_mvgam(x), "yearmonth")
})
