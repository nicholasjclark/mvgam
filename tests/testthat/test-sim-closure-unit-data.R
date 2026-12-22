# Fixture-free tests for sim_closure_unit_data(). Confirms shape,
# class, and truth-bundle invariants for each recipe x family
# combination without compiling Stan; downstream recovery checks
# (truth vs posterior mean of psi / lambda) live in tests/local/.


test_that("type 1 occ single-species emits the expected layout", {
  s <- sim_closure_unit_data(
    type = 1L, family = occ(), n_sites = 30L,
    n_visits = 4L, seed = 1L
  )
  expect_s3_class(s, "mvgam_sim_closure_unit")
  expect_equal(dim(s$y_array), c(1L, 30L, 1L, 4L))
  expect_setequal(
    names(s$data_train),
    c("visit", "site", "series", "time", "y", "cap", "env", "tod_c")
  )
  expect_true(all(s$data_train$cap == 1L))
  expect_true(all(s$data_train$y %in% c(0L, 1L)))
  # Sorted by (series, time, visit) so closure_unit_arrays sees
  # the K visits per unit in order.
  expect_equal(s$data_train$series, factor(rep("sp_1", 120L),
                                            levels = "sp_1"))
  expect_equal(s$data_train$time, rep(1:30, each = 4L))
  expect_equal(s$data_train$visit,
                rep(1:4, times = 30L))
})


test_that("type 2 emits the second covariate on each linpred", {
  s <- sim_closure_unit_data(
    type = 2L, family = occ(), n_sites = 25L, seed = 2L
  )
  expect_true(all(c("env", "elev", "tod_c", "effort") %in%
                    names(s$data_train)))
  expect_named(
    s$truth$state_coefs,
    c("intercept", "env", "elev")
  )
  expect_named(
    s$truth$detection_coefs,
    c("intercept", "tod_c", "effort")
  )
})


test_that("nmix family produces integer counts and cap = K_max", {
  s <- sim_closure_unit_data(
    type = 1L, family = nmix(), n_sites = 20L,
    K_max = 15L, seed = 3L
  )
  expect_true(all(s$data_train$cap == 15L))
  expect_true(all(s$data_train$y >= 0L))
  expect_named(s$truth, c("state_coefs", "detection_coefs", "p",
                            "lambda", "N"))
  expect_equal(dim(s$truth$lambda), c(1L, 20L))
  expect_equal(dim(s$truth$N), c(1L, 20L))
})


test_that("every nmix variant holds the abundance to K_max", {
  # `K_max` is documented as the cap on the latent abundance for
  # every `nmix()` variant, and each variant's likelihood integrates
  # the abundance up to it. The Royle-Nichols and Poisson-Poisson
  # draws ignored it.
  for (type in c("poisson_binomial", "royle_nichols", "poisson_poisson")) {
    s <- sim_closure_unit_data(type = 1L, family = nmix(type),
                               n_sites = 60L, K_max = 2L, seed = 21L)
    expect_lte(max(s$truth$N), 2L)
    expect_gt(max(s$truth$N), 0L)
  }
})


test_that("multi-species emits per-species coef matrices", {
  s <- sim_closure_unit_data(
    type = 2L, family = occ(),
    n_species = 4L, n_sites = 15L, seed = 4L
  )
  expect_equal(dim(s$truth$state_coefs), c(4L, 3L))
  expect_equal(dim(s$truth$detection_coefs), c(4L, 3L))
  expect_equal(dim(s$y_array), c(4L, 15L, 1L, 4L))
  expect_equal(levels(s$data_train$series),
                paste0("sp_", 1:4))
})


test_that("n_lv > 0 carries loadings + lv in truth", {
  s <- sim_closure_unit_data(
    type = 1L, family = occ(),
    n_species = 3L, n_sites = 20L, n_lv = 2L, seed = 5L
  )
  expect_equal(dim(s$truth$loadings), c(3L, 2L))
  expect_equal(dim(s$truth$lv), c(20L, 2L))
})


test_that("n_lv > 0 requires n_species > 1", {
  expect_error(
    sim_closure_unit_data(n_lv = 2L, n_species = 1L),
    "n_lv > 0 requires n_species >= 2"
  )
})


test_that("non-closure-unit families are rejected up front", {
  expect_error(
    sim_closure_unit_data(family = gaussian()),
    "must be a closure-unit family"
  )
})


test_that("seed gives reproducible draws", {
  a <- sim_closure_unit_data(type = 1L, family = occ(),
                              n_sites = 10L, seed = 99L)
  b <- sim_closure_unit_data(type = 1L, family = occ(),
                              n_sites = 10L, seed = 99L)
  expect_identical(a$y_array, b$y_array)
  expect_identical(a$truth$state_coefs, b$truth$state_coefs)
})


test_that("summary prints non-degenerate detection-rate diagnostic", {
  s <- sim_closure_unit_data(type = 1L, family = occ(),
                              n_sites = 50L, seed = 7L)
  smry <- summary(s)
  expect_output(print(smry), "Non-zero observation fraction")
  # Detection fraction in (0, 1) -- not all-zeros, not all-ones.
  expect_gt(smry$non_zero_fraction, 0)
  expect_lt(smry$non_zero_fraction, 1)
})


test_that("y_array round-trips through pivot_detection_array()", {
  s <- sim_closure_unit_data(
    type = 1L, family = occ(),
    n_species = 3L, n_sites = 20L, seed = 8L
  )
  env <- stats::rnorm(20L)
  tod <- matrix(stats::runif(20L * 4L), nrow = 20L)
  pivoted <- pivot_detection_array(
    s$y_array,
    site_covs = data.frame(env = env),
    obs_covs  = list(tod_c = tod),
    site_col   = "site", visit_col = "visit",
    series_col = "series", y_col = "y"
  )
  # A single season carries no column of its own, and `time` is the
  # closure-unit identifier.
  expect_identical(
    names(pivoted),
    c("series", "site", "visit", "time", "y", "env", "tod_c")
  )
  sp <- as.integer(pivoted$series)
  si <- pivoted$site
  vi <- pivoted$visit
  # Visit runs fastest, then species, then site.
  expect_identical(vi, rep(1:4, times = 60L))
  expect_identical(sp, rep(rep(1:3, each = 4L), 20L))
  expect_identical(si, rep(1:20, each = 12L))
  expect_identical(levels(pivoted$series), paste0("sp_", 1:3))
  # One season makes the closure-unit time the site index.
  expect_identical(pivoted$time, si)
  # The round trip itself: every cell equals the array value at its
  # own (species, site, season = 1, visit).
  expect_identical(pivoted$y, s$y_array[cbind(sp, si, 1L, vi)])
  # Site covariates repeat by site; visit covariates index
  # (site, visit).
  expect_identical(pivoted$env, env[si])
  expect_equal(pivoted$tod_c, tod[cbind(si, vi)])
})


test_that("colliding output column names are refused", {
  s <- sim_closure_unit_data(
    type = 1L, family = occ(), n_sites = 5L, seed = 3L
  )
  # `season_col` given the default `time_col` name wrote both to one
  # column and returned a frame with no closure-unit identifier.
  expect_error(
    pivot_detection_array(s$y_array, season_col = "time"),
    "Output column names must be distinct"
  )
  expect_error(
    pivot_detection_array(s$y_array, site_col = "y"),
    "Output column names must be distinct"
  )
  expect_error(
    pivot_detection_array(s$y_array, series_col = "site"),
    "Output column names must be distinct"
  )
})


test_that("detection is simulated on the scale of the family's link", {
  # `truth$p` is the detection parameter predict(type = "detection")
  # estimates, rebuilt here from the predictor through each family's
  # inverse link.
  families <- list(occ(), nmix("poisson_binomial"),
                   nmix("royle_nichols"), nmix("poisson_poisson"))
  for (fam in families) {
    s <- sim_closure_unit_data(type = 1L, family = fam, n_sites = 12L,
                               n_visits = 3L, seed = 11L)
    d <- s$data_train
    coefs <- s$truth$detection_coefs
    eta <- coefs[["intercept"]] + coefs[["tod_c"]] * d$tod_c
    expected <- stats::make.link(fam$link_p)$linkinv(eta)
    # `truth$p` is `[species, site, visit]`; the frame runs visits
    # within sites.
    expect_equal(as.vector(t(s$truth$p[1L, , ])), expected)
  }
})


test_that("distsamp() draws band counts from each unit's abundance", {
  s <- sim_closure_unit_data(family = distsamp(), n_sites = 12L,
                             n_visits = 2L, K_max = 4L,
                             dist_breaks = c(0, 10, 40), seed = 5L)
  d <- s$data_train
  # Two bands per visit, their counts the array's fifth dimension
  expect_identical(d$dist_hi[1:2], c(10, 40))
  band <- match(d$dist_lo, c(0, 10))
  expect_identical(d$y, as.integer(s$y_array[cbind(1L, d$site, 1L,
                                                    d$visit, band)]))
  # The predictor plus log(w / 2) gives log(sigma)
  coefs <- s$truth$detection_coefs
  first <- band == 1L
  expect_equal(log(as.vector(t(s$truth$sigma[1L, , ]))),
               coefs[["intercept"]] + coefs[["tod_c"]] * d$tod_c[first] +
                 log(20))
  # Each sigma sits within a factor of three of w / 2
  expect_lt(max(abs(log(s$truth$sigma / 20))), log(3))
  # A visit records at most the unit's abundance, which K_max caps
  totals <- tapply(d$y, list(d$site, d$visit), sum)
  expect_true(all(totals <= as.vector(s$truth$N)))
  expect_lte(max(s$truth$N), 4L)
  # The 5-D array pivots back to the frame's counts and bands
  pivoted <- pivot_detection_array(s$y_array, dist_breaks = c(0, 10, 40))
  expect_identical(pivoted[c("time", "visit", "dist_lo", "dist_hi", "y")],
                   d[c("time", "visit", "dist_lo", "dist_hi", "y")])
  # Over seasons, `time` indexes the season and the AR(1) trend shifts
  # every site's log abundance in it
  expect_error(sim_closure_unit_data(family = distsamp(), n_seasons = 2L),
               "multi-season")
  s <- sim_closure_unit_data(family = distsamp(multi_season = TRUE),
                             n_sites = 3L, n_visits = 2L, n_seasons = 5L,
                             dist_breaks = c(0, 10, 40), seed = 5L)
  d <- s$data_train
  band <- match(d$dist_lo, c(0, 10))
  expect_identical(d$y, as.integer(s$y_array[cbind(1L, d$site, d$time,
                                                    d$visit, band)]))
  coefs <- s$truth$state_coefs
  env <- d$env[match(1:3, d$site)]
  expect_equal(log(s$truth$lambda[1L, , ]),
               coefs[["intercept"]] + coefs[["env"]] * env +
                 outer(rep(1, 3L), s$truth$trend[1L, ]))
})


test_that("draw_recipe_coefs produces community-mean structure", {
  # The simulator draws one community mean per covariate, then
  # per-species slopes around it with sd 0.5. Across 50 species the
  # empirical sd of each covariate's slopes sits near 0.5. The
  # community mean can be large or small; the spread is what is
  # pinned.
  set.seed(2024)
  s <- sim_closure_unit_data(
    type = 2L, family = occ(),
    n_species = 50L, n_sites = 5L, n_visits = 2L
  )
  state <- s$truth$state_coefs
  expect_true(all(c("env", "elev") %in% colnames(state)))
  # Per-covariate spread across species (sd of slopes).
  env_sd  <- stats::sd(state[, "env"])
  elev_sd <- stats::sd(state[, "elev"])
  # A tolerance of 0.25 separates sd 0.5 from an iid N(0, 0.75)
  # draw, whose empirical sd lands near 0.75.
  expect_lt(abs(env_sd  - 0.5), 0.25)
  expect_lt(abs(elev_sd - 0.5), 0.25)
})
