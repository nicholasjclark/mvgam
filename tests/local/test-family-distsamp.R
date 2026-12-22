# Hierarchical distance sampling with `distsamp()`.
#
# Two fits reach the two paths of the Stan density. A scalar `sigma`
# lets the program compute each band's probability once and share it
# over the rows. A `sigma` formula computes it per row.
#
#   fit_line:  two species over 12 sites and 8 seasons, one survey of
#              each site in each season. Two more seasons are held
#              out for the forecast. A line transect with a half-normal
#              key and a scalar `sigma`. The abundance
#              follows a habitat slope and an AR(1) trend per species
#              over seasons. `distsamp(multi_season = TRUE)` keys a
#              unit on (series, site, time).
#   fit_point: one species at 40 points, three visits each, a point
#              transect with a hazard-rate key, availability, and
#              `sigma ~ tod_c` varying by visit. The data come from
#              `sim_closure_unit_data()`.
#
# The species levels of fit_line run against alphabetical order and
# its seasons start at 3. A method that sorts the series or uses a
# rank as a time then fails here.
#
# Run with:
#   testthat::test_file("tests/local/test-family-distsamp.R")

suppressMessages({
  devtools::load_all(".", quiet = TRUE)
  library(posterior)
  library(testthat)
})


# -- Line transects over seasons ---------------------------------------

set.seed(5150L)
series_levels <- c("upper", "lower")
stopifnot(!identical(series_levels, sort(series_levels)))
n_site <- 12L
season_vals <- 3:12
train_end <- 10L
line_breaks <- c(0, 15, 35, 60, 100)
line_design <- distsamp_design(distsamp(multi_season = TRUE))
sigma_line <- 35
ar_true <- 0.6
sd_true <- 0.4
b0_true <- c(upper = log(8), lower = log(5))
b_habitat <- 0.5

habitat <- as.numeric(scale(rnorm(n_site)))
trend <- matrix(0, length(season_vals), 2L,
                dimnames = list(NULL, series_levels))
for (s in series_levels) {
  trend[1L, s] <- rnorm(1L, 0, sd_true / sqrt(1 - ar_true^2))
  for (t in seq_along(season_vals)[-1L]) {
    trend[t, s] <- ar_true * trend[t - 1L, s] + rnorm(1L, 0, sd_true)
  }
}

line_units <- expand.grid(
  site = seq_len(n_site), series = series_levels,
  season = seq_along(season_vals), stringsAsFactors = FALSE
)
line_units$mu <- exp(b0_true[line_units$series] +
                       b_habitat * habitat[line_units$site] +
                       trend[cbind(line_units$season,
                                   match(line_units$series, series_levels))])
n_band <- length(line_breaks) - 1L
pi_line <- distsamp_bin_prob(
  line_breaks[-(n_band + 1L)], line_breaks[-1L], max(line_breaks),
  sigma_line, design = line_design
)
# One survey thins each unit's Poisson abundance into Poisson band counts
line_all <- data.frame(
  series = factor(rep(line_units$series, each = n_band),
                  levels = series_levels),
  site = factor(rep(line_units$site, each = n_band)),
  time = rep(season_vals[line_units$season], each = n_band),
  dist_lo = rep(line_breaks[-(n_band + 1L)], nrow(line_units)),
  dist_hi = rep(line_breaks[-1L], nrow(line_units)),
  habitat = rep(habitat[line_units$site], each = n_band)
)
line_all$y <- stats::rpois(nrow(line_all),
                           rep(line_units$mu, each = n_band) * pi_line)
dat_line <- line_all[line_all$time <= train_end, ]
dat_line_test <- line_all[line_all$time > train_end, ]
rownames(dat_line_test) <- NULL

line_truth <- list(
  series_levels = series_levels, season_vals = season_vals,
  breaks = line_breaks, sigma = sigma_line, ar = ar_true,
  sd = sd_true, b0 = b0_true, b_habitat = b_habitat,
  habitat = habitat, trend = trend
)

fit_line <- cached_fit(
  "val_mvgam_distsamp_line.rds",
  function() {
    mvgam(
      formula = y ~ series + habitat, trend_formula = ~ AR(p = 1),
      data = dat_line, family = distsamp(multi_season = TRUE),
      chains = 2L, iter = 1000L, warmup = 500L,
      silent = 2, backend = "cmdstanr"
    )
  },
  key = line_truth
)


# -- Point transects with repeated visits ------------------------------

point_family <- distsamp(transect = "point", key = "hazard",
                         availability = TRUE)
point_sim <- sim_closure_unit_data(
  type = 1L, family = point_family, n_species = 1L, n_sites = 40L,
  n_visits = 3L, dist_breaks = c(0, 20, 45, 75, 110), seed = 77L
)
dat_point <- point_sim$data_train

fit_point <- cached_fit(
  "val_mvgam_distsamp_point.rds",
  function() {
    mvgam(
      formula = bf(y ~ env, sigma ~ tod_c),
      data = dat_point, family = point_family,
      chains = 2L, iter = 1000L, warmup = 500L,
      silent = 2, backend = "cmdstanr"
    )
  },
  key = point_sim$truth
)


# -- Likelihood and grain ----------------------------------------------

n_unit_line <- as.integer(nrow(dat_line) / n_band)
n_unit_point <- nlevels(interaction(dat_point$series, dat_point$site,
                                      drop = TRUE))

test_that("a single survey's log likelihood is its Poisson band sum", {
  # One survey thins the abundance into independent Poisson bands with
  # means mu * pi. The half-normal line probability is written out here
  # from pnorm(). A wrong trend, band or draw alignment moves the sum.
  ids <- 1:10
  ll <- log_lik(fit_line, draw_ids = ids)
  # The likelihood conditions on the fitted trend
  mu <- posterior_linpred(fit_line, draw_ids = ids, transform = TRUE,
                          incl_autocor = TRUE)
  sigma <- as.vector(posterior::as_draws_matrix(fit_line,
                                                variable = "sigma"))[ids]
  lo <- matrix(dat_line$dist_lo, length(ids), nrow(dat_line), byrow = TRUE)
  hi <- matrix(dat_line$dist_hi, length(ids), nrow(dat_line), byrow = TRUE)
  pi_hand <- sigma * sqrt(2 * pi) / 100 *
    (stats::pnorm(hi / sigma) - stats::pnorm(lo / sigma))
  y <- matrix(dat_line$y, length(ids), nrow(dat_line), byrow = TRUE)
  expect_equal(rowSums(ll),
               rowSums(stats::dpois(y, mu * pi_hand, log = TRUE)))
})


test_that("each surface answers on the grain it belongs to", {
  # The abundance and the likelihood belong to a unit. A band count, its
  # expectation and the visit's detection probability belong to a row.
  for (case in list(list(fit_line, dat_line, n_unit_line),
                    list(fit_point, dat_point, n_unit_point))) {
    fit <- case[[1L]]
    expect_identical(ncol(log_lik(fit, ndraws = 5L)), case[[3L]])
    expect_identical(nrow(predict(fit, type = "latent_state",
                                  ndraws = 5L)), case[[3L]])
    expect_identical(ncol(posterior_epred(fit, ndraws = 5L)),
                     nrow(case[[2L]]))
    expect_identical(nrow(predict(fit, type = "detection", ndraws = 5L)),
                     nrow(case[[2L]]))
  }
  # Without a trend the latent state never varies. A point's expected
  # richness is then its one species' P(N > 0) = 1 - exp(-lambda).
  ids <- 1:20
  points <- dat_point[!duplicated(dat_point$site), ]
  lambda <- exp(posterior_linpred(fit_point, newdata = points,
                                  draw_ids = ids))
  richness <- community(fit_point, draw_ids = ids)
  expect_equal(richness$richness, 1 - exp(-lambda), ignore_attr = TRUE)
  # Its plot runs along the abundance covariate, not the point keys
  expect_identical(richness$along, "env")
  # The series plot draws each point's total over its bands
  expect_equal(sort(plot(fit_point, type = "series")[[1L]]$data$y),
               sort(as.vector(tapply(dat_point$y, dat_point$site, sum))))
})


test_that("no unit is given fewer animals than a visit recorded", {
  # The conditional abundance draws start at the unit's largest visit
  # total, the support the likelihood sums over.
  N <- predict(fit_point, type = "latent_state", summary = FALSE,
               ndraws = 50L)
  visit_total <- tapply(dat_point$y,
                        list(dat_point$time, dat_point$visit), sum)
  expect_true(all(sweep(N, 2L, apply(visit_total, 1L, max), ">=")))
  # A visit's detection probability sums phi * pi over its bands and so
  # repeats on each band row
  det <- predict(fit_point, type = "detection", ndraws = 50L)[, "Estimate"]
  expect_true(all(tapply(det, list(dat_point$time, dat_point$visit),
                         stats::sd) == 0))
})


# -- Detection function ------------------------------------------------

test_that("a scalar sigma's curve is the half-normal of its draws", {
  ids <- 1:40
  df <- detection_function(fit_line, distance = c(0, 35, 80),
                           draw_ids = ids)
  sigma <- as.vector(posterior::as_draws_matrix(fit_line,
                                                variable = "sigma"))[ids]
  expect_equal(df$Q50, vapply(c(0, 35, 80), function(x) {
    stats::median(exp(-x^2 / (2 * sigma^2)))
  }, numeric(1L)))
  # The band bars sit on the curve's scale and fall with distance
  bars <- attr(df, "bands")
  expect_identical(bars$dist_lo, line_breaks[-(n_band + 1L)])
  expect_true(all(diff(bars$height) < 0))
  # A curve per row of newdata, labelled by its covariate
  dn <- detection_function(fit_point, newdata = data.frame(tod_c = c(-4, 4)),
                           ndraws = 40L)
  expect_identical(levels(dn$curve), c("tod_c = -4", "tod_c = 4"))
  # The far curve follows the sign of the true sigma slope
  far <- dn$Q50[dn$distance == max(dn$distance)]
  expect_identical(sign(diff(far)),
                   sign(point_sim$truth$detection_coefs[["tod_c"]]))
  expect_error(detection_function(fit_point, newdata = data.frame(x = 1)),
               "tod_c", fixed = TRUE)
})


# -- Checks and reporting ----------------------------------------------

test_that("the band frequency check compares counts by distance", {
  # Grouping by a band edge sums rows across units, one cell per band.
  # The check of the key is then the posterior predictive p-value of
  # the band totals.
  for (fit in list(fit_line, fit_point)) {
    p <- pp_check(fit, type = "fit_stat", group = "dist_lo", ndraws = 50L)
    expect_gt(p$bayes_p, 0.05)
  }
})


test_that("summary, methods and citations name the distance model", {
  out <- utils::capture.output(summary(fit_point))
  expect_true(any(grepl("distsamp", out, fixed = TRUE)))
  expect_true(any(grepl("^shape", trimws(out))))
  expect_true(any(grepl("^phi", trimws(out))))
  md <- methods_md(fit_point)
  expect_true(grepl("hazard-rate", md, fixed = TRUE))
  refs <- how_to_cite(fit_point)$citations
  expect_true(any(grepl("Chandler", refs, fixed = TRUE)))
  expect_false(any(grepl("Chandler", how_to_cite(fit_line)$citations,
                         fixed = TRUE)))
})


# -- Forecasts ---------------------------------------------------------

test_that("the abundance trend forecasts the held-out seasons", {
  # Each species carries its own AR(1) over seasons. The forecast
  # propagates it into seasons 11 and 12 and scores the held-out band
  # counts. The hindcast returns one arm per species.
  hc <- hindcast(fit_line, ndraws = 20L)
  expect_identical(names(hc$hindcasts), series_levels)
  fc <- forecast(fit_line, newdata = dat_line_test, ndraws = 200L)
  expect_identical(names(fc$forecasts), series_levels)
  # Each held-out band count has a forecast. The held-out total falls
  # inside the forecast's 95% interval, which a unit or band grain
  # error would push it out of.
  total <- rowSums(do.call(cbind, fc$forecasts))
  expect_identical(sum(vapply(fc$forecasts, ncol, 1L)),
                   nrow(dat_line_test))
  expect_true(sum(dat_line_test$y) >= stats::quantile(total, 0.025) &&
                sum(dat_line_test$y) <= stats::quantile(total, 0.975))
  expect_true(all(is.finite(score(fc, score = "crps")$all_series$score)))
})


# -- Effects -----------------------------------------------------------

test_that("effects of abundance and detection answer on their scales", {
  # `env` moves the abundance of a whole strip. `tod_c` moves the
  # probability of recording an individual in it.
  # marginaleffects names the latent state `latent_N`
  pr <- marginaleffects::predictions(
    fit_point, newdata = marginaleffects::datagrid(env = c(-1, 1)),
    type = "latent_N"
  )
  truth <- point_sim$truth
  # The abundance contrast and the detection slope take the true signs
  expect_identical(sign(diff(pr$estimate)),
                   sign(truth$state_coefs[["env"]]))
  det <- marginaleffects::avg_slopes(fit_point, variables = "tod_c",
                                     type = "detection")
  expect_identical(sign(det$estimate),
                   sign(truth$detection_coefs[["tod_c"]]))
  # Each scale's panels take the covariates of its own formula. A
  # constant detection function has none.
  expect_identical(names(conditional_effects(fit_point, type = "detection")),
                   "tod_c")
  expect_identical(names(conditional_effects(fit_point,
                                             type = "latent_state")), "env")
  expect_error(conditional_effects(fit_line, type = "detection"),
               "constant over the model's covariates")
  # Detection held at two times of day facets by them. Across `env` it
  # stays flat. Between the facets it moves with the true slope.
  held <- conditional_effects(fit_point, effects = "env", type = "detection",
                              conditions = list(tod_c = c(-1, 1)))$env$data
  by_tod <- tapply(held$estimate, held$tod_c, range)
  expect_equal(diff(by_tod[[1L]]), 0)
  expect_identical(sign(by_tod[[2L]][1L] - by_tod[[1L]][1L]),
                   sign(truth$detection_coefs[["tod_c"]]))
})


# -- Criticism and extractors ------------------------------------------

test_that("loo counts units and the tidiers match the draws", {
  for (case in list(list(fit_line, dat_line), list(fit_point, dat_point))) {
    expect_tidy_glance(case[[1L]], observed = nrow(case[[2L]]))
  }
  # A sigma formula replaces the scalar sigma with its coefficients
  expect_true(all(c("shape", "phi", "b_sigma_tod_c") %in%
                    variables(fit_point)))
  expect_false("sigma" %in% variables(fit_point))
  # A scalar sigma adds no detection source
  expect_identical(variance_partition(fit_line)$sources,
                   c("environment", "trend"))
})


test_that("the default priors are the priors the fit used", {
  gp <- get_prior(bf(y ~ env, sigma ~ tod_c), data = dat_point,
                  family = point_family)
  ps <- prior_summary(fit_point)
  key <- function(p) paste(p$class, p$coef, p$dpar, p$prior)
  expect_setequal(key(ps[ps$prior != "", ]), key(gp[gp$prior != "", ]))
})


test_that("update() reuses the program and starts far below the bands", {
  # A sigma of 0.5 m against bands out to 100 m puts each outer band's
  # probability below the smallest double. The band log probabilities
  # stay finite there and the chain samples from that start.
  up <- update(fit_line, iter = 200L, warmup = 100L, chains = 1L,
               init = list(list(sigma = 0.5)), silent = 2)
  expect_identical(stancode(up), stancode(fit_line))
  expect_identical(posterior::ndraws(up), 100L)
})
