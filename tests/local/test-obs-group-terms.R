# Group-level terms beyond one ordinary grouping factor, under a latent
# trend.
#
# Three fits, each over two series with an AR(1) trend:
#
#   M  gaussian  y ~ x + (1 + x | mm(g1, g2, weights = cbind(w1, w2))),
#                trend_formula = ~ (1 | mm(g1, g2)) + AR(p = 1)
#   V  gaussian  bf(y1 ~ x + (1 + mmc(x1, x2) | mm(g1, g2))) +
#                bf(y2 ~ x)
#   G  gaussian  y ~ x + (1 + x | g1) + (1 | g2),
#                trend_formula = ~ (1 | g1) + AR(p = 1)
#
# A row of a multi-membership term sums its coefficient over each of its
# groups, each with its own weight and design. Dropping a membership or
# a weight stays finite and correctly shaped.
#
# G holds two groups. A formula keeping one renumbers it in the data
# while its draws keep their numbers. A new level takes the coefficients
# of fitted levels, which only real draws can compare.
#
# The reference for each predictor is brms's own, computed from the
# same draws.
#
# Run with:
#   TESTTHAT_MAX_FAILS=1000 Rscript -e "devtools::load_all('.');
#     testthat::test_file('tests/local/test-obs-group-terms.R')"

suppressMessages({
  devtools::load_all(".", quiet = TRUE)
  library(posterior)
  library(testthat)
})


set.seed(1502L)

series_levels <- c("south", "north")
n_time <- 50L
n <- 2L * n_time
latent <- matrix(0, n_time, 2L)
for (s in 1:2) {
  latent[1L, s] <- rnorm(1L, 0, 0.4)
  for (t in 2:n_time) {
    latent[t, s] <- 0.6 * latent[t - 1L, s] + rnorm(1L, 0, 0.3)
  }
}
trend <- as.numeric(latent)

levs <- paste0("m", 1:6)
dat <- data.frame(
  time = rep(seq_len(n_time), times = 2L),
  series = factor(rep(series_levels, each = n_time), levels = series_levels),
  g1 = factor(sample(levs, n, replace = TRUE), levels = levs),
  g2 = factor(sample(levs, n, replace = TRUE), levels = levs),
  x = rnorm(n),
  x1 = rnorm(n),
  x2 = rnorm(n),
  w1 = runif(n, 0.2, 1),
  w2 = runif(n, 0.2, 1)
)
share <- dat$w1 / (dat$w1 + dat$w2)
u <- rnorm(6L, 0, 0.6)
v <- rnorm(6L, 0, 0.3)
i1 <- as.integer(dat$g1)
i2 <- as.integer(dat$g2)
dat$y <- 0.5 + 0.4 * dat$x + share * (u[i1] + v[i1] * dat$x) +
  (1 - share) * (u[i2] + v[i2] * dat$x) + trend + rnorm(n, 0, 0.3)
dat$y1 <- 0.3 * dat$x + 0.5 * (u[i1] + u[i2]) +
  0.5 * (v[i1] * dat$x1 + v[i2] * dat$x2) + trend + rnorm(n, 0, 0.3)
dat$y2 <- 0.6 * dat$x + trend + rnorm(n, 0, 0.3)

models <- list(
  M = list(formula = y ~ x + (1 + x | mm(g1, g2, weights = cbind(w1, w2))),
           trend_formula = ~ (1 | mm(g1, g2)) + AR(p = 1),
           family = gaussian()),
  V = list(formula = bf(y1 ~ x + (1 + mmc(x1, x2) | mm(g1, g2))) +
             bf(y2 ~ x) + set_rescor(FALSE),
           trend_formula = ~ AR(p = 1), family = gaussian()),
  G = list(formula = y ~ x + (1 + x | g1) + (1 | g2),
           trend_formula = ~ (1 | g1) + AR(p = 1), family = gaussian())
)

build <- function(name, ...) {
  do.call(mvgam, c(models[[name]], list(data = dat, silent = 2, ...)))
}

prefits <- lapply(stats::setNames(nm = names(models)), build,
                  run_model = FALSE)

fits <- lapply(stats::setNames(nm = names(models)), function(name) {
  cached_fit(paste0("val_obs_group_", name, ".rds"), function() {
    build(name, chains = 2L, iter = 1000L, warmup = 500L,
          backend = "cmdstanr", seed = 1L)
  }, key = list(dat = dat, model = models[[name]]))
})

ids <- 1:50


test_that("each fit ran the program the package writes today", {
  # A cached fit from an older program would test that program
  for (name in names(fits)) {
    expect_identical(as.character(stancode(fits[[name]])),
                     as.character(stancode(prefits[[name]])))
  }
})


test_that("M's trend takes each cell's memberships in trend order", {
  # The trend's terms run over cells sorted by time, then by series
  expect_match(
    paste(as.character(stancode(prefits$M)), collapse = "\n"),
    "W_1_2_trend[n] * r_1_1_trend[J_1_2_trend[n]]", fixed = TRUE
  )
  sd <- standata(prefits$M)
  cells <- order(dat$time, dat$series)
  expect_identical(as.integer(sd$J_1_1_trend), i1[cells])
  expect_identical(as.integer(sd$J_1_2_trend), i2[cells])
})


test_that("every observation predictor is brms's own", {
  # A reversed frame puts each row's memberships through `newdata`
  for (fit in fits) {
    expect_lt(max(predictor_gap(fit, dat[n:1, ])), 1e-8)
  }
})


test_that("M's trend predictor is brms's own", {
  fit <- fits$M
  full <- subset_draws_rows(posterior::as_draws_matrix(fit$fit),
                            draw_ids = ids)
  mine <- extract_linpred_from_prep(prepare_linpred_data(
    side_draws(full, side_parameters(fit, "trend"), "trend"),
    fit$trend_model, newdata = fit$trend_model$data
  ))
  theirs <- brms::posterior_linpred(as_brms(fit, "trend"), draw_ids = ids,
                                    incl_autocor = FALSE)
  expect_lt(max(abs(unname(mine) - unname(theirs))), 1e-8)
})


test_that("the parts name each term and sum to the predictor", {
  parts <- get_linpred_parts(fits$M, dat, draw_ids = ids)
  expect_identical(names(parts$obs),
                   c("Intercept", "x",
                     "(1 + x | mm(g1, g2, weights = cbind(w1, w2)))"))
  expect_identical(names(parts$trend), "(1 | mm(g1, g2))")
  expect_parts_sum(fits$M, "state", dat)
  expect_forecast_parts_sum(fits$M, "state")
})


test_that("forecast_uncertainty() sets group terms apart and adds new levels", {
  # A level the fit never saw carries the spread among levels
  known <- future_rows(fits$G)
  new <- known
  new$g1 <- as.character(new$g1)
  new$g1[] <- "unseen"
  split <- function(rows, ...) {
    forecast_uncertainty(fits$G, newdata = rows, scale = "link",
                         n_replicates = 20L, n_boot = 2L, draw_ids = 1:200,
                         ...)
  }
  at_known <- split(known)
  at_new <- split(new, allow_new_levels = TRUE)
  groups <- at_known$sources$source[at_known$sources$kind == "random effects"]
  expect_setequal(groups, c("(1 + x | g1)", "(1 | g2)", "(1 | g1) (trend)"))
  of <- function(x) sum(x$sources$contribution[x$sources$kind == "random effects"])
  expect_gt(of(at_new), of(at_known))
})

test_that("scenarios differ by what their covariates change", {
  ids <- 1:50
  rows <- future_rows(fits$G)
  shifted <- rows
  shifted$x <- shifted$x + 1
  compare <- function(a, b, ...) {
    forecast_uncertainty(fits$G, newdata = list(a = a, b = b),
                         n_replicates = 3L, n_boot = 2L, draw_ids = ids, ...)
  }
  # A new level redraws unless the scenarios share their seed
  new <- rows
  new$g1 <- as.character(new$g1)
  new$g1[] <- "unseen"
  same <- compare(new, new, allow_new_levels = TRUE)
  expect_identical(max(abs(scenario_contrasts(same)$draws)), 0)
  # By hand: the state cancels, leaving the predictor's own difference
  x <- compare(rows, shifted)
  of <- function(frame) {
    extract_component_linpred(fits$G, frame, component = "obs",
                              draw_ids = ids)
  }
  by_hand <- of(shifted) - of(rows)
  north <- rows$series == "north"
  expect_equal(unname(x$scenarios$b$draws$north - x$scenarios$a$draws$north),
               unname(by_hand[, north]))
})


test_that("a continuous community counts the species above a threshold", {
  ids <- 1:6
  x <- community(fits$G, threshold = 0.5, latent = "zero", draw_ids = ids)
  lp <- posterior_linpred(fits$G, newdata = x$frame, draw_ids = ids)
  sigma <- as.vector(as_draws_matrix(fits$G)[ids, "sigma"])
  expect_equal(x$presence, pnorm(0.5, lp, sigma, lower.tail = FALSE))
  expect_error(community(fits$G, draw_ids = ids), "needs a 'threshold'")
})


test_that("re_formula refuses a term no formula holds", {
  for (rf in list(~ (1 | g3), ~ (1 + x | g2))) {
    expect_error(posterior_linpred(fits$G, newdata = dat[1:2, ],
                                   re_formula = rf, draw_ids = 1:2),
                 "outside the model")
  }
})


test_that("re_formula keeps the terms it names", {
  # Each kept term takes its own draws
  expect_lt(max(predictor_gap(fits$G, dat, re_formula = ~ (1 | g2))), 1e-8)
  expect_lt(max(predictor_gap(fits$G, dat, re_formula = ~ (1 + x | g1))),
            1e-8)
})


test_that("a term keeps each model's own grouping", {
  # The trend's term has no weights. Its data has no weight column.
  rf <- ~ (1 | mm(g1, g2, weights = cbind(w1, w2)))
  expect_lt(max(predictor_gap(fits$M, dat, re_formula = rf)), 1e-8)
  expect_equal(
    extract_component_linpred(fits$M, dat, component = "trend",
                              draw_ids = ids, re_formula = rf),
    extract_component_linpred(fits$M, dat, component = "trend",
                              draw_ids = ids)
  )
})


test_that("a forecast takes a new level in both formulas", {
  # `g1` enters the observation and the trend formulas. Each predictor
  # needs the argument.
  future <- dat[dat$time == n_time, ]
  future$time <- n_time + 1L
  future$g1 <- "unseen"
  expect_error(forecast(fits$G, newdata = future, ndraws = 5L), "unseen")
  expect_no_error(forecast(fits$G, newdata = future, ndraws = 5L,
                           allow_new_levels = TRUE))
})


test_that("a new level takes its coefficients from one fitted level", {
  new <- dat[1:2, ]
  new$g1 <- "unseen"
  args <- list(fits$G, newdata = new, draw_ids = ids, component = "obs",
               allow_new_levels = TRUE, sample_new_levels = "old_levels")
  part <- do.call(extract_component_parts, args)[["(1 + x | g1)"]]
  draws <- as_plain_matrix(subset_draws_rows(
    posterior::as_draws_matrix(fits$G$fit), draw_ids = ids
  ))
  term <- function(level, row) {
    draws[, paste0("r_1_1[", level, "]")] +
      draws[, paste0("r_1_2[", level, "]")] * new$x[row]
  }
  gaps <- vapply(1:6, function(level) {
    max(abs(part[, 2L] - term(level, 2L)))
  }, numeric(1L))
  expect_lt(min(gaps), 1e-8)
  expect_equal(unname(part[, 1L]),
               unname(term(which.min(gaps), 1L)))
})


test_that("coef adds each level's deviation to the population effect", {
  fit <- fits$G
  cf <- coef(fit, summary = FALSE)
  dm <- posterior::as_draws_matrix(fit)
  lev <- dimnames(cf$g1)[[2L]]
  # By hand: `(1 + x | g1)` gives each level of g1 its own slope
  expect_equal(unname(cf$g1[, , "x"]),
               unname(vapply(lev, function(l) {
                 as.numeric(dm[, "b_x"]) +
                   as.numeric(dm[, paste0("r_g1[", l, ",x]")])
               }, numeric(nrow(dm)))))
  # `(1 | g2)` leaves every level of g2 the population slope
  expect_equal(unname(cf$g2[, 1L, "x"]), as.numeric(dm[, "b_x"]))
  # Each response keeps its own prefix. `y2` takes no group term, which
  # leaves its population effect.
  mv <- coef(fits$V, summary = FALSE)$mmg1g2
  dv <- posterior::as_draws_matrix(fits$V)
  expect_equal(unname(mv[, "m2", "y1_Intercept"]),
               as.numeric(dv[, "b_y1_Intercept"]) +
                 as.numeric(dv[, "r_mmg1g2__y1[m2,Intercept]"]))
  expect_equal(unname(mv[, "m2", "y2_x"]), as.numeric(dv[, "b_y2_x"]))
  # The trend formula's `(1 | g1)`, reached with `trend_effects`. Its
  # formula has no population intercept, which leaves each level its
  # deviation alone
  ct <- coef(fit, summary = FALSE, trend_effects = TRUE)$g1
  expect_equal(unname(ct[, , "Intercept_trend"]),
               unname(vapply(lev, function(l) {
                 as.numeric(dm[, paste0("r_g1_trend[", l, ",Intercept]")])
               }, numeric(nrow(dm)))))
  expect_equal(
    unname(VarCorr(fit, summary = FALSE, trend_effects = TRUE)$g1$sd[, 1]),
    as.numeric(dm[, "sd_g1__Intercept_trend"])
  )
})


test_that("species_effects averages a random slope over each series' rows", {
  fit <- fits$G
  se <- species_effects(fit, variables = "x", draw_ids = ids)
  dm <- posterior::as_draws_matrix(fit)[ids, ]
  # By hand: `(1 + x | g1)` adds each row's group slope to `b_x`
  by_hand <- vapply(levels(dat$series), function(s) {
    g <- dat$g1[dat$series == s]
    as.numeric(dm[, "b_x"]) +
      rowMeans(unclass(dm[, paste0("r_g1[", g, ",x]"), drop = FALSE]))
  }, numeric(length(ids)))
  expect_equal(unname(se$draws$species[, , "x"]), unname(by_hand),
               tolerance = 1e-8)
  expect_error(species_effects(fit), "Covariates: 'x'")
  expect_error(species_effects(fit, variables = "g1"),
               "'g1' groups a random effect")
})

cat("\nDone.\n")
