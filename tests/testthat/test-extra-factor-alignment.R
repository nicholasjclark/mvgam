# The tests of test-factor-alignment.R that assemble a model or run for
# 0.2 s or more. CRAN skips this file. CI and local runs take it.
skip_on_cran()

test_that("every per-factor parameter of an AR factor model is relabelled", {
  # A parameter sized by the number of factors that `relabel_factors()`
  # does not move would keep the sampled labelling while its factor
  # moved. Each declaration of an AR factor program is either moved or
  # known to hold one value under every relabelling.
  set.seed(1)
  dat <- sim_mvgam(family = gaussian(), n_series = 4L,
                   n_timepoints = 20L)$data_train
  unmoved <- c("L_Omega_trend", "Sigma_trend",
               factor_indexed_pars$recomputed)
  declared <- function(trend_formula, ...) {
    code <- stancode(
      mvgam_formula(y ~ 1, trend_formula = trend_formula),
      data = dat, family = gaussian(), ...
    )
    lines <- grep("N_lv_trend\\]", strsplit(code, "\n")[[1]], value = TRUE)
    lines <- grep("^\\s*(vector|matrix|array|cholesky|cov_matrix)", lines,
                  value = TRUE)
    unique(sub("^.*\\]\\s+([A-Za-z0-9_]+).*$", "\\1", lines))
  }
  names_found <- unique(c(
    declared(~ AR(p = 2, n_lv = 2)),
    declared(~ AR(p = 1, ma = TRUE, n_lv = 2)),
    declared(~ AR(p = 1, n_lv = 2), loadings_prior = "mgp"),
    # Centred, the start innovations and the distances move with lv_trend
    declared(~ AR(p = 2, ma = TRUE, n_lv = 2, centred = TRUE))
  ))
  moved <- names_found %in% factor_indexed_pars$signed |
    grepl(factor_indexed_pars$unsigned, names_found)
  expect_identical(setdiff(names_found[!moved], unmoved), character(0))
})

test_that("mvgam() relabels the factors of draws stored as rstan stores them", {
  # rstan stores each chain as a named list with sampler attributes,
  # its saved warmup draws first. The model is assembled and its
  # sampler replaced by draws whose factors switch labels in every
  # draw. The warmup draws would order the factors differently.
  dat <- data.frame(time = rep(1:5, 6L),
                    series = factor(rep(paste0("s", 1:6), each = 5L)),
                    y = rnorm(30L))
  stored <- with_warmup_draws(switched_draws())
  chain <- structure(as.list(stored),
                     sampler_params = list(divergent__ = numeric(50L)))
  dims <- list(Z = c(6L, 3L), lv_trend = c(5L, 3L), ar1_trend = 3L,
               lp__ = integer(0L))
  rstan_fit <- methods::new(
    stanfit_class(), mode = 0L, model_pars = names(dims), par_dims = dims,
    sim = list(samples = list(chain), fnames_oi = names(chain),
               pars_oi = names(dims), dims_oi = dims,
               n_flatnames = length(chain), permutation = list(1:40),
               chains = 1L, iter = 50L, warmup = 10L, warmup2 = 10L,
               thin = 1L, n_save = 50L)
  )
  local_mocked_bindings(compile_model = function(...) NULL,
                        .fit_model_rstan = function(...) rstan_fit)
  fit <- mvgam(y ~ 1, trend_formula = ~ AR(p = 1, n_lv = 3), data = dat,
               family = gaussian(), backend = "rstan", chains = 1L,
               iter = 50L, warmup = 10L, silent = 2L)
  aligned <- draw_arrays(fit$fit@sim$samples[[1L]][11:50, ])
  expect_equal(apply(aligned$Z, c(2, 3), mean),
               cbind(c(2, 2, 2, 0, 0, 0), c(0, 0, 0, 1, 1, 0),
                     c(0, 0, 0, 0, 0, 0.5)), tolerance = 0.02)
})
