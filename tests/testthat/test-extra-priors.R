# The tests of test-priors.R that assemble a model or run for
# 0.2 s or more. CRAN skips this file. CI and local runs take it.
skip_on_cran()

# Every observation prior brms offers for `brms_formula` has a row of
# the same class, coefficient, group, response and dpar in `priors`
expect_obs_priors_match <- function(priors, brms_formula, data, family = NULL,
                                    label = "") {
  brms_priors <- if (is.null(family)) {
    brms::get_prior(brms_formula, data = data)
  } else {
    brms::get_prior(brms_formula, data = data, family = family)
  }
  obs <- priors[!grepl("_trend$", priors$class), , drop = FALSE]
  keys <- c("class", "coef", "group", "resp", "dpar")
  key_of <- function(t) {
    do.call(paste, c(as.data.frame(t)[keys], sep = "|"))
  }
  wanted <- brms_priors[nzchar(brms_priors$class), , drop = FALSE]
  expect_identical(setdiff(key_of(wanted), key_of(obs)), character(0),
                   label = paste("observation priors", label))
}

test_that("all trend types generate correct prior structures", {
  test_data <- create_test_data()

  trend_specs <- list(
    RW = list(formula = ~ RW(), expected = c("sigma_trend")),
    # A contiguous AR(p >= 2) samples partial autocorrelations and
    # derives the coefficients from them. A derived quantity takes
    # no prior, which makes the partial autocorrelation the class
    # a prior can name.
    AR = list(formula = ~ AR(p = 2),
              expected = c("ar1_pacf_trend", "ar2_pacf_trend",
                           "sigma_trend")),
    VAR = list(formula = ~ VAR(p = 1),
               expected = c("A.*_trend", "sigma_trend")),
    ZMVN = list(formula = ~ ZMVN(), expected = c("sigma_trend")),
    # No `sigma_trend`: the piecewise path is a deterministic
    # function of its changepoints, so there is no innovation.
    # A linear PW takes its level from the observation formula. The
    # `m_trend` offset belongs to logistic growth.
    PW = list(formula = ~ PW(),
              expected = c("k_trend", "delta_trend")),
    CAR = list(formula = ~ CAR(), expected = c("ar1_trend", "sigma_trend"))
  )

  for (trend_name in names(trend_specs)) {
    spec <- trend_specs[[trend_name]]
    mf <- mvgam_formula(y ~ x, trend_formula = spec$formula)
    priors <- get_prior(mf, data = test_data, family = gaussian())
    trend_classes <- priors$class[grepl("_trend$", priors$class)]
    for (expected_param in spec$expected) {
      expect_true(any(grepl(expected_param, trend_classes)),
                  label = paste(trend_name, expected_param))
    }
    # A trend without an innovation must not advertise a scale.
    trend_model <- mvgam:::parse_trend_formula(spec$formula)$trend_model
    expect_equal(
      "sigma_trend" %in% trend_classes,
      mvgam:::samples_innovation_scale(trend_model)
    )
  }

  # The trend side of a formula offers every class brms offers for the
  # same predictors, with the same bounds
  equivalence_tests <- list(
    smooth_RW = list(
      mvgam_trend = ~ s(x) + RW(),
      brms_equivalent = y ~ s(x)
    ),
    smooth_AR = list(
      mvgam_trend = ~ s(x) + AR(p = 1),
      brms_equivalent = y ~ s(x)
    ),
    random_VAR = list(
      mvgam_trend = ~ x + (1 | lv_axis()) + VAR(p = 1),
      brms_equivalent = y ~ x + (1|series)
    ),
    interaction_CAR = list(
      mvgam_trend = ~ x1 * x2 + CAR(),
      brms_equivalent = y ~ x1 * x2
    ),
    mixed_ZMVN = list(
      mvgam_trend = ~ (1 | lv_axis()) + s(x) + x1 * x2 + ZMVN(),
      brms_equivalent = y ~ (1|series) + s(x) + x1 * x2
    ),
    tensor_PW = list(
      mvgam_trend = ~ t2(x1, x2) + PW(),
      brms_equivalent = y ~ t2(x1, x2)
    )
  )

  for (test_name in names(equivalence_tests)) {
    test_spec <- equivalence_tests[[test_name]]
    mf_complex_trend <- mvgam_formula(
      y ~ 1, trend_formula = test_spec$mvgam_trend
    )
    mvgam_priors <- get_prior(
      mf_complex_trend, data = test_data, family = gaussian()
    )

    brms_priors <- brms::get_prior(
      test_spec$brms_equivalent, data = test_data, family = gaussian()
    )
    # The table names the trend's axis 'lv_axis()', which brms labels
    # with the series column.
    mvgam_trend_priors <- mvgam:::translate_lv_axis_labels(
      mvgam_priors[grepl("_trend$", mvgam_priors$class), , drop = FALSE],
      "series", to = "brms"
    )

    # Trend formulas carry no intercept. brms's `sigma` maps onto the
    # innovation scale, which a trend without innovations lacks.
    trend_model <-
      mvgam:::parse_trend_formula(test_spec$mvgam_trend)$trend_model
    unmapped <- c("", "Intercept")
    if (!mvgam:::samples_innovation_scale(trend_model)) {
      unmapped <- c(unmapped, "sigma")
    }

    for (i in which(!brms_priors$class %in% unmapped)) {
      brms_row <- brms_priors[i, ]
      trend_class <- paste0(brms_row$class, "_trend")
      match_row <- mvgam_trend_priors[
        mvgam_trend_priors$class == trend_class &
          mvgam_trend_priors$coef == brms_row$coef &
          mvgam_trend_priors$group == brms_row$group, , drop = FALSE]
      label <- paste(trend_class, brms_row$coef, "in", test_name)
      expect_equal(nrow(match_row), 1L, label = label)
      expect_equal(match_row$lb[1], brms_row$lb, label = label)
      expect_equal(match_row$ub[1], brms_row$ub, label = label)
    }
  }

  # A trend formula dropping its intercept offers no Intercept_trend
  no_intercept_specs <- list(
    RW_no_int = list(formula = ~ -1 + RW(), expected = c("sigma_trend")),
    AR_no_int = list(
      formula = ~ x - 1 + AR(p = 1),
      expected = c("b_trend", "ar1_trend", "sigma_trend")
    ),
    # `~ -1` defaults to ZMVN
    ZMVN_simple = list(formula = ~ -1, expected = c("sigma_trend"))
  )

  for (test_name in names(no_intercept_specs)) {
    spec <- no_intercept_specs[[test_name]]
    mf_no_int <- mvgam_formula(y ~ x, trend_formula = spec$formula)
    priors_no_int <- get_prior(mf_no_int, data = test_data,
                               family = gaussian())
    trend_classes <- priors_no_int$class
    expect_false("Intercept_trend" %in% trend_classes)
    for (expected_param in spec$expected) {
      expect_true(any(grepl(expected_param, trend_classes)))
    }
  }
})

test_that("multivariate models handle priors correctly", {
  test_data <- create_test_data(n = 20, n_series = 2)


  # Factor model (n_lv < n_series) - requires multivariate data
  # Ensure n_series > n_lv
  test_data_mv <- create_test_data(n = 20, n_series = 3)
  mf_factor <- mvgam_formula(
    y ~ x,
    trend_formula = ~ AR(p = 1, n_lv = 2)  # n_lv < n_series
  )
  priors_factor <- get_prior(
    mf_factor, data = test_data_mv, family = gaussian()
  )

  # A factor model prices its loadings, so `Z` earns a prior row of its
  # own alongside the suffixed trend parameters.
  expect_true("Z" %in% priors_factor$class)

  # Edge case: Factor models with complex predictors
  edge_cases <- list(
    factor_smooth = list(
      formula = y ~ s(x),
      trend = ~ AR(p = 1, n_lv = 1)
    ),
    factor_random = list(
      formula = y ~ x + (1|series),
      trend = ~ ZMVN(n_lv = 1)
    ),
    multivar_correlation = list(
      formula = y ~ x,
      trend = ~ VAR(p = 1)
    )
  )

  for (case_name in names(edge_cases)) {
    case_spec <- edge_cases[[case_name]]

    mf_edge <- mvgam_formula(case_spec$formula, trend_formula = case_spec$trend)
    expect_obs_priors_match(
      get_prior(mf_edge, data = test_data, family = gaussian()),
      case_spec$formula, test_data, gaussian(), case_name
    )
  }
})

# get_prior.mvgam_formula tests
# ------------------------------
test_that("get_prior.mvgam_formula works with all formula types", {
  test_data <- create_test_data()
  # Without a trend there are no trend classes
  priors_obs <- get_prior(mvgam_formula(y ~ x), data = test_data,
                          family = gaussian())
  expect_false(any(grepl("_trend$", priors_obs$class)))

})

test_that("a trend_formula routes to the mvgam methods", {
  test_data <- create_test_data()
  tf <- ~ AR(p = 1)

  # The bare spelling gives what the wrapped one gives
  bare <- get_prior(y ~ x, trend_formula = tf, data = test_data)
  wrapped <- get_prior(
    mvgam_formula(y ~ x, trend_formula = tf), data = test_data
  )
  expect_equal(as.data.frame(bare), as.data.frame(wrapped))
  expect_true(any(grepl("_trend$", bare$class)))

  # Stan code and Stan data carry the trend as well
  expect_identical(
    stancode(y ~ x, trend_formula = tf, data = test_data),
    stancode(mvgam_formula(y ~ x, trend_formula = tf), data = test_data)
  )
  expect_identical(
    standata(y ~ x, trend_formula = tf, data = test_data),
    standata(mvgam_formula(y ~ x, trend_formula = tf), data = test_data)
  )
  # A family mvgam builds takes the route without a trend. brms alone
  # would write a program missing its density and priors.
  count_data <- transform(test_data, y = rpois(nrow(test_data), 3))
  expect_identical(
    stancode(y ~ x, data = count_data, family = tweedie()),
    stancode(mvgam_formula(y ~ x), data = count_data, family = tweedie())
  )
  expect_identical(
    default_prior(y ~ x, data = count_data, family = beta_nb()),
    get_prior(mvgam_formula(y ~ x), data = count_data, family = beta_nb())
  )

  # A brmsformula takes the same route
  bf_bare <- get_prior(brms::bf(y ~ x), trend_formula = tf,
                       data = test_data)
  expect_true(any(grepl("_trend$", bf_bare$class)))

  # A call supplying no trend_formula still matches brms exactly
  expect_equal(
    as.data.frame(get_prior(y ~ x, data = test_data)),
    as.data.frame(brms::get_prior(y ~ x, data = test_data))
  )
  expect_equal(
    as.character(stancode(y ~ x, data = test_data)),
    as.character(brms::make_stancode(y ~ x, data = test_data))
  )
})

test_that("distributional models work correctly with trends", {
  test_data <- create_test_data(n = 30)
  bf_sigma <- brms::bf(y ~ x, sigma ~ x1, family = gaussian())
  priors_distrib <- get_prior(
    mvgam_formula(bf_sigma, trend_formula = ~ AR(p = 1)), data = test_data
  )
  expect_obs_priors_match(priors_distrib, bf_sigma, test_data,
                          label = "sigma ~ x1")

})

test_that("multivariate responses with mvbind work correctly", {
  mv_data <- data.frame(
    count = rpois(40, 5),
    biomass = rnorm(40, 10, 2),
    x = rnorm(40),
    time = rep(1:20, 2),
    series = factor(rep(c("A", "B"), each = 20))
  )
  mv_formula <- brms::bf(count ~ x, family = poisson()) +
                brms::bf(biomass ~ x, family = gaussian())
  priors_mvbind <- get_prior(
    mvgam_formula(mv_formula, trend_formula = ~ VAR(p = 1)), data = mv_data
  )
  expect_obs_priors_match(priors_mvbind, mv_formula, mv_data,
                          label = "mvbind")
})

test_that("non-Gaussian families work with trends", {
  test_data <- create_test_data()
  test_data$count <- rpois(nrow(test_data), 5)
  test_data$binary <- rbinom(nrow(test_data), 1, 0.3)
  family_tests <- list(
    poisson = list(formula = count ~ x, family = poisson()),
    binomial = list(formula = binary ~ x, family = binomial()),
    gamma = list(formula = y ~ x, family = Gamma(link = "log")),
    exponential = list(formula = y ~ x, family = exponential()),
    beta = list(formula = I((y + 10) / 20) ~ x, family = Beta())
  )
  for (family_name in names(family_tests)) {
    family_spec <- family_tests[[family_name]]
    priors_family <- get_prior(
      mvgam_formula(family_spec$formula, trend_formula = ~ AR(p = 1)),
      data = test_data, family = family_spec$family
    )
    expect_true("ar1_trend" %in% priors_family$class, label = family_name)
    expect_obs_priors_match(priors_family, family_spec$formula, test_data,
                            family_spec$family, family_name)
  }
})

grouped_prior_test_data <- function() {
  set.seed(1)
  d <- expand.grid(time = 1:60, series = factor(paste0("s", 1:4)))
  d$grp <- factor(rep(c("a", "a", "b", "b"), each = 60))
  d$y <- rpois(nrow(d), 5)
  d
}

prior_code <- function(mf, fam, pr = NULL, data = prior_test_data()) {
  paste(unlist(stancode(mf, data = data, family = fam, prior = pr,
                        backend = "cmdstanr",
                        validate = FALSE)), collapse = "\n")
}

test_that(
  "get_prior() reports a family written inside bf() as the fit uses it", {
  # A family inside `bf()` was left to brms, which reported its own
  # fallbacks while the fit sampled under mvgam's defaults, and on a
  # multivariate formula every response naming no family was reported
  # as gaussian whatever `family` said.
  d <- prior_test_data()
  d$pos <- rgamma(nrow(d), 2, 1)
  embedded <- get_prior(mvgam_formula(bf(y ~ 1, family = beta_nb())),
                        data = d)
  beside <- get_prior(mvgam_formula(y ~ 1), data = d, family = beta_nb())
  expect_identical(embedded$prior[embedded$class == "shape"],
                   beside$prior[beside$class == "shape"])
  expect_identical(embedded$prior[embedded$class == "shape"],
                   "gamma(2, 0.5)")
  expect_true("mtail" %in% embedded$class)
  mv <- get_prior(
    mvgam_formula(bf(y ~ 1, family = beta_nb()) + bf(pos ~ 1) +
                    set_rescor(FALSE)),
    data = d, family = Gamma(link = "log")
  )
  shape <- mv[mv$class == "shape", ]
  expect_identical(shape$prior[shape$resp == "y"], "gamma(2, 0.5)")
  # `pos` names no family and takes the gamma given beside the
  # formula, whose shape brms defaults.
  expect_identical(shape$prior[shape$resp == "pos"], "gamma(0.01, 0.01)")
  expect_false(any(mv$class == "sigma"))
})

test_that("beta_nb() default priors can be overridden", {
  mf <- mvgam_formula(y ~ 1)
  sc_default <- prior_code(mf, beta_nb())
  expect_true(grepl("gamma_lpdf(shape | 2, 0.5)", sc_default, fixed = TRUE))
  expect_true(grepl("gamma_lpdf(mtail | 2, 0.25)", sc_default, fixed = TRUE))

  sc_shape <- prior_code(mf, beta_nb(),
                         brms::prior("gamma(3, 1)", class = "shape"))
  expect_true(grepl("gamma_lpdf(shape | 3, 1)", sc_shape, fixed = TRUE))
  expect_false(grepl("gamma_lpdf(shape | 2, 0.5)", sc_shape, fixed = TRUE))
  # the parameter the user left alone keeps its default
  expect_true(grepl("gamma_lpdf(mtail | 2, 0.25)", sc_shape, fixed = TRUE))

  sc_both <- prior_code(mf, beta_nb(),
                        c(brms::prior("gamma(3, 1)", class = "shape"),
                          brms::prior("gamma(5, 2)", class = "mtail")))
  expect_true(grepl("gamma_lpdf(shape | 3, 1)", sc_both, fixed = TRUE))
  expect_true(grepl("gamma_lpdf(mtail | 5, 2)", sc_both, fixed = TRUE))
})

test_that("com_binomial() default prior can be overridden", {
  set.seed(4)
  dat <- data.frame(
    y = rbinom(40, 10, 0.5), trials = 10L, time = 1:40,
    series = factor(rep("series1", 40))
  )
  sc <- prior_code(mvgam_formula(y | trials(trials) ~ 1), com_binomial(),
                   brms::prior("normal(2, 1)", class = "nu"), data = dat)
  expect_true(grepl("normal_lpdf(nu | 2, 1)", sc, fixed = TRUE))
  expect_false(grepl("normal_lpdf(nu | 1, 1)", sc, fixed = TRUE))

  # get_prior() must advertise the prior the model samples under.
  # brms's own fallback for `nu` is the Student-t degrees of
  # freedom `gamma(2, 0.1)`, which has positive support only and
  # would misreport a parameter declared with `lb = -5`.
  tab <- get_prior(mvgam_formula(y | trials(trials) ~ 1), data = dat,
                   family = com_binomial())
  expect_identical(tab$prior[tab$class == "nu"], "normal(1, 1)")
})

test_that("nu_trend default prior can be overridden", {
  mf <- mvgam_formula(y ~ 1, trend_formula = ~ AR(p = 1, df = NA))
  sc_default <- prior_code(mf, poisson())
  expect_true(grepl(stan_prior_line("nu_trend", "gamma(4, 0.3)"),
                      sc_default, fixed = TRUE))

  sc_user <- prior_code(mf, poisson(),
                        brms::prior("gamma(2, 0.1)", class = "nu_trend"))
  expect_true(grepl(stan_prior_line("nu_trend", "gamma(2, 0.1)"),
                      sc_user, fixed = TRUE))
  expect_false(grepl("gamma(4, 0.3)", sc_user, fixed = TRUE))
})

test_that("nu_trend is discoverable through get_prior()", {
  # Being able to override a prior is not much use if the class name
  # only appears in a help page. It must be listed alongside
  # sigma_trend and the autoregressive coefficients.
  d <- prior_test_data()
  p_est <- get_prior(
    mvgam_formula(y ~ 1, trend_formula = ~ AR(p = 1, df = NA)),
    data = d, family = poisson()
  )
  row <- p_est[p_est$class == "nu_trend", ]
  expect_identical(row$prior, "gamma(4, 0.3)")
  # the bound is required, not conventional: below 2 the innovations
  # have no finite variance
  expect_identical(row$lb, "2")
  for (tf in list(~ RW(df = NA), ~ ZMVN(df = NA))) {
    p <- get_prior(mvgam_formula(y ~ 1, trend_formula = tf),
                   data = d, family = poisson())
    expect_true("nu_trend" %in% p$class)
  }
})

# The trend a model is written with decides which parameters it
# samples, so a prior that goes missing goes missing for one trend
# type alone. Checking a single AR fit is what let `delta_trend` and
# the four VARMA hyperpriors sit blank in the reported table while the
# Stan sampled them under real priors. The parsing is the package's
# own `mvgam_stancode_prior_rows()`, the same reader the fitted object
# uses.
trend_formulas_by_type <- list(
  AR = list(obs = y ~ 1, trend = ~ AR(p = 1, cor = TRUE)),
  RW = list(obs = y ~ 1, trend = ~ RW()),
  VAR = list(obs = y ~ 1, trend = ~ VAR(p = 1, cor = TRUE)),
  VARMA = list(obs = y ~ 1, trend = ~ VAR(p = 1, ma = TRUE, cor = TRUE)),
  ZMVN = list(obs = y ~ 1, trend = ~ ZMVN()),
  CAR = list(obs = y ~ 1, trend = ~ CAR()),
  # PW's own offset competes with an observation intercept, which
  # warns; the no-intercept form is the identified one.
  PW = list(obs = y ~ -1, trend = ~ PW()),
  factor = list(obs = y ~ 1, trend = ~ AR(p = 1, n_lv = 2)),
  hierarchical = list(obs = y ~ 1,
                      trend = ~ AR(p = 1, gr = grp, cor = TRUE))
)

# A sampled prior missing from the reported table, as "type class"
unreported_trend_priors <- function(types) {
  missing <- character(0)
  for (type in types) {
    spec <- trend_formulas_by_type[[type]]
    dat <- if (type == "hierarchical") {
      grouped_prior_test_data()
    } else {
      prior_test_data()
    }
    mf <- mvgam_formula(spec$obs, trend_formula = spec$trend)
    tab <- as.data.frame(get_prior(mf, data = dat, family = poisson()))
    sampled <- mvgam:::mvgam_stancode_prior_rows(
      prior_code(mf, poisson(), data = dat)
    )
    expect_gt(length(sampled), 0L)
    for (row in sampled) {
      if (!row$prior %in% tab$prior[tab$class == row$class]) {
        missing <- c(missing, paste(type, row$class))
      }
    }
  }
  missing
}

test_that("the trend priors reported are the ones sampled", {
  # VARMA and PW lost priors from the table before. The factor and
  # hierarchical shapes add loadings and group-correlation priors.
  expect_identical(
    unreported_trend_priors(c("VARMA", "PW", "factor", "hierarchical")),
    character(0)
  )
})

test_that("every other trend reports the priors it samples", {
  expect_identical(
    unreported_trend_priors(c("AR", "RW", "VAR", "ZMVN", "CAR")),
    character(0)
  )
})

test_that("trend scale priors take the response's spread, as brms does", {
  dat <- prior_test_data()
  sigma_prior <- function(d, fam) {
    tab <- as.data.frame(get_prior(mvgam_formula(y ~ 1, ~ RW()), data = d,
                                   family = fam))
    tab$prior[tab$class == "sigma_trend"]
  }
  # A Gaussian response in its own units
  dat$y <- 100 + 40 * sin(seq_len(nrow(dat)))
  s <- round(stats::mad(dat$y), 1) / 2.5
  expect_identical(sigma_prior(dat, gaussian()),
                   paste0("inv_gamma(3, ", signif(1.07 * s, 4), ")"))
  # Counts on the log link spread by less than one
  dat$y <- rpois(nrow(dat), 5)
  expect_identical(sigma_prior(dat, poisson()), "inv_gamma(3, 1.07)")

  # A missing response is dropped. As in brms, a log link takes 0.1
  # for a zero and spread 0 from a negative value. A simplex share and
  # a binary detection also take 0: the link scale does not measure
  # them.
  expect_identical(link_scale_spread(c(0, 1, 4, NA), poisson()),
                   round(stats::mad(log(c(0.1, 1, 4))), 1))
  expect_identical(link_scale_spread(c(-1, 2, 3), Gamma(link = "log")), 0)
  expect_identical(link_scale_spread(c(0.2, 0.5, 0.3), diri()), 0)
  expect_identical(
    link_scale_spread(c(0, 1, 1, 0), nmix(type = "royle_nichols")), 0
  )
})

test_that("LLT and PW growth priors scale with the number of time points", {
  # 60 time points. A factor model measures the slope in units of its
  # level's spread, sqrt(60).
  dat <- prior_test_data()
  resolved <- function(trend) {
    tab <- as.data.frame(get_prior(mvgam_formula(y ~ 1, trend), data = dat,
                                   family = poisson()))
    stats::setNames(tab$prior, tab$class)
  }
  # Each shock scale takes gamma(2, .) at the median given
  shock <- function(median) {
    paste0("gamma(2, ", signif(stats::qgamma(0.5, 2) / signif(median, 4),
                               4), ")")
  }
  # Level shocks over 59 steps. The slope shocks at times 2 to 59 reach
  # time 60 with weights 58 to 1. The initial slope reaches it with
  # weight 59.
  plain <- resolved(~ LLT())
  expect_identical(plain[["sigma_trend"]], shock(1 / sqrt(59)))
  expect_identical(plain[["sigma_slope_trend"]],
                   shock(1 / sqrt(sum((1:58)^2))))
  expect_identical(plain[["init_slope_trend"]],
                   paste0("normal(0, ", signif(2 / 59, 4), ")"))
  # A damped slope reaches with geometric weights at phi = 0.913
  factor <- resolved(~ LLT(n_lv = 2, damped = TRUE))
  reach <- function(m) (1 - 0.913^m) / (1 - 0.913)
  expect_identical(factor[["sigma_slope_trend"]],
                   shock(sqrt(60 / sum(reach(1:58)^2))))
  expect_identical(factor[["init_slope_trend"]],
                   paste0("normal(0, ", signif(2 * sqrt(60) / reach(59), 4),
                          ")"))
  expect_identical(factor[["ar1_slope_trend"]], "beta(18, 2)")

  # Two harmonics drift over 59 steps by a median of a quarter unit.
  # Their starting pairs give the pattern a root mean square of one unit.
  seasonal <- resolved(~ LLT(season = 12, harmonics = 2))
  expect_identical(seasonal[["sigma_season_trend"]],
                   shock(0.25 / sqrt(2 * 59)))
  expect_identical(seasonal[["init_season_trend"]],
                   paste0("normal(0, ", signif(1 / sqrt(2), 4), ")"))

  # PW's base rate takes the LLT initial slope's scale, and its
  # changepoint scale is the user's own, per step
  pw <- resolved(~ PW(changepoint_scale = 0.4))
  expect_identical(pw[["k_trend"]], plain[["init_slope_trend"]])
  expect_identical(pw[["delta_trend"]],
                   paste0("double_exponential(0, ", signif(0.4 / 60, 4), ")"))
})

test_that("a user prior reaches the parameters that reported nothing", {
  # Each of these was resolved from a literal at the emission site, so
  # the user's own value never entered the Stan.
  mf <- mvgam_formula(y ~ 1,
                      trend_formula = ~ VAR(p = 1, ma = TRUE, cor = TRUE))
  user <- brms::prior_string("normal(0, 3)", class = "Amu_trend") +
    brms::prior_string("gamma(5, 2)", class = "Domega_trend")
  code <- prior_code(mf, poisson(), pr = user)
  expect_true(grepl(stan_prior_line("Amu_trend[k]", "normal(0, 3)"),
                      code, fixed = TRUE))
  expect_true(grepl(stan_prior_line("Domega_trend[k]", "gamma(5, 2)"),
                      code, fixed = TRUE))

  pw <- mvgam_formula(y ~ -1, trend_formula = ~ PW())
  pw_user <- brms::prior_string("double_exponential(0, 1)",
                                class = "delta_trend")
  expect_true(grepl(
    stan_prior_line("to_vector(delta_trend)", "double_exponential(0, 1)"),
    prior_code(pw, poisson(), pr = pw_user), fixed = TRUE
  ))

  # A constant is assigned in transformed parameters. The parameter
  # leaves the parameters block and takes no sampling statement.
  fixed <- strsplit(prior_code(
    mvgam_formula(y ~ 1, trend_formula = ~ ZMVN()), poisson(),
    pr = prior(constant(1), class = sigma_trend)
  ), "\n", fixed = TRUE)[[1L]]
  body <- function(block) mvgam:::stan_block_body(fixed, block)
  expect_identical(
    grep("sigma_trend", c(body("parameters"), body("model")), value = TRUE),
    character(0)
  )
  expect_identical(
    trimws(body("transformed parameters")[1:2]),
    c("vector<lower=0>[N_lv_trend] sigma_trend;",
      "sigma_trend = rep_vector(1, N_lv_trend);")
  )
})

test_that("a user prior on the trend correlation reaches the model", {
  # Emitted as a literal, this one ignored the user entirely.
  mf <- mvgam_formula(y ~ 1, trend_formula = ~ AR(p = 1, cor = TRUE))
  user <- brms::prior_string("lkj_corr_cholesky(9)", class = "L_Omega_trend")
  expect_true(grepl(stan_prior_line("L_Omega_trend",
                                      "lkj_corr_cholesky(9)"),
                     prior_code(mf, poisson(), pr = user), fixed = TRUE))
})

test_that("a reported innovation scale is one the model samples", {
  # Two things remove `sigma_trend`. The table reports each.
  # `PW()` never had one: its path is a function of the
  # changepoints. Sampled loadings absorb the factors' scale, which
  # fixes it at 1. Multiplicative gamma process shrinkage scales the
  # sampled loadings. A loading fixed by `trend_map` pins that
  # scale and the model samples it again. Offering the row where the
  # model fixes the scale invites a prior the fit cannot take.
  dat <- data.frame(
    y = rpois(40, 5), time = rep(1:20, 2),
    series = factor(rep(c("a", "b"), each = 20))
  )
  cases <- list(
    list(tf = ~ PW(), args = list(), sampled = FALSE),
    list(tf = ~ RW(), args = list(), sampled = TRUE),
    list(tf = ~ AR(p = 1), args = list(), sampled = TRUE),
    list(tf = ~ ZMVN(n_lv = 2), args = list(), sampled = FALSE),
    list(tf = ~ ZMVN(n_lv = 1, trend_map = matrix(c(1, NA), 2, 1)),
         args = list(), sampled = TRUE),
    list(tf = ~ ZMVN(n_lv = 2),
         args = list(loadings_prior = list(column_shrinkage = "mgp")),
         sampled = FALSE)
  )
  for (case in cases) {
    mf <- mvgam_formula(y ~ -1, case$tf)
    common <- list(mf, data = dat, family = poisson())
    tab <- do.call(get_prior, c(common, case$args))
    sc <- do.call(stancode, c(common, case$args))
    expect_equal("sigma_trend" %in% tab$class, case$sampled)
    # Sampled in either spelling: a normalised program writes the
    # density call in place of a tilde.
    sampled <- grepl("sigma_trend ~", sc) ||
      grepl("_lpdf(sigma_trend", sc, fixed = TRUE)
    expect_equal(sampled, case$sampled)
  }
})

test_that("trend priors name the trend's axis as lv_axis()", {
  # brms labels the term with the column that replaced 'lv_axis()',
  # a column the user is refused in 'trend_formula'. A second smooth
  # keeps the class-wide default in use.
  dat <- create_test_data(n = 20, n_series = 3)
  f <- mvgam_formula(
    y ~ 1, trend_formula = ~ s(x, k = 4, by = lv_axis()) + s(x1, k = 4) + RW()
  )
  coef <- "s(x, k = 4, by = lv_axis())"
  expect_true(coef %in% get_prior(f, data = dat, family = gaussian())$coef)
  code <- stancode(
    f, data = dat, family = gaussian(),
    prior = brms::set_prior("inv_gamma(2, 1)", class = "sds_trend",
                            coef = coef), validate = FALSE
  )
  # The prior reaches the smooth of each of the three series
  expect_equal(lengths(regmatches(code, gregexpr(
    "inv_gamma_lpdf\\(sds_[0-9]_trend", code
  ))), 3L)
})

test_that("a user prior on Z reaches the emitted Stan", {
  # `default_prior()` advertises the class. Setting it once failed
  # with brms' "do not correspond to any model parameter".
  set.seed(1L)
  d <- sim_mvgam(family = poisson(), n_series = 4L,
                  n_timepoints = 20L)$data_train
  mf <- mvgam_formula(y ~ 1, trend_formula = ~ AR(p = 1, n_lv = 2))
  sc <- stancode(mf, data = d, family = poisson(),
                 prior = prior(normal(0, 3), class = Z), validate = FALSE)
  ln <- strsplit(paste(as.character(sc), collapse = "\n"), "\n")[[1]]
  expect_true(any(grepl(stan_prior_line("to_vector(Z)", "normal(0, 3)"),
                          ln, fixed = TRUE)))

  # A `trend_map` with free rows builds `Z` from them. A constant on
  # that computed `Z` is refused.
  zmap <- rbind(c(1, 0), c(NA, NA), c(0, 1), c(NA, NA))
  rownames(zmap) <- levels(d$series)
  expect_error(
    stancode(mvgam_formula(y ~ 1, ~ AR(p = 1, trend_map = zmap)), data = d,
             family = poisson(), prior = prior(constant(0.5), class = Z),
             validate = FALSE),
    "computes 'Z' from other parameters"
  )
})

test_that("the reported Z prior is the one the model samples", {
  # `Z` is drawn from one of three branches depending on the
  # loadings prior. The table reported the unstructured default for
  # all three, so two of them described a model the user was not
  # fitting. Both surfaces now read `loadings_z_branch()`.
  set.seed(1L)
  d <- sim_mvgam(family = poisson(), n_series = 4L,
                  n_timepoints = 20L)$data_train
  mf <- mvgam_formula(y ~ 1, trend_formula = ~ AR(p = 1, n_lv = 2))
  traits <- data.frame(sp = factor(paste0("series_", 1:4)),
                        t1 = rnorm(4))
  agrees <- function(...) {
    p <- get_prior(mf, data = d, family = poisson(), ...)
    reported <- as.character(p$prior[p$class == "Z"])[1]
    sc <- gsub("[[:space:]]+", " ", paste(
      as.character(stancode(mf, data = d, family = poisson(), ...,
                            validate = FALSE)),
      collapse = " "
    ))
    # The table reports `dist(args)`. Each branch writes `Z` with
    # a different left-hand side, `to_vector(Z)` for two of them
    # and a column slice for the kernel, so the comparison names
    # the distribution and its arguments and leaves the left side
    # open. Either spelling of the statement counts.
    dist <- sub("\\(.*$", "", reported)
    args <- sub("\\)$", "", sub("^[^(]*\\(", "", reported))
    tilde <- grepl(paste0("~ ", reported), sc, fixed = TRUE)
    call <- grepl(paste0(dist, "_lpdf("), sc, fixed = TRUE) &&
      (!nzchar(args) || grepl(paste0("| ", args, ")"), sc,
                                fixed = TRUE))
    tilde || call
  }
  expect_true(agrees())
  expect_true(agrees(loadings_prior = list(column_shrinkage = "mgp")))
  expect_true(agrees(loadings_prior = list(features = traits)))
  expect_true(agrees(loadings_prior = list(features = traits,
                                            column_shrinkage = "mgp")))
  # Static factors take light-tailed loadings. Dynamic ones keep the
  # Student-t.
  mf <- mvgam_formula(y ~ 1, trend_formula = ~ ZMVN(n_lv = 2))
  expect_true(agrees())
  tab <- get_prior(mf, data = d, family = poisson())
  # A Poisson response leaves the scale at 1
  expect_identical(tab$prior[tab$class == "Z"], "std_normal()")
})

test_that("get_prior describes the loadings a trend_map leaves", {
  # A fully fixed map moves `Z` to the data block, with no prior. A
  # partial map samples its `NA` entries as `Z_free_vec` under the
  # `Z` prior. Fixed loadings pin the factors' scale, and the model
  # samples `sigma_trend`.
  set.seed(1L)
  d <- sim_mvgam(family = poisson(), n_series = 4L,
                  n_timepoints = 20L)$data_train
  fixed <- data.frame(series = factor(paste0("series_", 1:4)),
                      trend = c(1L, 1L, 2L, 2L))
  partial <- matrix(c(1, NA, 0, NA, 0, NA, 1, NA), 4, 2)
  mapped <- function(tm) {
    mvgam_formula(y ~ 1, trend_formula = ~ AR(p = 1, trend_map = tm))
  }
  for (tm in list(fixed, partial)) {
    mf <- mapped(tm)
    tab <- get_prior(mf, data = d, family = poisson())
    sc <- stancode(mf, data = d, family = poisson(), validate = FALSE)
    expect_true("sigma_trend" %in% tab$class)
    expect_equal(stan_prior_on(sc, "sigma_trend"),
                 tab$prior[tab$class == "sigma_trend"])
    expect_equal(stan_prior_on(sc, "Z_free_vec"),
                 tab$prior[tab$class == "Z"])
  }
  # Only the partial map samples loadings.
  expect_false("Z" %in% get_prior(mapped(fixed), data = d,
                                   family = poisson())$class)

  # A user prior on `Z` reaches the free entries of a partial map.
  sc <- stancode(mapped(partial), data = d, family = poisson(),
                 prior = prior(normal(0, 3), class = Z), validate = FALSE)
  expect_equal(stan_prior_on(sc, "Z_free_vec"), "normal(0, 3)")
})

test_that("get_prior uses the axis columns the constructor names", {
  d <- data.frame(y = rpois(40, 5), week = rep(1:20, 2),
                  site = factor(rep(c("a", "b"), each = 20)))
  mf <- mvgam_formula(y ~ 1, ~ AR(time = week, series = site))
  expect_equal(
    get_prior(mf, data = d, family = poisson())$class,
    get_prior(mvgam_formula(y ~ 1, ~ AR()), family = poisson(),
              data = data.frame(y = d$y, time = d$week,
                                series = d$site))$class
  )
})
