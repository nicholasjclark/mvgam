#' Expected values from one response's linear predictor
#'
#' Applies the inverse link, then the family's mean kernel. Each kernel
#' takes the `trials` and the parameters `epred_extra_dpars()` names.
#'
#' @param linpred Matrix `\\[ndraws x nobs\\]` of one response's linear
#'   predictor.
#' @param family That response's family object, with `$family` (name)
#'   and `$linkinv` (function).
#' @param trials Trial counts, length 1 or `ncol(linpred)`, for a family
#'   in `trials_families`.
#' @param family_pars Named list of `\\[ndraws x nobs\\]` matrices of the
#'   parameters `epred_extra_dpars()` names.
#'
#' @return Matrix `\\[ndraws x nobs\\]` of expected values on the
#'   response scale.
#'
#' @noRd
compute_family_epred <- function(linpred, family, trials = NULL,
                                 family_pars = NULL) {
  checkmate::assert_matrix(linpred)
  checkmate::assert_function(family$linkinv)
  family_mean_from_kernel(
    resolve_family_name(family), family$linkinv(linpred), family_pars,
    trials
  )
}


#' Compute Var\[Y | theta\] per draw for a family
#'
#' Companion to `compute_family_epred()` that returns per-draw conditional
#' variances of the response given the parameter draws. Used by
#' `predict.mvgam(type = "variance")` to expose the mean-variance
#' relationship of the observation family.
#'
#' @param mu Numeric matrix of E\[Y|theta\] per draw (``\\[ndraws x nobs\\]``),
#'   already on the response scale (typically the return value of
#'   `compute_family_epred()` or `posterior_epred.mvgam()`).
#' @param family A family or brmsfamily object; `family$family` selects
#'   the variance formula.
#' @param sigma Optional ``\\[ndraws x nobs\\]`` matrix of `sigma` draws.
#'   Required for `gaussian` (Var = sigma^2). Other families ignore it.
#' @param shape Optional ``\\[ndraws x nobs\\]`` matrix of `shape` draws.
#'   Required for `negbinomial` (Var = mu + mu^2/shape) and `gamma`
#'   (Var = mu^2/shape).
#' @param phi Optional ``\\[ndraws x nobs\\]`` matrix of `phi` draws.
#'   Required for `beta` (Var = mu(1-mu)/(1+phi)). Here `phi` is the brms
#'   precision parameter, equal to shape1 + shape2 of the underlying Beta.
#'   A larger `phi` gives a narrower distribution.
#' @param nu Optional ``\\[ndraws x nobs\\]`` matrix of `nu` (degrees of
#'   freedom) draws. Required for `student`
#'   (Var = sigma^2 * nu / (nu - 2) when nu > 2; `Inf` otherwise).
#' @param trials Optional numeric vector (length `ncol(mu)` or 1) of trial
#'   counts for `binomial` (Var = trials * p * (1-p) where p = mu/trials).
#'
#' @return Numeric matrix ``\\[ndraws x nobs\\]`` of conditional variances
#'   on the response scale.
#'
#' @noRd
compute_family_variance <- function(mu, family, sigma = NULL,
                                    shape = NULL, phi = NULL,
                                    nu = NULL, trials = NULL) {
  # Multivariate dispatch: recurse per response.
  if (is_per_response(mu)) {
    checkmate::assert_list(family, names = "named")
    result <- lapply(names(mu), function(resp_name) {
      compute_family_variance(
        mu = mu[[resp_name]],
        family = family[[resp_name]],
        sigma = if (is.list(sigma)) sigma[[resp_name]] else sigma,
        shape = if (is.list(shape)) shape[[resp_name]] else shape,
        phi = if (is.list(phi)) phi[[resp_name]] else phi,
        nu = if (is.list(nu)) nu[[resp_name]] else nu,
        trials = trials
      )
    })
    names(result) <- names(mu)
    return(result)
  }

  checkmate::assert_matrix(mu)
  if (is.null(family$family)) {
    stop(insight::format_error(
      "'family' object is missing the 'family' component."
    ), call. = FALSE)
  }
  family_name <- resolve_family_name(family)

  require_dpar <- function(value, dpar_name) {
    if (is.null(value)) {
      stop_mvgam_fault(
        paste0("Family '", family_name, "' needs '", dpar_name,
               "' for its variance."),
        "The caller passed no draws for it."
      )
    }
    checkmate::assert_matrix(value)
    assert_dims(value, paste0("Parameter '", dpar_name, "'"), dim(mu))
  }

  switch(
    family_name,
    "gaussian" = {
      s <- require_dpar(sigma, "sigma")
      s^2
    },
    "poisson" = mu,
    "bernoulli" = mu * (1 - mu),
    "binomial" = {
      if (is.null(trials)) {
        stop(insight::format_error(
          "Family 'binomial' requires 'trials' for variance computation."
        ), call. = FALSE)
      }
      checkmate::assert_numeric(trials, lower = 0)
      if (any(trials == 0)) {
        warn_once(
          c(
            "'trials' contains zeros.",
            i = "Variance is NaN for binomial observations with 0 trials."
          ),
          "binomial_variance_zero_trials"
        )
      }
      trials_mat <- data2draws(trials, dim(mu))
      p <- mu / trials_mat
      p * (1 - p) * trials_mat
    },
    "negbinomial" = {
      k <- require_dpar(shape, "shape")
      mu + mu^2 / k
    },
    "gamma" = {
      k <- require_dpar(shape, "shape")
      mu^2 / k
    },
    "beta" = {
      p <- require_dpar(phi, "phi")
      mu * (1 - mu) / (1 + p)
    },
    "student" = {
      s <- require_dpar(sigma, "sigma")
      df <- require_dpar(nu, "nu")
      # Var[Y] = sigma^2 * nu/(nu-2) for nu > 2; undefined otherwise.
      # Return Inf for the undefined region. Downstream summaries then
      # propagate non-finiteness. The value is not converted to NA.
      v <- s^2 * df / (df - 2)
      v[df <= 2] <- Inf
      v
    },
    "lognormal" = {
      # brms parameterisation: mu is meanlog, sigma is sdlog. mu_full
      # arriving here is the response-scale mean exp(meanlog + sdlog^2/2)
      # (compute_family_epred handles the Jensen correction). So
      # Var[Y] = E[Y]^2 * (exp(sdlog^2) - 1).
      s <- require_dpar(sigma, "sigma")
      mu^2 * (exp(s^2) - 1)
    },
    stop(insight::format_error(c(
      paste0(
        "type = \"variance\" is not implemented for family '", family_name, "'."
      ),
      x = paste0(
        "Supported families: gaussian, student, lognormal, poisson, ",
        "bernoulli, binomial, negbinomial, gamma, beta."
      ),
      i = paste0(
        "For unsupported families, draw with type = \"response\" and ",
        "compute the variance empirically."
      )
    )), call. = FALSE)
  )
}


#' Expected values of the response for each posterior draw
#'
#' @description
#' Draws of \eqn{E[Y \mid X]}, the mean of the response given each
#' posterior draw's parameters. The observation and trend predictors are
#' summed on the link scale. The family's mean then maps the sum onto
#' the response scale. [posterior_predict.mvgam()] adds the observation
#' noise around these means.
#'
#' @param object A fitted mvgam object from [mvgam()].
#' @param newdata Optional data frame with covariates for prediction. If
#'   NULL, uses original training data stored in the model object.
#' @param process_error Logical. `FALSE`, the default, leaves the
#'   trend's innovations out of the prediction. `TRUE` adds a random
#'   deviation at each time and series, drawn anew for every posterior
#'   draw from the spread the trend shows over the long run. For an
#'   AR(1) trend with innovation SD \eqn{\sigma} and coefficient
#'   \eqn{\rho} that spread has variance \eqn{\sigma^2/(1-\rho^2)}. On a
#'   log link the deviations raise the average prediction by the factor
#'   \eqn{\exp(\sigma^2/(2(1-\rho^2)))}. A random walk has no long-run
#'   spread. A `ZMVN()` trend has no dynamics. These two draw from the
#'   innovation covariance itself. `CAR()` draws from one long-run
#'   covariance at every time of an irregular grid. The argument applies
#'   under `incl_autocor = FALSE`. The fitted state already holds every
#'   innovation.
#'
#'   Each call draws new innovations. Two calls on one fit give
#'   different results. Set a seed to reproduce a result.
#' @param incl_autocor Logical. Chooses which version of the trend each
#'   prediction uses. `FALSE`, the default, uses the covariate part of
#'   the model: the effects in the observation formula and the trend
#'   formula, without the trend's innovations. A prediction then depends
#'   on the covariates alone. It is the same at the first time point as
#'   at the fiftieth. Questions about covariate effects use this
#'   version. `TRUE` uses the fitted state, the value the trend took at
#'   each observed time as [hindcast()] returns it. The section 'Which
#'   prediction function?' of [predict.mvgam()] compares the
#'   functions.
#'
#'   An ELPD or an \eqn{R^2} describes the observed series. [log_lik()],
#'   [loo_R2.mvgam()] and [bayes_R2.mvgam()] use `TRUE` for that reason.
#'   A time outside the training data is refused under `TRUE`.
#'   [forecast.mvgam()] predicts those times. An in-sample interval
#'   under `TRUE` conditions on states estimated from the same
#'   observations. It covers them more often than its nominal level.
#'   Calibration is judged out of sample, with [forecast.mvgam()] or
#'   [lfo_cv()].
#'
#'   The default suits a model whose covariates explain most of the
#'   signal. When most of the series-level variation lies in the trend,
#'   as in a fit with few covariates and a strong autoregressive process,
#'   the covariate part has little to say. [hindcast.mvgam()] and
#'   [forecast.mvgam()] are more informative there.
#' @param ndraws Positive integer specifying number of posterior draws to
#'   use. NULL (default) uses all available draws.
#' @param draw_ids Optional integer vector selecting a subset of posterior
#'   draw indices to use. NULL (default) uses all draws (subject to
#'   `ndraws`).
#' @param re_formula Group-level terms to include: `NULL` (the default)
#'   for every one, `NA` for none, or a formula naming the terms to keep,
#'   such as `~ (1 | g)`. A formula applies to the observation and the
#'   trend formulas alike. Any term it does not name is dropped.
#' @param allow_new_levels Logical. `TRUE` predicts for grouping levels
#'   the model never saw, with coefficients `sample_new_levels` draws.
#'   A new series stays refused: it has no latent state to propagate.
#' @param sample_new_levels How a new level's coefficients are drawn:
#'   `"uncertainty"` (the default) takes those of a fitted level chosen
#'   in each draw, `"old_levels"` those of one fitted level for all
#'   draws and `"gaussian"` draws them from the group's normal
#'   distribution. Each distributional parameter draws its own.
#' @param resp Character specifying which response variable for
#'   multivariate models. NULL (default) returns predictions for all
#'   responses.
#' @param dpar Character naming a distributional parameter, such as
#'   `"sigma"` or `"phi"`. The default `NULL` returns the expected value
#'   of the response. A named parameter is returned on its own scale,
#'   as [posterior_linpred.mvgam()] returns it with `transform = TRUE`.
#'   Because mvgam allows no trend term in a distributional formula,
#'   `process_error` and `incl_autocor` leave it unchanged.
#' @param ... Unused. Anything passed here is refused.
#'
#' @return An `[ndraws, nobs]` matrix of expected values on the response
#'   scale, one row per draw and one column per row of `newdata`. An
#'   ordinal response gives an `[ndraws, nobs, ncat]` array of category
#'   probabilities. A multivariate model with
#'   `resp = NULL` gives a named list, one element per response.
#'
#' @details
#' For most families the mean is the inverse link of the predictor. A
#' binomial mean is `trials * p`, with the trials taken from the
#' `trials()` term evaluated against `newdata`. A zero-inflated or
#' hurdle mean scales the base mean by the probability of a non-zero
#' draw. A lognormal mean carries the correction
#' `exp(mu + sigma^2 / 2)`. A `trunc()` term gives the mean of the
#' distribution truncated to its bounds.
#'
#' The mean of an `nmix()` or `occ()` visit thins the latent abundance
#' or occupancy by that visit's detection probability. The mean of a
#' `distsamp()` row thins the abundance by its band's cell
#' probability. A composition
#' family normalises its means across the components of each unit.
#'
#' @template prediction-trend-state
#'
#' @seealso [posterior_linpred.mvgam()] returns the predictor on the
#'   link scale. [hindcast.mvgam()] and [forecast.mvgam()] take the
#'   trend from its fitted state, in and beyond the training times. The
#'   `r mvgam_article("forecast_evaluation", "forecast evaluation article")`
#'   scores predictions of held-out times.
#'
#' @examples
#' \dontrun{
#' set.seed(13)
#' simdat <- sim_mvgam(family = poisson(), n_series = 1L,
#'                     n_timepoints = 120L, trend_model = AR())
#' mod <- mvgam(y ~ 1, trend_formula = ~ s(x, k = 5) + AR(p = 1),
#'              data = simdat$data_train, family = poisson(),
#'              chains = 2, silent = 2)
#'
#' # One row per draw, one column per observation
#' ep <- posterior_epred(mod)
#' dim(ep)
#'
#' # Expected counts from the covariate part and from the fitted state,
#' # against the observed counts
#' ep_state <- posterior_epred(mod, incl_autocor = TRUE)
#' library(ggplot2)
#' ggplot(simdat$data_train, aes(time, y)) +
#'   geom_point(colour = "grey60") +
#'   geom_line(aes(y = colMeans(ep), colour = "Covariates")) +
#'   geom_line(aes(y = colMeans(ep_state), colour = "Fitted trend")) +
#'   scale_colour_manual(values = c("#DCBCBC", "#8F2727"), name = NULL) +
#'   labs(y = "Count") +
#'   mvgam_theme()
#'
#' # Sampling the trend's innovations raises the average of a log-link
#' # prediction
#' c(fixed = mean(ep),
#'   innovations = mean(posterior_epred(mod, process_error = TRUE)))
#'
#' # A site the fit never saw takes the spread of the fitted sites
#' train <- simdat$data_train
#' train$site <- rep(paste0("site", 1:6), length.out = nrow(train))
#' mod_site <- mvgam(y ~ (1 | site), trend_formula = ~ AR(p = 1),
#'                   data = train, family = poisson(),
#'                   chains = 2, silent = 2)
#' new_site <- transform(train[1:3, ], site = "unseen")
#' posterior_epred(mod_site, newdata = new_site, allow_new_levels = TRUE,
#'                 sample_new_levels = "gaussian", ndraws = 3)
#'
#' # Next: posterior_predict() adds observation noise to these means
#' }
#'
#' @importFrom brms posterior_epred
#' @family predictions
#' @method posterior_epred mvgam
#' @export
posterior_epred.mvgam <- function(object, newdata = NULL,
                                  process_error = FALSE,
                                  incl_autocor = FALSE,
                                  ndraws = NULL,
                                  draw_ids = NULL,
                                  re_formula = NULL,
                                  allow_new_levels = FALSE,
                                  sample_new_levels = "uncertainty",
                                  resp = NULL,
                                  dpar = NULL,
                                  ...) {
  checkmate::assert_class(object, "mvgam")
  require_fitted_model(object, "posterior_epred")
  checkmate::assert_flag(process_error)
  trend_state <- autocor_to_trend_state(incl_autocor)
  checkmate::assert_string(dpar, null.ok = TRUE)
  validate_draw_selectors(ndraws, draw_ids)
  rlang::check_dots_empty()

  # A distributional parameter's expectation is the parameter itself,
  # on its own scale, as brms returns it
  if (!is.null(dpar)) {
    return(posterior_linpred(
      object, transform = TRUE, newdata = newdata, ndraws = ndraws,
      draw_ids = draw_ids, re_formula = re_formula,
      allow_new_levels = allow_new_levels,
      sample_new_levels = sample_new_levels, resp = resp, dpar = dpar
    ))
  }

  newdata <- prediction_frame(object, newdata)

  # The linear predictor and the distributional parameters are drawn by
  # separate extractions. A requested count is converted to concrete
  # indices before either runs. Each extraction would otherwise take its
  # own subsample, from unrelated iterations.
  draw_ids <- resolve_draw_ids(object, ndraws, draw_ids)

  # Sampled innovations enter on the link scale, before the family's
  # mean is applied. A log-link mean then carries the Jensen correction,
  # sigma^2/(1-ar^2)/2 for an AR(1) trend.
  # `get_combined_linpred()` samples them once.
  linpred <- get_combined_linpred(
    mvgam_fit = object,
    newdata = newdata,
    process_error = process_error,
    trend_state = trend_state,
    draw_ids = draw_ids,
    re_formula = re_formula,
    allow_new_levels = allow_new_levels,
    sample_new_levels = sample_new_levels,
    resp = resp
  )
  response_epred(object, linpred, newdata, draw_ids, resp = resp,
                 re_formula = re_formula,
                 allow_new_levels = allow_new_levels,
                 sample_new_levels = sample_new_levels)
}


#' Each response's expectation, from its link-scale predictor
#'
#' A model with several responses returns one result per response when
#' `resp` is `NULL`. Each response takes its own `epred_map()`.
#'
#' @param object A fitted `mvgam` object.
#' @param linpred `[ndraws x nobs]` link-scale predictor, or a named
#'   list of them for a multivariate fit.
#' @param newdata Data the predictor was built for.
#' @param draw_ids Draws the predictor was taken at, or `NULL` for all.
#' @param resp The response's key, or `NULL`.
#' @param ordinal As `epred_map()` takes it. `posterior_epred()`
#'   reports the category probabilities.
#' @return A matrix, an `[ndraws x nobs x ncat]` array of an ordinal
#'   response's category probabilities, or a named list of them.
#' @noRd
response_epred <- function(object, linpred, newdata, draw_ids, resp,
                           re_formula = NULL,
                           allow_new_levels = FALSE,
                           sample_new_levels = "uncertainty",
                           ordinal = "probs") {
  if (is_per_response(linpred)) {
    return(lapply(stats::setNames(nm = names(linpred)), function(r) {
      response_epred(object, linpred[[r]], newdata, draw_ids, resp = r,
                     re_formula = re_formula,
                     allow_new_levels = allow_new_levels,
                     sample_new_levels = sample_new_levels,
                     ordinal = ordinal)
    }))
  }
  epred_map(
    object, newdata, draw_ids, resp, dim(linpred), ordinal = ordinal,
    re_formula = re_formula, allow_new_levels = allow_new_levels,
    sample_new_levels = sample_new_levels
  )(linpred)
}


#' The fit's expectation of one response, as a function of its predictor
#'
#' The inverse link gives the mean only for a family whose expectation
#' is its predictor. A binomial mean is `trials * p`. A zero-inflated
#' mean is `(1 - zi) * mu`. A surface that applies the inverse link alone
#' reports a probability where a count was asked for, or a rate before
#' its mixing probability.
#'
#' Trials come from `extract_trials_for_family()`. Families that need
#' more than `(linpred, trials)` are named by `epred_extra_dpars()`. A
#' mixture at zero needs its mixing probability. A lognormal needs the
#' dispersion its Jensen correction uses. A Conway-Maxwell-binomial has
#' no closed form in `mu` alone. The extra draws are resolved against the
#' same iterations the predictor came from.
#'
#' A closure-unit family's mean depends on sibling rows. An occupancy is
#' thinned by the visit's detection probability. A composition normalises
#' across the K rows of its site. Neither is a function of one row's
#' predictor. Each has a dedicated kernel, which takes the predictor.
#'
#' An ordinal response's expectation is the probability of each
#' category, or its expected ordered level, on the scale that
#' `posterior_predict()` draws from.
#'
#' Each response uses its own family, trials and parameters. A response
#' of a model with several responses stores its parameters under its own
#' key, `hu_count` for `hu`. Looking them up without that scope returns
#' none.
#'
#' Everything but the predictor is resolved once. The function returned
#' then maps any predictor at the same draws and rows, as the whole
#' predictor and each of its parts are.
#'
#' @inheritParams response_epred
#' @param dims `c(ndraws, nobs)` of the predictors the map takes
#' @param ordinal `"probs"` for an ordinal response's category
#'   probabilities, `"mean"` for its expected ordered level
#' @return A function of one `[ndraws x nobs]` predictor, giving a
#'   matrix of expected values or an `[ndraws x nobs x ncat]` array of
#'   category probabilities. An ordinal response's map also takes
#'   `shift`, as `ordinal_probs_map()` does.
#' @noRd
epred_map <- function(object, newdata, draw_ids, resp, dims,
                      ordinal = c("probs", "mean"), re_formula = NULL,
                      allow_new_levels = FALSE,
                      sample_new_levels = "uncertainty") {
  checkmate::assert_integerish(dims, len = 2L, lower = 1L)
  ordinal <- match.arg(ordinal)
  family <- model_families(object, resp)
  checked <- function(f) {
    function(linpred, ...) {
      checkmate::assert_matrix(linpred, nrows = dims[1L], ncols = dims[2L])
      f(linpred, ...)
    }
  }
  if (uses_closure_unit_layout(family)) {
    epred_fn <- dispatch_closure_unit_method(family, "epred")
    return(checked(function(linpred) {
      epred_fn(object, newdata = newdata, draw_ids = draw_ids,
               linpred = linpred)
    }))
  }
  if (is_ordinal_family(family)) {
    probs <- ordinal_probs_map(
      object, family, draw_ids, newdata, resp, dims,
      re_formula = re_formula, allow_new_levels = allow_new_levels,
      sample_new_levels = sample_new_levels
    )
    return(checked(switch(
      ordinal,
      probs = probs,
      mean = function(linpred, ...) {
        ordinal_category_mean(probs(linpred, ...))
      }
    )))
  }
  # A `trunc()` term's mean needs every parameter of the distribution.
  bounds <- response_addition_terms(
    object, prediction_frame(object, newdata), resp
  )
  truncated <- any(is.finite(bounds$lb)) || any(is.finite(bounds$ub))
  family_pars <- resolve_family_pars(
    object,
    dpar_names = if (truncated) {
      union(epred_extra_dpars(family),
            get_family_dpars(family))
    } else {
      epred_extra_dpars(family)
    },
    ndraws = dims[1L],
    nobs = dims[2L],
    draw_ids = draw_ids,
    newdata = newdata,
    resp = resp,
    re_formula = re_formula,
    allow_new_levels = allow_new_levels,
    sample_new_levels = sample_new_levels
  )
  trials <- extract_trials_for_family(object, family, newdata, resp)
  rate <- rate_scaler(object, family, newdata, resp)
  checked(function(linpred) {
    linpred <- rate(linpred)
    if (truncated) {
      return(truncated_family_mean(family, linpred, family_pars, trials,
                                   bounds$lb, bounds$ub))
    }
    compute_family_epred(linpred, family, trials, family_pars)
  })
}


#' Distributional parameters a family's mean needs beyond the predictor
#'
#' Most families have `E[Y]` equal to the inverse link of the linear
#' predictor. For them, the predictor is all `compute_family_epred()`
#' needs. The families named here need additional parameters. A mixture
#' at zero, a Jensen correction or a sum over the support puts another
#' parameter in the mean. Naming them in one place lets `posterior_epred()`
#' resolve those draws before it dispatches. Otherwise each family would
#' find, too late, that it had received only the predictor.
#'
#' @param family A family or brmsfamily object
#' @return Character vector of `dpar` names, empty when the mean needs
#'   nothing beyond the predictor
#'
#' @noRd
epred_extra_dpars <- function(family) {
  if (is.null(family) || is.null(family$family)) {
    return(character(0))
  }
  epred_extra_dpars_for(resolve_family_name(family))
}


#' @rdname epred_extra_dpars
#' @noRd
epred_extra_dpars_for <- function(family_name) {
  switch(
    family_name,
    "lognormal" = "sigma",
    "hurdle_poisson" = ,
    "hurdle_gamma" = "hu",
    "hurdle_negbinomial" = c("hu", "shape"),
    "hurdle_lognormal" = c("hu", "sigma"),
    "zero_inflated_poisson" = ,
    "zero_inflated_negbinomial" = ,
    "zero_inflated_beta" = ,
    "zero_inflated_binomial" = ,
    "zero_inflated_beta_binomial" = "zi",
    "zero_one_inflated_beta" = c("zoi", "coi"),
    "ordbeta" = c("xi", "kappa"),
    "shifted_lognormal" = c("sigma", "ndt"),
    "gen_extreme_value" = c("sigma", "xi"),
    "com_binomial" = "nu",
    "asym_laplace" = c("sigma", "quantile"),
    "zero_inflated_asym_laplace" = c("zi", "sigma", "quantile"),
    "com_poisson" = ,
    "discrete_weibull" = "shape",
    "wiener" = c("bs", "ndt", "bias"),
    character(0)
  )
}


#' Families whose mean is the base distribution's `mu`
#'
#' A Tweedie mean is `mu` at every power in `[1, 2]`. The point mass at
#' zero belongs to the compound Poisson-gamma law of mean `mu`. A beta
#' negative binomial is parameterised by its mean. Its shifted tail
#' parameter keeps that mean finite.
#'
#' @noRd
epred_mu_families <- c(
  "gaussian", "student", "skew_normal", "exponential", "gamma",
  "weibull", "frechet", "inverse.gaussian", "exgaussian", "beta",
  "von_mises", "bernoulli", "poisson", "negbinomial", "negbinomial2",
  "geometric", "tweedie", "beta_nb"
)


#' The mean kernel a family's `E[Y]` is defined by
#'
#' A family in `epred_mu_families` takes `mu` itself. Every other mean
#' is one `posterior_epred_<family>()` function.
#'
#' @param family_name Resolved family name
#' @return The kernel, or `NULL` when the family has none
#'
#' @noRd
epred_kernel <- function(family_name) {
  if (family_name %in% epred_mu_families) {
    return(function(prep) prep$dpars$mu)
  }
  # The existence check returns `NULL` for a family with no kernel. A
  # kernel that exists but fails to load still raises.
  nm <- paste0("posterior_epred_", family_name)
  if (!exists(nm, mode = "function", envir = asNamespace("mvgam"))) {
    return(NULL)
  }
  get(nm, mode = "function", envir = asNamespace("mvgam"))
}


#' A family's mean from its `posterior_epred_<family>()` kernel
#'
#' `mu` is the base distribution's parameter, already on the response
#' scale.
#'
#' @param family_name Resolved family name
#' @param mu Numeric matrix ``\\[ndraws x nobs\\]`` of the base
#'   distribution's parameter
#' @param family_pars Named list of `dpar` draw matrices, as
#'   `epred_extra_dpars()` asked for
#' @param trials Trial counts for a family `family_takes_trials()`
#'   names
#' @return Numeric matrix ``\\[ndraws x nobs\\]`` of `E[Y]`
#'
#' @noRd
family_mean_from_kernel <- function(family_name, mu, family_pars,
                                    trials = NULL) {
  kernel <- epred_kernel(family_name)
  if (is.null(kernel)) {
    refuse_missing_family_dispatch(family_name, "an expected value")
  }
  needed <- epred_extra_dpars_for(family_name)
  missing <- setdiff(
    c(needed, if (family_takes_trials(family_name)) "trials"),
    c(names(family_pars), if (!is.null(trials)) "trials")
  )
  if (length(missing) > 0L) {
    stop_mvgam_fault(
      paste0("Family '", family_name, "' needs ",
             paste0("'", missing, "'", collapse = ", "), " for its mean."),
      "The caller omitted them."
    )
  }
  for (dpar in needed) {
    value <- family_pars[[dpar]]
    checkmate::assert_matrix(value)
    assert_dims(value, paste0("Parameter '", dpar, "'"), dim(mu))
  }

  prep <- list(
    dpars = c(list(mu = mu), family_pars),
    ndraws = nrow(mu),
    nobs = ncol(mu),
    data = list(trials = trials)
  )
  kernel(prep)
}


#' The mean of a family truncated to `[lb, ub]`
#'
#' Every mean is a ratio of interval masses, each taken by
#' `log_interval_mass()` with precision in both tails. A positive
#' family's partial expectation over the window is its mean times the
#' mass of its size-biased law, which is again a gamma or a lognormal.
#' A location-scale family's is a difference of two density values.
#' A count family's mean is a sum over its window, taken by
#' `count_truncated_mean()`.
#'
#' @param family The response's family
#' @param linpred `[ndraws x nobs]` link-scale predictor
#' @param family_pars Named list of the family's parameter draws
#' @param trials Trial counts, or `NULL`
#' @param lb,ub Bounds, one per observation
#' @return `[ndraws x nobs]` matrix of truncated means
#' @noRd
truncated_family_mean <- function(family, linpred, family_pars, trials,
                                  lb, ub) {
  checkmate::assert_matrix(linpred)
  checkmate::assert_numeric(lb, len = ncol(linpred))
  checkmate::assert_numeric(ub, len = ncol(linpred))
  family_name <- resolve_family_name(family)
  mu <- family$linkinv(linpred)
  sigma <- family_pars$sigma
  shape <- family_pars$shape
  lo <- data2draws(lb, dim(mu))
  hi <- data2draws(ub, dim(mu))

  # A distribution function of `(q, lower.tail, log.p)` with its
  # parameters fixed, as `log_interval_mass()` takes it.
  cdf_of <- function(pfun, ...) {
    pars <- list(...)
    function(q, lower.tail, log.p) {
      do.call(pfun, c(list(q), pars,
                      list(lower.tail = lower.tail, log.p = log.p)))
    }
  }
  # A positive family's mass starts at zero.
  size_biased <- function(mean, biased, base) {
    from <- pmax(lo, 0)
    mean * exp(log_interval_mass(biased, from, hi) -
                 log_interval_mass(base, from, hi))
  }
  # `(exp(la) - exp(lb)) / exp(lz)`, with its sign
  signed_ratio <- function(la, lb, lz) {
    top <- pmax(la, lb)
    out <- sign(la - lb) * exp(log_diff_exp(top, pmin(la, lb)) - lz)
    out[which(top == -Inf)] <- 0
    out
  }
  closed <- switch(
    family_name,
    gaussian = {
      a <- (lo - mu) / sigma
      b <- (hi - mu) / sigma
      mu + sigma * signed_ratio(
        stats::dnorm(a, log = TRUE), stats::dnorm(b, log = TRUE),
        log_interval_mass(cdf_of(stats::pnorm), a, b)
      )
    },
    student = {
      nu <- family_pars$nu
      a <- (lo - mu) / sigma
      b <- (hi - mu) / sigma
      const <- lgamma((nu - 1) / 2) + nu / 2 * log(nu) - log(2) -
        lgamma(nu / 2) - lgamma(0.5)
      mu + sigma * signed_ratio(
        const - (nu - 1) / 2 * log(nu + a^2),
        const - (nu - 1) / 2 * log(nu + b^2),
        log_interval_mass(cdf_of(stats::pt, df = nu), a, b)
      )
    },
    lognormal = size_biased(
      exp(mu + sigma^2 / 2),
      cdf_of(stats::plnorm, meanlog = mu + sigma^2, sdlog = sigma),
      cdf_of(stats::plnorm, meanlog = mu, sdlog = sigma)
    ),
    gamma = size_biased(
      mu, cdf_of(stats::pgamma, shape = shape + 1, scale = mu / shape),
      cdf_of(stats::pgamma, shape = shape, scale = mu / shape)
    ),
    exponential = size_biased(
      mu, cdf_of(stats::pgamma, shape = 2, scale = mu),
      cdf_of(stats::pexp, rate = 1 / mu)
    ),
    weibull = {
      scale <- mu / gamma(1 + 1 / shape)
      size_biased(
        mu,
        function(q, lower.tail, log.p) {
          stats::pgamma((q / scale)^shape, 1 + 1 / shape,
                        lower.tail = lower.tail, log.p = log.p)
        },
        cdf_of(stats::pweibull, shape = shape, scale = scale)
      )
    },
    NULL
  )
  if (!is.null(closed)) {
    return(closed)
  }

  spec <- if (family_uses_integers(family_name)) {
    family_dist_spec(family_name, family$link, linpred, family_pars,
                     trials)
  }
  if (is.null(spec)) {
    stop(insight::format_error(c(
      paste0("The mean of a truncated '", family_name,
             "' response is not supported."),
      i = "'posterior_predict()' draws within the bounds."
    )), call. = FALSE)
  }
  count_truncated_mean(
    spec, linpred,
    window = truncation_window(lb, ub, ncol(mu), discrete = TRUE),
    mean = compute_family_epred(linpred, family, trials, family_pars)
  )
}


#' The mean of a count family truncated to a window
#'
#' The mean is the sum of `y * p(y)` over the window
#' `truncation_window()` gives, divided by the window's mass. A window
#' open above, holding at least `1e-6` of the mass, takes the sum as the
#' untruncated mean less the sum over the counts up to its lower end.
#' That needs one term per count below the window. The floor on the
#' mass keeps the rounding error of the difference near `1e-10` of the
#' mean. Every other window sums upward from its lower end, one density
#' evaluation per count. That sum stops at the upper end, or once less
#' than `1e-12` of the window's mass remains unsummed.
#'
#' @param spec Distribution spec from `family_dist_spec()`
#' @param linpred `[ndraws x nobs]` link-scale predictor
#' @param window List of `lo` and `hi`, one per observation, from
#'   `truncation_window()`
#' @param mean `[ndraws x nobs]` matrix of untruncated means
#' @param max_terms Largest number of counts either sum takes
#' @return `[ndraws x nobs]` matrix of truncated means
#' @noRd
count_truncated_mean <- function(spec, linpred, window, mean,
                                 max_terms = 100000L) {
  checkmate::assert_list(spec)
  checkmate::assert_matrix(linpred)
  checkmate::assert_list(window)
  checkmate::assert_matrix(mean, nrows = nrow(linpred),
                           ncols = ncol(linpred))
  checkmate::assert_count(max_terms, positive = TRUE)
  refuse_long_sum <- function(obs) {
    stop(insight::format_error(c(
      paste0("The mean of a truncated response needs over ", max_terms,
             " terms."),
      x = paste0("The sum for observation ", obs, " stopped at that ",
                 "limit with mass left to add."),
      i = "'posterior_predict()' draws within the bounds."
    )), call. = FALSE)
  }
  # A count's support starts at zero
  from <- pmax(window$lo, -1)
  hi <- window$hi
  log_mass <- log_interval_mass(spec_cdf(spec, linpred), from, hi)
  out <- matrix(NA_real_, nrow(linpred), ncol(linpred))
  # A missing mass keeps its column out of the complement
  complement <- which(is.infinite(hi) &
                        colSums(!(log_mass >= log(1e-6))) == 0)

  if (length(complement)) {
    top <- from[complement]
    if (max(top) > max_terms) refuse_long_sum(complement[which.max(top)])
    below <- matrix(0, nrow(linpred), length(complement))
    for (y in seq_len(max(top, 0))) {
      cols <- which(top >= y)
      below[, cols] <- below[, cols] + y * exp(
        dist_log_density(spec, linpred, y, complement[cols])
      )
    }
    out[, complement] <- (mean[, complement, drop = FALSE] - below) /
      exp(log_mass[, complement, drop = FALSE])
  }

  upward <- setdiff(seq_len(ncol(linpred)), complement)
  if (length(upward)) {
    sum_y <- matrix(0, nrow(linpred), length(upward))
    unsummed <- matrix(1, nrow(linpred), length(upward))
    y <- from[upward] + 1
    active <- seq_along(upward)
    for (step in seq_len(max_terms)) {
      cols <- upward[active]
      # Each count's share of the window's mass
      share <- exp(dist_log_density(spec, linpred, y[active], cols) -
                     log_mass[, cols, drop = FALSE])
      sum_y[, active] <- sum_y[, active] +
        share * rep(y[active], each = nrow(share))
      unsummed[, active] <- unsummed[, active] - share
      left <- apply(unsummed[, active, drop = FALSE], 2L, max)
      # A missing share ends its column, which then stays missing
      done <- y[active] >= hi[cols] | is.na(left) | left < 1e-12
      y[active] <- y[active] + 1
      active <- active[!done]
      if (!length(active)) break
    }
    if (length(active)) refuse_long_sum(upward[active[1L]])
    out[, upward] <- sum_y
  }
  out
}


#' Whether a family's mean and draws need a trial count
#'
#' @param family_name Resolved family name
#' @return Logical scalar
#' @noRd
family_takes_trials <- function(family_name) {
  checkmate::assert_string(family_name)
  family_name %in% c("binomial", "beta_binomial", "zero_inflated_binomial",
                     "zero_inflated_beta_binomial", "com_binomial")
}


#' Trial counts for the rows being predicted
#'
#' Evaluates the response's `trials()` term against the prediction
#' frame. Every family that takes trials carries the term.
#'
#' @param object mvgam model object
#' @param family One response's family
#' @param newdata Data frame for predictions (NULL uses training data)
#' @param resp The response's key, or `NULL` on a model with one
#' @return Numeric vector of trials, one per row, or NULL for a family
#'   `family_takes_trials()` leaves out
#'
#' @noRd
extract_trials_for_family <- function(object, family, newdata,
                                      resp = NULL) {
  checkmate::assert_class(object, "mvgam")
  checkmate::assert_multi_class(family, c("family", "brmsfamily"))
  checkmate::assert_data_frame(newdata, null.ok = TRUE)
  checkmate::assert_string(resp, null.ok = TRUE)

  # `resolve_family_name()` looks up a custom family's own name. brms
  # records that name as "custom".
  family_name <- resolve_family_name(family)
  if (!family_takes_trials(family_name)) {
    return(NULL)
  }

  pred_data <- prediction_frame(object, newdata)
  trials <- response_addition_terms(object, pred_data, resp,
                                    family)$trials
  if (is.null(trials)) {
    stop(insight::format_error(c(
      paste0("Family '", family_name, "' requires 'trials' data."),
      x = "'newdata' lacks a column the 'trials()' term names.",
      i = "Add the denominator column the model was fitted with."
    )), call. = FALSE)
  }

  # A denominator of zero is a legal binomial observation. No trials were
  # run. The response is necessarily zero. The expected value is zero too.
  # brms accepts a zero denominator, since `data_response()` rejects only
  # negatives. Zero is also the natural padding for a cell the likelihood
  # never saw. The bound here matches that padding. A row whose response
  # is missing may lack its count. Its mean and draws are then `NA`.
  checkmate::assert_numeric(trials, lower = 0, finite = TRUE, min.len = 1,
                            .var.name = "trials")

  trials
}


# ============================================================================
# Family-Specific Expected Value Functions
# ============================================================================
# These functions compute expected values (E[Y]) for different observation
# families. Adapted from brms package (Buerkner, 2017) with modifications
# for mvgam's State-Space model structure.
#
# References:
#   Buerkner, P. C. (2017). brms: An R Package for Bayesian Multilevel Models
#   Using Stan. Journal of Statistical Software, 80(1), 1-28.
#   doi:10.18637/jss.v080.i01
#
# Original author: Paul-Christian Buerkner (brms package)
# Adapted by: mvgam authors
# ============================================================================

# --- Helper functions ---

#' Expand Data to Posterior Draw Dimensions
#'
#' Converts vector or matrix data to dimensions that match the posterior
#' draws, for vectorized multiplication. Broadcasts observation-level data
#' (trials, rate denominators) across all posterior draws.
#'
#' @param x Numeric vector or matrix to expand
#' @param dim Integer vector specifying target dimensions:
#'   \itemize{
#'     \item Length 2: c(ndraws, nobs) for univariate models
#'     \item Length 3: c(ndraws, nobs, ncats) for categorical models
#'   }
#'
#' @return Matrix or array with data expanded to match posterior draws.
#'   For 2D: each row (draw) contains the same observation values.
#'   For 3D: observation data replicated across draws dimension.
#'
#' @noRd
data2draws <- function(x, dim) {
  checkmate::assert_numeric(x)
  checkmate::assert_integerish(dim, lower = 1, min.len = 2, max.len = 3,
                               any.missing = FALSE)

  if (length(dim) == 2) {
    # Expand vector to matrix: each draw (row) gets same data values
    # dim[1] = ndraws, dim[2] = nobs
    if (!length(x) %in% c(1, dim[2])) {
      stop_shape_fault("Observation data", length(x), dim[2])
    }
    matrix(x, nrow = dim[1], ncol = dim[2], byrow = TRUE)
  } else {
    # Expand to 3D array for categorical/compositional families
    # dim[1] = ndraws, dim[2:3] = observation dimensions
    if (!(length(x) == 1 || identical(dim(x), as.integer(dim[2:3])))) {
      stop_shape_fault("A distributional parameter", dim(x), dim[2:3])
    }
    aperm(array(x, dim = c(dim[2:3], dim[1])), perm = c(3, 1, 2))
  }
}

#' Get Expected Dimensions of mu Parameter
#'
#' Returns the expected dimensions c(ndraws, nobs) for the main distributional
#' parameter mu based on the prediction preparation object.
#'
#' @param prep List containing prediction preparation with elements:
#'   \itemize{
#'     \item ndraws: Number of posterior draws
#'     \item nobs: Number of observations
#'   }
#'
#' @return Integer vector c(ndraws, nobs)
#'
#' @noRd
dim_mu <- function(prep) {
  checkmate::assert_list(prep)
  checkmate::assert_int(prep$ndraws, lower = 1)
  checkmate::assert_int(prep$nobs, lower = 1)
  c(prep$ndraws, prep$nobs)
}

# --- Families requiring distributional parameters ---

#' @noRd
posterior_epred_lognormal <- function(prep) {
  with(prep$dpars, exp(mu + sigma^2 / 2))
}

#' @noRd
posterior_epred_shifted_lognormal <- function(prep) {
  with(prep$dpars, exp(mu + sigma^2 / 2) + ndt)
}

#' @noRd
posterior_epred_binomial <- function(prep) {
  trials <- data2draws(prep$data$trials, dim_mu(prep))
  prep$dpars$mu * trials
}

#' The beta-binomial mean is the binomial mean. Its dispersion leaves
#' `mu` unchanged.
#' @noRd
posterior_epred_beta_binomial <- posterior_epred_binomial

#' @noRd
posterior_epred_gen_extreme_value <- function(prep) {
  with(prep$dpars, mu + sigma * (gamma(1 - xi) - 1) / xi)
}

#' @noRd
posterior_epred_asym_laplace <- function(prep) {
  with(prep$dpars,
       mu + sigma * (1 - 2 * quantile) / (quantile * (1 - quantile)))
}

#' Wiener diffusion expected value from Wabersich & Vandekerckhove (2014)
#' doi:10.1016/j.jmp.2009.01.006
#' @noRd
posterior_epred_wiener <- function(prep) {
  with(prep$dpars,
       ndt - bias / mu + bs / mu *
         (exp(-2 * mu * bias) - 1) / (exp(-2 * mu * bs) - 1))
}

# --- Zero-inflated families ---

#' @noRd
posterior_epred_zero_inflated_poisson <- function(prep) {
  with(prep$dpars, mu * (1 - zi))
}

#' @noRd
posterior_epred_zero_inflated_negbinomial <-
  posterior_epred_zero_inflated_poisson

#' @noRd
posterior_epred_zero_inflated_binomial <- function(prep) {
  trials <- data2draws(prep$data$trials, dim_mu(prep))
  prep$dpars$mu * trials * (1 - prep$dpars$zi)
}

#' The zero-inflated beta-binomial mean is the zero-inflated binomial
#' mean. Its dispersion leaves `mu` unchanged.
#' @noRd
posterior_epred_zero_inflated_beta_binomial <-
  posterior_epred_zero_inflated_binomial

#' @noRd
posterior_epred_zero_inflated_beta <- posterior_epred_zero_inflated_poisson

#' The boundary probabilities of a beta response on `[0, 1]`
#'
#' A response on the closed interval is 0, 1 or a beta draw of mean
#' `mu` between them. A zero-one-inflated beta names the probability
#' `zoi` of a boundary and the share `coi` of it at 1. An ordered beta
#' cuts a logistic variable centred at `logit(mu)`. The response is 0
#' below the cut `xi` and 1 above the cut `xi + kappa`.
#'
#' @param family_name `"zero_one_inflated_beta"` or `"ordbeta"`
#' @param mu Mean of the beta distribution
#' @param pars List holding `zoi` and `coi`, or `xi` and `kappa`
#' @return List of the probabilities `zero`, `one` and `inside`, each
#'   shaped as `mu`
#' @noRd
boundary_beta_masses <- function(family_name, mu, pars) {
  if (family_name == "zero_one_inflated_beta") {
    return(list(zero = pars$zoi * (1 - pars$coi), one = pars$zoi * pars$coi,
                inside = 1 - pars$zoi))
  }
  latent <- stats::qlogis(mu)
  zero <- stats::plogis(pars$xi - latent)
  one <- stats::plogis(pars$xi + pars$kappa - latent, lower.tail = FALSE)
  list(zero = zero, one = one, inside = 1 - zero - one)
}

#' The mean of a beta response on `[0, 1]`
#'
#' @inheritParams boundary_beta_masses
#' @return A matrix shaped as `mu`
#' @noRd
boundary_beta_mean <- function(family_name, mu, pars) {
  mass <- boundary_beta_masses(family_name, mu, pars)
  mass$one + mu * mass$inside
}

#' @noRd
posterior_epred_zero_one_inflated_beta <- function(prep) {
  boundary_beta_mean("zero_one_inflated_beta", prep$dpars$mu, prep$dpars)
}

#' @noRd
posterior_epred_ordbeta <- function(prep) {
  boundary_beta_mean("ordbeta", prep$dpars$mu, prep$dpars)
}

#' @noRd
posterior_epred_zero_inflated_asym_laplace <- function(prep) {
  posterior_epred_asym_laplace(prep) * (1 - prep$dpars$zi)
}

# --- Hurdle families ---

# A hurdle mean divides the base mean by the base's probability of a
# nonzero count. brms writes that probability as `1 - P(0)`, which
# rounds to zero when `mu` is below about 1e-16 and makes the mean
# infinite. `-expm1()` keeps its precision there and gives the brms
# value elsewhere.

#' @noRd
posterior_epred_hurdle_poisson <- function(prep) {
  with(prep$dpars, mu / -expm1(-mu) * (1 - hu))
}

#' @noRd
posterior_epred_hurdle_negbinomial <- function(prep) {
  # P(0) = (shape / (mu + shape))^shape = exp(-shape * log1p(mu / shape))
  with(prep$dpars,
       mu / -expm1(-shape * log1p(mu / shape)) * (1 - hu))
}

#' @noRd
posterior_epred_hurdle_gamma <- function(prep) {
  with(prep$dpars, mu * (1 - hu))
}

#' @noRd
posterior_epred_hurdle_lognormal <- function(prep) {
  with(prep$dpars, exp(mu + sigma^2 / 2) * (1 - hu))
}

# --- Distribution mean helper functions ---

#' Mean of discrete Weibull distribution
#'
#' Computes E\[Y\] for discrete Weibull via truncated series summation.
#' Based on brms implementation by Paul-Christian Buerkner.
#'
#' @param mu Location parameter in unit interval
#' @param shape Positive shape parameter
#' @param M Maximum series terms to evaluate
#' @param thres Convergence threshold
#' @return Matrix of expected values matching input dimensions
#' @noRd
mean_discrete_weibull <- function(mu, shape, M = 1000, thres = 0.001) {
  opt_M <- ceiling(max((log(thres) / log(mu))^(1 / shape)))
  if (opt_M <= M) {
    M <- opt_M
  } else {
    warn_once(
      c("Approximating the mean of discrete_weibull may be inaccurate.",
        "i" = "Series did not converge within M terms."),
      "mean_discrete_weibull_convergence"
    )
  }
  out <- 0
  for (y in seq_len(M)) {
    out <- out + mu^y^shape
  }
  out
}

# --- Families requiring helper functions ---

#' @noRd
posterior_epred_discrete_weibull <- function(prep) {
  mean_discrete_weibull(prep$dpars$mu, prep$dpars$shape)
}

#' @noRd
posterior_epred_com_poisson <- function(prep) {
  mean_com_poisson(prep$dpars$mu, prep$dpars$shape)
}

# ============================================================================
# Ordinal Family Support
# ============================================================================
# The predictive distribution of the ordinal families: cumulative,
# sratio, cratio, acat and hurdle_cumulative.
#
# Adapted from brms package (Buerkner, 2017) with modifications for mvgam.
# Original author: Paul-Christian Buerkner (brms package)
# ============================================================================

#' Whether a family models an ordered categorical response
#'
#' brms marks each of its ordinal families with the special
#' `"ordinal"`: cumulative, sratio, cratio, acat and
#' hurdle_cumulative. Checking the mark includes the hurdle variant.
#'
#' @param family A family object, or `NULL`
#' @return A single logical
#' @noRd
is_ordinal_family <- function(family) {
  checkmate::assert_multi_class(
    family, c("family", "brmsfamily"), null.ok = TRUE
  )
  "ordinal" %in% family$specials
}


#' Expectation of a function of the ordered level under an ordinal epred
#'
#' An ordinal epred holds a probability for each category. A summary on
#' the response scale is an expectation over the ordered levels. Each
#' category's level is its name on the third margin. That name is the
#' value `posterior_predict()` draws: `1..K`, with `0` for the hurdle
#' category of `hurdle_cumulative()`. Every ordinal summary is then on the
#' scale of the draws themselves.
#'
#' @param epred Array ``\\[ndraws x nobs x ncat\\]`` of category
#'   probabilities, its third margin named by level
#' @param f Function applied to the level before averaging
#' @return Numeric matrix ``\\[ndraws x nobs\\]``
#'
#' @noRd
ordinal_category_moment <- function(epred, f) {
  checkmate::assert_array(epred, mode = "numeric", d = 3L)
  levels <- ordinal_levels(epred)
  out <- matrix(0, nrow = dim(epred)[1L], ncol = dim(epred)[2L])
  for (k in seq_along(levels)) {
    out <- out + f(levels[k]) * epred[, , k]
  }
  out
}


#' The ordered level that each category of an ordinal epred represents
#'
#' @param probs Array ``\\[ndraws x nobs x ncat\\]`` of category
#'   probabilities, its third margin named by level
#' @return Integer vector of length `ncat`
#' @noRd
ordinal_levels <- function(probs) {
  levels <- dimnames(probs)[[3L]]
  checkmate::assert_character(levels, len = dim(probs)[3L],
                              any.missing = FALSE)
  as.integer(levels)
}


#' Expected ordered level under an ordinal epred
#'
#' @param epred Array ``\\[ndraws x nobs x ncat\\]`` of category
#'   probabilities, its third margin named by level
#' @return Numeric matrix ``\\[ndraws x nobs\\]`` of expected levels
#'
#' @noRd
ordinal_category_mean <- function(epred) {
  ordinal_category_moment(epred, function(k) k)
}


#' Conditional variance of an ordinal response
#'
#' `E[k^2] - E[k]^2` over the ordered levels, which is the variance of
#' the category `posterior_predict()` draws.
#'
#' @param epred Array ``\\[ndraws x nobs x ncat\\]`` of category
#'   probabilities
#' @return Numeric matrix ``\\[ndraws x nobs\\]`` of variances
#'
#' @noRd
ordinal_category_variance <- function(epred) {
  ordinal_category_moment(epred, function(k) k^2) -
    ordinal_category_mean(epred)^2
}


#' Ordinal thresholds on the scale of mvgam's linear predictor
#'
#' brms centres the design before sampling. The sampled `Intercept[k]`
#' cuts a predictor built from the centred columns. The predictor mvgam
#' builds after fitting uses the uncentred design, as brms's own
#' predictions do. The thresholds that cut it are the `b_Intercept[k]`
#' that brms writes in generated quantities. The two differ by the slopes
#' times the covariate means. Using the first set shifts every category
#' probability by that much. A response of a model with several responses
#' uses its own, `b_<resp>_Intercept[k]`. Thresholds that vary by group,
#' `thres(gr = g)`, come as one set per group, `b_Intercept_<g>[k]`, in
#' the order brms numbers the groups.
#'
#' @param object A fitted `mvgam` object
#' @param draw_ids Draws the predictor was taken at, or `NULL` for all
#' @param resp The response's key, or `NULL`
#' @return List of `[ndraws x nthres]` matrices, one per set of
#'   thresholds, each in increasing index
#' @noRd
ordinal_thresholds <- function(object, draw_ids = NULL, resp = NULL) {
  checkmate::assert_class(object, "mvgam")
  sfx <- response_suffix(object, resp)
  prefix <- paste0("b", sfx, "_Intercept")
  n_sets <- object$standata[[paste0("ngrthres", sfx)]]
  sets <- if (is.null(n_sets)) prefix else {
    paste0(prefix, "_", seq_len(n_sets))
  }
  # One count per set of thresholds
  nthres <- sdata_entry(object$standata, paste0("nthres", sfx))
  draws <- as_plain_matrix(fit_draws(object$fit, sets))
  Map(function(set, n) {
    thres <- draw_columns(draws, paste0(set, "[", seq_len(n), "]"))
    subset_draws_rows(thres, draw_ids = draw_ids)
  }, sets, nthres, USE.NAMES = FALSE)
}


#' Category probabilities of an ordinal response
#'
#' The category probabilities of an ordinal family's predictive
#' distribution. `posterior_epred()` reports them. `log_lik()` takes the
#' observed category's probability from them. `posterior_predict()` draws
#' a category from them. `disc` and `hu` (for the hurdle variant) come
#' from `resolve_family_pars()`. That function takes a sampled parameter
#' from the draws and rebuilds a modelled one from its own formula. brms
#' fixes `disc` at one unless it is given a formula. A modelled `disc` is
#' a local of the model block and leaves no draw. The posterior holds no
#' value for it. Its fallback is one.
#'
#' @param object A fitted `mvgam` object
#' @param linpred `[ndraws x nobs]` link-scale predictor of `mu`
#' @param family The response's ordinal family
#' @param draw_ids Draws `linpred` was taken at, or `NULL` for all
#' @param newdata Data `linpred` was built for
#' @param resp The response's key, or `NULL`
#' @param re_formula,allow_new_levels,sample_new_levels The group-level
#'   settings `linpred` was built with, which a category-specific
#'   group-level term's threshold shifts take as well
#' @return Array `[ndraws x nobs x ncat]`, as `ordinal_probs()` gives
#' @noRd
ordinal_category_probs <- function(object, linpred, family,
                                   draw_ids = NULL, newdata = NULL,
                                   resp = NULL, re_formula = NULL,
                                   allow_new_levels = FALSE,
                                   sample_new_levels = "uncertainty") {
  ordinal_probs_map(
    object, family, draw_ids, newdata, resp, dim(linpred),
    re_formula = re_formula, allow_new_levels = allow_new_levels,
    sample_new_levels = sample_new_levels
  )(linpred)
}


#' Category probabilities of an ordinal response, as a function of its
#' predictor
#'
#' The thresholds, `disc`, `hu`, the shift the category-specific terms
#' give each threshold and the set of thresholds each row takes are
#' resolved once.
#'
#' @inheritParams ordinal_category_probs
#' @param dims `c(ndraws, nobs)` of the predictors the map takes
#' @return A function of one `[ndraws x nobs]` predictor of `mu` and a
#'   threshold shift, by default the fit's own, giving what
#'   `ordinal_probs()` gives
#' @noRd
ordinal_probs_map <- function(object, family, draw_ids, newdata, resp,
                              dims, re_formula = NULL,
                              allow_new_levels = FALSE,
                              sample_new_levels = "uncertainty") {
  pars <- resolve_family_pars(
    object,
    dpar_names = setdiff(family$dpars, "mu"),
    ndraws = dims[1L],
    nobs = dims[2L],
    draw_ids = draw_ids,
    newdata = newdata,
    resp = resp,
    re_formula = re_formula,
    allow_new_levels = allow_new_levels,
    sample_new_levels = sample_new_levels
  )
  sets <- ordinal_thresholds(object, draw_ids = draw_ids, resp = resp)
  prepared <- ordinal_threshold_prep(
    object, prediction_frame(object, newdata), resp = resp,
    draw_ids = draw_ids, re_formula = re_formula,
    allow_new_levels = allow_new_levels,
    sample_new_levels = sample_new_levels
  )
  shifts <- threshold_shifts_of(prepared)
  fitted_shift <- if (length(shifts)) Reduce(`+`, shifts)
  row_sets <- threshold_row_sets(prepared, length(sets), dims[2L])
  function(linpred, shift = fitted_shift) {
    ordinal_group_probs(eta = linpred, sets = sets, row_sets = row_sets,
                        family = family, disc = pars$disc, hu = pars$hu,
                        shift = shift)
  }
}


#' Category probabilities from an ordinal predictor
#'
#' Adapted from brms. Each threshold is set against the predictor.
#' Families that brms marks `"thres_minus_eta"` use
#' `disc * (thres - eta)`. Families marked `"eta_minus_thres"` use
#' `disc * (eta - thres)`. The family's inverse link then turns the result
#' into category probabilities. A family that brms marks `"extra_cat"` is
#' the hurdle variant. It puts its hurdle probability on a category of its
#' own, placed before the ordered categories. Those categories are scaled
#' by `1 - hu`.
#'
#' @param eta `[ndraws x nobs]` predictor of `mu`
#' @param thres `[ndraws x nthres]` thresholds
#' @param family An ordinal brms family
#' @param disc `[ndraws x nobs]` discrimination, or `NULL` for brms's
#'   fixed value of one
#' @param hu `[ndraws x nobs]` hurdle probability, used only by a family
#'   marked `"extra_cat"`
#' @param shift `[ndraws x nobs x nthres]` shift of each threshold by
#'   the category-specific terms, subtracted as brms subtracts `mucs`,
#'   or `NULL` for none
#' @return Array `[ndraws x nobs x ncat]` whose third margin is named by
#'   the ordered level each category represents: `1..K`, with `0` first
#'   for the hurdle category
#' @noRd
ordinal_probs <- function(eta, thres, family, disc = NULL, hu = NULL,
                          shift = NULL) {
  checkmate::assert_matrix(eta, mode = "numeric")
  ndraws <- nrow(eta)
  nobs <- ncol(eta)
  checkmate::assert_matrix(thres, mode = "numeric", nrows = ndraws,
                           min.cols = 1L)
  nthres <- ncol(thres)
  if (is.null(disc)) {
    disc <- matrix(1, nrow = ndraws, ncol = nobs)
  }
  checkmate::assert_matrix(disc, nrows = ndraws, ncols = nobs)

  # One cell per draw, observation and threshold
  eta3 <- array(eta, c(ndraws, nobs, nthres))
  thres3 <- aperm(array(thres, c(ndraws, nthres, nobs)), c(1L, 3L, 2L))
  if (!is.null(shift)) {
    checkmate::assert_array(shift, d = 3L)
    checkmate::assert_true(identical(dim(shift), dim(thres3)))
    thres3 <- thres3 - shift
  }
  offset <- if ("eta_minus_thres" %in% family$specials) {
    eta3 - thres3
  } else {
    thres3 - eta3
  }
  x <- array(disc, c(ndraws, nobs, nthres)) * offset
  probs <- switch(
    resolve_family_name(family),
    sratio = inv_link_sratio(x, family$link),
    cratio = inv_link_cratio(x, family$link),
    acat = inv_link_acat(x, family$link),
    inv_link_cumulative(x, family$link)
  )
  if ("extra_cat" %in% family$specials) {
    checkmate::assert_matrix(hu, nrows = ndraws, ncols = nobs)
    probs <- bind_slices(hu, probs * as.vector(1 - hu))
  }
  dimnames(probs) <- list(NULL, NULL, ordinal_level_values(nthres, family))
  probs
}


#' The ordered level each category of an ordinal family represents
#'
#' @param nthres Number of thresholds
#' @param family An ordinal brms family
#' @return Integer vector `1..(nthres + 1)`, with `0` first for the
#'   hurdle category of a family marked `"extra_cat"`
#' @noRd
ordinal_level_values <- function(nthres, family) {
  checkmate::assert_count(nthres, positive = TRUE)
  levels <- seq_len(nthres + 1L)
  if ("extra_cat" %in% family$specials) c(0L, levels) else levels
}


#' Category probabilities of rows whose thresholds come in sets
#'
#' `thres(gr = g)` gives each group its own thresholds, possibly a
#' different number of them. Each row takes its group's set. The
#' categories a group lacks hold probability zero, as
#' `brms:::posterior_epred_ordinal()` sets them under every link but
#' the identity.
#'
#' @inheritParams ordinal_probs
#' @param sets List of `[ndraws x nthres]` threshold matrices, as
#'   `ordinal_thresholds()` gives
#' @param row_sets The set each row takes, as `threshold_row_sets()`
#'   gives
#' @return Array `[ndraws x nobs x ncat]`, `ncat` the widest set's
#' @noRd
ordinal_group_probs <- function(eta, sets, row_sets, family, disc = NULL,
                                hu = NULL, shift = NULL) {
  checkmate::assert_list(sets, types = "matrix", min.len = 1L)
  if (length(sets) == 1L) {
    return(ordinal_probs(eta, sets[[1L]], family, disc, hu, shift))
  }
  checkmate::assert_integerish(row_sets, len = ncol(eta), lower = 1L,
                               upper = length(sets), any.missing = FALSE)
  # brms refuses category-specific terms with thresholds that vary by
  # group
  checkmate::assert_null(shift)
  levels <- ordinal_level_values(max(vapply(sets, ncol, integer(1L))),
                                 family)
  out <- array(0, c(nrow(eta), ncol(eta), length(levels)),
               dimnames = list(NULL, NULL, levels))
  rows_of <- function(m, rows) if (!is.null(m)) m[, rows, drop = FALSE]
  for (g in unique(row_sets)) {
    rows <- which(row_sets == g)
    probs <- ordinal_probs(
      eta[, rows, drop = FALSE], sets[[g]], family,
      disc = rows_of(disc, rows), hu = rows_of(hu, rows)
    )
    out[, rows, seq_len(dim(probs)[3L])] <- probs
  }
  out
}


#' The cell of each observed level in an array of category probabilities
#'
#' @param probs Category probabilities from `ordinal_category_probs()`
#' @param y Observed ordered levels, `NA` where a row was not measured
#' @return Index matrix of `[draw, observation, category]` rows, one per
#'   draw and observation, draw fastest. A missing `y` gives an `NA`
#'   category.
#' @noRd
ordinal_cells <- function(probs, y) {
  levels <- ordinal_levels(probs)
  category <- match(y, levels)
  unknown <- !is.na(y) & is.na(category)
  if (any(unknown)) {
    stop(insight::format_error(c(
      "An ordinal response has a value outside its levels.",
      x = paste0("Found: ", paste(unique(y[unknown]), collapse = ", "),
                 "."),
      i = paste0("The levels are ", paste(levels, collapse = ", "), ".")
    )), call. = FALSE)
  }
  ndraws <- dim(probs)[1L]
  nobs <- dim(probs)[2L]
  cbind(
    rep(seq_len(ndraws), nobs),
    rep(seq_len(nobs), each = ndraws),
    rep(category, each = ndraws)
  )
}


#' Log density of each observed ordered level
#'
#' @inheritParams ordinal_cells
#' @return `[ndraws x nobs]` matrix, `NA` in a column whose `y` is
#'   missing
#' @noRd
ordinal_log_lik <- function(probs, y) {
  matrix(log(probs[ordinal_cells(probs, y)]), nrow = dim(probs)[1L])
}


#' The interval of the predictive distribution each observed level fills
#'
#' `P(Y < y)` and `P(Y <= y)` per draw, the bounds the Dunn-Smyth
#' randomised quantile residual draws between.
#'
#' @inheritParams ordinal_cells
#' @return List of `[ndraws x nobs]` matrices `lower` and `upper`, `NA`
#'   in a column whose `y` is missing
#' @noRd
ordinal_pit_bounds <- function(probs, y) {
  cells <- ordinal_cells(probs, y)
  below <- aperm(apply(probs, c(1L, 2L), cumsum), c(2L, 3L, 1L))
  ndraws <- dim(probs)[1L]
  upper <- matrix(below[cells], nrow = ndraws)
  list(lower = upper - matrix(probs[cells], nrow = ndraws), upper = upper)
}


#' Draw ordered levels from category probabilities
#'
#' @param probs Category probabilities from `ordinal_category_probs()`
#' @return `[ndraws x nobs]` integer matrix of levels
#' @noRd
ordinal_draws <- function(probs) {
  levels <- ordinal_levels(probs)
  ndraws <- dim(probs)[1L]
  nobs <- dim(probs)[2L]
  u <- matrix(stats::runif(ndraws * nobs), nrow = ndraws, ncol = nobs)
  category <- matrix(1L, nrow = ndraws, ncol = nobs)
  below <- matrix(0, nrow = ndraws, ncol = nobs)
  for (k in seq_len(length(levels) - 1L)) {
    below <- below + probs[, , k]
    category <- category + (u > below)
  }
  matrix(levels[category], nrow = ndraws, ncol = nobs)
}


# --- Ordinal link inverses, adapted from brms::distributions.R ---
# Each takes `x`, an array `[ndraws x nobs x nthres]` of the threshold
# offsets that `ordinal_probs()` forms and checks. It returns
# `[ndraws x nobs x ncat]` category probabilities.

#' Inverse Link for Cumulative Models
#'
#' `P(Y <= k) = F(x_k)`, differenced into category probabilities.
#'
#' @param x Array `[ndraws x nobs x nthres]` of threshold offsets
#' @param link Name of the family's link
#' @return Array `[ndraws x nobs x ncat]` of category probabilities
#' @noRd
inv_link_cumulative <- function(x, link) {
  x <- inv_link(x, link)
  bind_slices(x, category_slab(x, 1)) - bind_slices(category_slab(x, 0), x)
}

#' Inverse Link for Sequential Ratio Models
#'
#' `P(Y = k | Y >= k) = F(x_k)`.
#'
#' @inheritParams inv_link_cumulative
#' @return Array `[ndraws x nobs x ncat]` of category probabilities
#' @noRd
inv_link_sratio <- function(x, link) {
  x <- inv_link(x, link)
  ones <- category_slab(x, 1)
  bind_slices(x, ones) * bind_slices(ones, cumprod_thresholds(1 - x))
}

#' Inverse Link for Continuation Ratio Models
#'
#' `P(Y > k | Y >= k) = F(x_k)`.
#'
#' @inheritParams inv_link_cumulative
#' @return Array `[ndraws x nobs x ncat]` of category probabilities
#' @noRd
inv_link_cratio <- function(x, link) {
  x <- inv_link(x, link)
  ones <- category_slab(x, 1)
  bind_slices(1 - x, ones) * bind_slices(ones, cumprod_thresholds(x))
}

#' Inverse Link for Adjacent Category Models
#'
#' `P(Y = k + 1 | Y in {k, k + 1}) = F(x_k)`. Under the logit link the
#' odds of each step are `exp(x_k)`.
#'
#' @inheritParams inv_link_cumulative
#' @return Array `[ndraws x nobs x ncat]` of category probabilities
#' @noRd
inv_link_acat <- function(x, link) {
  ones <- category_slab(x, 1)
  out <- if (link == "logit") {
    bind_slices(ones, cumprod_thresholds(exp(x)))
  } else {
    x <- inv_link(x, link)
    rev_k <- rev(seq_len(dim(x)[3L]))
    later <- cumprod_thresholds(1 - x[, , rev_k, drop = FALSE])
    bind_slices(ones, cumprod_thresholds(x)) *
      bind_slices(later[, , rev_k, drop = FALSE], ones)
  }
  out / array(rowSums(out, dims = 2L), dim(out))
}

#' Cumulative products along the threshold margin
#'
#' @param x Array `[ndraws x nobs x nthres]`
#' @return Array of the same dimensions
#' @noRd
cumprod_thresholds <- function(x) {
  d <- dim(x)
  out <- apply(x, c(1L, 2L), cumprod)
  aperm(array(out, c(d[3L], d[1L], d[2L])), c(2L, 3L, 1L))
}

#' A single category of one value, shaped to bind to `x`
#'
#' @param x Array `[ndraws x nobs x nthres]`
#' @param value Numeric value of every cell
#' @return Array `[ndraws x nobs x 1]`
#' @noRd
category_slab <- function(x, value) {
  array(value, c(dim(x)[1:2], 1L))
}
