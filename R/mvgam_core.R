# ==============================================================================
# mvgam core: model fitting and multiple imputation
# ==============================================================================
# `mvgam()` fits one data frame, or a list of imputed frames through
# `fit_imputations()`. It returns an `mvgam` object for the post-fit
# methods.

#' Arguments of mvgam 1.x that 2.0 refuses
#'
#' Each is paired with the 2.0 spelling of the same request. Every one
#' names a modelling choice. Left in `...` it would reach brms, which
#' drops what it does not recognise and fits a different model.
#'
#' @noRd
mvgam_removed_args <- c(
  share_obs_params = paste0(
    "a distributional formula such as 'bf(y ~ x, sigma ~ series)' ",
    "gives each series its own family parameters"
  ),
  trend_model = paste0(
    "trend constructors are written inside 'trend_formula', as in ",
    "'trend_formula = ~ AR(p = 1)'"
  ),
  trend_knots = paste0(
    "knot values are named by covariate in 'knots', one argument ",
    "for the whole model"
  ),
  use_lv = paste0(
    "a dynamic factor model is requested with 'n_lv' on the trend ",
    "constructor, as in 'trend_formula = ~ AR(p = 1, n_lv = 3)'"
  ),
  trend_map = paste0(
    "the map of series onto latent processes is given on the trend ",
    "constructor, as in 'trend_formula = ~ AR(p = 1, trend_map = Z)'"
  ),
  noncentred = paste0(
    "the states are non-centred by default. 'centred' on the trend ",
    "constructor samples them centred, as in ",
    "'trend_formula = ~ RW(centred = TRUE)'"
  ),
  prior_simulation = "use 'sample_prior = \"only\"'",
  return_model_data = "use 'standata()' on the fitted model",
  save_all_pars = paste0(
    "the parameters a fit keeps are chosen with 'save_pars', as in ",
    "'save_pars = brms::save_pars(all = TRUE)'"
  ),
  parallel = "'cores' sets how many chains run in parallel",
  sparse = paste0(
    "a sparse design matrix is requested on the formula, as in ",
    "'bf(y ~ x, sparse = TRUE)'"
  ),
  stan_funs = paste0(
    "extra Stan code is supplied through 'stanvars', as in ",
    "'stanvars = brms::stanvar(scode = ..., block = \"functions\")'"
  )
)

#' The NUTS settings both backends take under one spelling
#'
#' rstan takes them inside `control`. The cmdstanr path flattens
#' `control` into `model$sample()`, which declares each of these as a
#' formal.
#'
#' @noRd
mvgam_nuts_control_args <- c(
  "adapt_delta", "max_treedepth", "adapt_engaged", "metric", "stepsize"
)

#' The fit settings `mvgam_single()` takes from its dots
#'
#' `mvgam_single()` passes them to `fit_model()` by name. With the code
#' generator's formals and the NUTS settings, they are the dots
#' withheld from the sampler.
#'
#' @noRd
mvgam_fit_settings <- c(
  "algorithm", "iter", "warmup", "thin", "chains", "cores", "threads",
  "opencl", "init", "seed", "control", "silent", "future",
  "cpp_options", "stanc_options"
)

#' Move bare NUTS settings into `control`
#'
#' rstan takes the NUTS settings only inside `control`. A bare
#' `adapt_delta = 0.99` would sample at the default delta of 0.8. The
#' bare spelling moves into `control`, which both backends accept and
#' `control_params()` reports.
#'
#' @param dots List of the call's dots
#' @param control List of sampler control settings, or `NULL`
#' @return The control list with the bare settings added
#' @noRd
lift_sampler_control <- function(dots, control = NULL) {
  checkmate::assert_list(dots)
  checkmate::assert_list(control, null.ok = TRUE)
  bare <- intersect(names(dots), mvgam_nuts_control_args)
  if (!length(bare)) {
    return(control)
  }
  clash <- intersect(bare, names(control))
  if (length(clash)) {
    stop(insight::format_error(c(
      "Sampler settings were given twice.",
      x = paste0(
        "Given both as arguments and inside 'control': ",
        paste0("'", clash, "'", collapse = ", "), "."
      ),
      i = "Keep one spelling."
    )), call. = FALSE)
  }
  c(control, dots[bare])
}

#' Refuse arguments mvgam 2.0 removed
#'
#' Every entry point that reaches the code generator calls this on its
#' dots. A removed argument is named where it is written. In `...` it
#' would pass to brms without effect.
#'
#' @param dots List of the call's dots
#' @param fn Name of the calling function, for the message
#' @param removed Named character vector of removed arguments and their
#'   replacements
#' @return `NULL`, invisibly, or an error
#' @noRd
reject_removed_args <- function(dots, fn = "mvgam",
                                removed = mvgam_removed_args) {
  checkmate::assert_list(dots)
  checkmate::assert_string(fn, min.chars = 1)
  checkmate::assert_character(removed, names = "named")
  found <- intersect(names(removed), names(dots))
  if (!length(found)) {
    return(invisible(NULL))
  }
  stop(insight::format_error(c(
    paste0("'", fn, "()' no longer takes ",
           paste0("'", found, "'", collapse = ", "), "."),
    x = cli::format_inline(
      "{cli::qty(found)}{?This argument was/These arguments were} ",
      "removed in mvgam 2.0."
    ),
    stats::setNames(
      paste0("'", found, "': ", removed[found], "."),
      rep("i", length(found))
    )
  )), call. = FALSE)
}

#' The dots `mvgam_single()` consumes itself
#'
#' The code generator's formals, the fit settings and the NUTS
#' settings. `mvgam_single()` passes every other name to the sampler.
#'
#' @return Character vector of argument names
#' @noRd
mvgam_consumed_args <- function() {
  c(names(formals(build_stan_components)), mvgam_fit_settings,
    mvgam_nuts_control_args)
}

#' The argument names a model-building call takes
#'
#' mvgam's own and both samplers'. `mvgam()`, `stancode()` and
#' `standata()` refuse any other name in `...` before code generation.
#' A misspelt `familly` would otherwise reach the sampler only after the
#' model compiled. `samples` and `burnin` are the deprecated names
#' `mvgam()` translates. `n_lv` passes here. `refuse_top_level_n_lv()`
#' refuses it later with the trend constructor that takes it.
#'
#' @return Character vector of argument names
#' @noRd
mvgam_dots_args <- function() {
  setdiff(unique(c(
    names(formals(mvgam)), mvgam_consumed_args(), "priors", "samples",
    "burnin", "n_lv", sampler_arg_names()
  )), "...")
}

#' Translate the deprecated `samples` / `burnin` pair to `iter` / `warmup`
#'
#' `samples` counts post-warmup draws and `burnin` warmup draws. The
#' backends take `iter`, the total iterations, and `warmup`. In `...`
#' the deprecated names would reach no consumer. Every fit would then
#' take cmdstanr's `iter = 2000, warmup = 1000` default. `mvgam()`
#' calls this before dispatching.
#'
#' A user supplying both pairs on one call is refused. They set the
#' same sampler budget.
#'
#' `mvgam_use_alias()` (R/mvgam_model_helpers.R) handles a
#' single-argument alias that maps one name to another without
#' arithmetic. This pair needs arithmetic (`iter = samples + burnin`,
#' `warmup = burnin`).
#'
#' @param dots List of the call's dots
#' @return `dots` with `iter` and `warmup` set from the deprecated names
#'   (each 1000 when only one of the pair was given) and those names
#'   removed. The attribute `translated` is `TRUE` when a deprecated
#'   name was present. The caller then dispatches again with the new
#'   names.
#' @noRd
translate_samples_burnin <- function(dots) {
  checkmate::assert_list(dots)
  has_deprecated <- any(c("samples", "burnin") %in% names(dots))
  if (!has_deprecated) {
    attr(dots, "translated") <- FALSE
    return(dots)
  }
  if (any(c("iter", "warmup") %in% names(dots))) {
    stop(insight::format_error(c(
      "Do not mix 'samples'/'burnin' with 'iter'/'warmup'.",
      x = "'samples'/'burnin' and 'iter'/'warmup' set the same budget.",
      i = paste0(
        "'samples' and 'burnin' are deprecated in favour of 'iter' and ",
        "'warmup'."
      )
    )), call. = FALSE)
  }
  warn_once(
    c(
      "mvgam(): 'samples' and 'burnin' are deprecated.",
      i = paste0(
        "Use 'iter' (total iterations, warmup + post-warmup) and ",
        "'warmup' instead."
      )
    ),
    "mvgam_samples_burnin_deprecated"
  )
  samples <- dots$samples %||% 1000L
  burnin <- dots$burnin %||% 1000L
  dots$iter <- samples + burnin
  dots$warmup <- burnin
  dots$samples <- NULL
  dots$burnin <- NULL
  attr(dots, "translated") <- TRUE
  dots
}

#' The `mvgam()` formals a per-imputation fit needs
#'
#' A forwarding call reaches a formal only by name. The call itself
#' supplies `data` and `combine`. Everything a user passes through
#' `...` travels on its own. `tests/testthat/test-mvgam-core.R`
#' asserts this covers every formal the single-dataset path uses.
#'
#' @noRd
mvgam_imputation_forwarded <- c(
  "formula", "trend_formula", "newdata", "loadings_prior",
  "backend", "family", "threads", "save_pars", "run_model"
)


#' Fit a Bayesian multivariate state-space model
#'
#' @description
#' Fits a state-space model in Stan. Each observation follows the
#' observation `family`. On the link scale its mean is the sum of the
#' effects in `formula` and a latent trend \eqn{z_{t,s}} for series
#' \eqn{s} at time \eqn{t}. The data never record the trend directly.
#' `trend_formula` names how it moves from one time to the next, through
#' a trend constructor such as `AR()`. It also takes predictors of the
#' trend. With an `AR(p = 1)` trend:
#' \deqn{g(\mu_{t,s}) = \eta_{t,s} + \eta^{(z)}_{t,s} + z_{t,s},
#'   \qquad z_{t,s} = \phi_s z_{t-1,s} + \epsilon_{t,s}}
#' Here \eqn{g} is the link, \eqn{\eta} the predictor from `formula`,
#' \eqn{\eta^{(z)}} the predictor from `trend_formula` and
#' \eqn{\epsilon} the trend's innovation at each time. The
#' `r mvgam_article("mvgam_overview", "overview article")` walks through
#' a full analysis.
#'
#' @param formula The observation model formula, in brms syntax:
#'   smooths `s()` and `t2()`, `gp()`, varying intercepts and slopes,
#'   `mm()`, `mo()`, `me()`, `mi()`, distributional and non-linear
#'   sub-formulas and `offset()`. A response leaves rows out by holding
#'   `NA` there. `y | se(sey)` takes `sey` as each observation's known
#'   standard error, for the gaussian, Student t and skew-normal
#'   families. `se(sey)` alone fixes the residual SD at zero.
#'   `se(sey, sigma = TRUE)` also estimates a residual SD, whose square
#'   adds to `sey^2`. Predictions, residuals and log-likelihoods use
#'   `sey` in the scale. A `newdata` frame needs the column.
#'   `y | rate(n)` scales the mean of a Poisson, negative binomial or
#'   geometric count by an exposure `n`, as brms does. A row with a
#'   missing response may also lack its addition terms, such as
#'   `se()`, `trials()` or `rate()`. Its predictive draws are `NA`.
#'   [mvgam_formula()] lists the terms each formula refuses.
#'   `gp()` takes the approximate Hilbert-space form (`gp(x, k = 20)`)
#'   or the exact form (`gp(x)`, no `k`), under any brms kernel. An
#'   exact term predicts at new covariate values by conditioning on its
#'   fitted values, as brms does. Its cost grows with the cube of the
#'   number of unique values.
#' @param trend_formula A one-sided formula for the latent process:
#'   a trend constructor such as `AR()` with any predictors of the
#'   latent state. Write [lv_axis()] in a term to vary its effect by
#'   latent factor, or by series in a model without factors, as in
#'   `~ x:lv_axis() + AR()`. A formula built with [bquote()], such as
#'   `bquote(~ s(x, k = .(k)) + AR())`, also works.
#' @param data Data frame in long format, one row per series and time.
#'   Rows may repeat a time, such as several surveys on one day. They
#'   share the latent state there.
#'   A model with a trend needs a numeric `time` column and a factor
#'   `series` column, or the columns a trend constructor names through
#'   its `time` and `series` arguments. [mvgam_data()] checks a frame
#'   against a family before fitting. A list of multiply imputed data
#'   frames, or a `mids` object from \pkg{mice}, is also accepted.
#'   [mvgam_multiple()] describes the imputation path.
#' @param newdata Optional held-out `data.frame`, stored on the fit
#'   as `object$test_data`. Fitting draws no forecasts. `forecast()`
#'   called without `newdata` forecasts these times, carrying the fitted
#'   latent state forward. `plot(fit, type = "series")` overlays them.
#'   `posterior_predict()` on these data uses the covariate part alone.
#'   The section 'Which prediction function?' of [predict.mvgam()]
#'   compares the two.
#' @param loadings_prior Optional named list giving a structured prior
#'   on the loadings of a factor model, such as species traits or a
#'   phylogeny. Most models leave it `NULL`. The section 'Structured
#'   loadings priors' of [mvgam()] describes its fields.
#' @param backend `"cmdstanr"` or `"rstan"`. Defaults to
#'   `getOption("brms.backend")` when it is set. Otherwise cmdstanr
#'   when it is installed and rstan when it is not.
#' @param combine Logical. With imputed `data`, `TRUE` (default) pools
#'   the imputation fits into one and `FALSE` returns them as a list.
#' @param family A description of the response distribution and link
#'   function, given as a family function, a call to one or its name.
#'   Supports most brms families, including the ordinal families
#'   ([brms::cumulative()], [brms::sratio()], [brms::cratio()],
#'   [brms::acat()]). The brms families needing a separate linear
#'   predictor per response category, [brms::categorical()],
#'   [brms::multinomial()] and [brms::dirichlet()], are refused: use
#'   [categ()], [multi()] and [diri()], which take the categories in
#'   long format and share one latent structure across them. A family
#'   whose mean has to stay positive needs a link that keeps it there
#'   once a trend enters the linear predictor: pair [stats::Gamma()],
#'   [brms::weibull()], [brms::exponential()], [brms::frechet()] and
#'   [stats::inverse.gaussian()] with `link = "log"`. Their default
#'   links leave the mean positive only where the predictor is. A
#'   latent trend is centred near zero and reaches negative values,
#'   where the likelihood is undefined. `mvgam()` warns before
#'   fitting. [brms::lognormal()] is the exception: its `mu` is a
#'   log-scale location that takes any sign.
#'
#'   A family written inside a univariate [brms::bf()] is the model's
#'   family, as in brms. In a multivariate model each response may take
#'   its own family, in which case name it inside that response's
#'   [brms::bf()]: `bf(count ~ x, family = poisson()) + bf(seen ~ x,
#'   family = bernoulli())`. Passing a list of families to this
#'   argument, as [brms::brm()] allows, is not supported; the family
#'   belongs to the response that names it. A single family given here
#'   applies to every response that does not name one of its own.
#'   Closure-unit and multi-response families ([occ()], [nmix()],
#'   [distsamp()], [mvn()], [mvt()], [diri()], [multi()], [categ()])
#'   lay their data out by unit. Each models its response alone and
#'   cannot be one response of a multivariate model.
#' @param threads Positive integer number of threads per chain, or
#'   `NULL` (the default) for none. The model is compiled with
#'   `cpp_options$stan_threads = TRUE`. cmdstanr then samples with
#'   `threads_per_chain = threads`. The closure-unit families
#'   (`nmix()`, `occ()`, `distsamp()`) and the multi-response families
#'   (`diri()`, `mvn()`, `mvt()`, `multi()`, `categ()`) split their likelihood
#'   over units with `reduce_sum`, in about eight chunks. With 50 or more
#'   closure units, `threads = 4` samples about a third faster. Fewer units can
#'   sample slower, the threading overhead outweighing the gain. A
#'   brms family without a `trend_formula` uses the threading brms
#'   writes.
#'
#'   A brms family with a `trend_formula` samples each chain on one
#'   thread whatever `threads` says. The threaded likelihood brms
#'   writes leaves no place to add the trend. Each such fit warns.
#' @param run_model Logical. `FALSE` builds the model without parsing,
#'   compiling or sampling it. The result holds `$stancode`,
#'   `$standata` and the prior table, with `$fit` set to `NULL`.
#'   [stancode.mvgam_formula()], [standata.mvgam_formula()] and
#'   [get_prior.mvgam_formula()] return them. Methods that need draws,
#'   such as `summary()` and `forecast()`, refuse it. A [jsdgam()]
#'   model has no [mvgam_formula()], which makes `run_model = FALSE`
#'   the way to inspect one before fitting. Defaults to `TRUE`.
#' @param save_pars A [brms::save_pars()] object naming which
#'   parameters the posterior keeps. A model is built from working
#'   variables it also reports under another name: the standardised
#'   deviates a group-level block is scaled from, the unscaled
#'   coefficients a shrinkage prior scales, the ordered intercepts a
#'   mixture is identified by. Those are left out by default, as brms
#'   leaves them out. `save_pars(all = TRUE)` keeps every one. `group`
#'   and `latent` keep the per-level deviations and the latent values
#'   of a `me()` covariate or a `mi()` response with known noise.
#'   `manual` names individual parameters to keep.
#' @param ... Further arguments for the model and its sampler.
#'
#'   `prior` takes a `brmsprior` built with [brms::prior()]. Its rows
#'   replace the matching defaults. [get_prior.mvgam_formula()] lists
#'   every class a model takes, with trend classes carrying a `_trend`
#'   suffix. The plural `priors` is accepted as well.
#'
#'   `chains`, `iter`, `warmup`, `thin`, `seed` and `control` reach
#'   Stan as in [brms::brm()]. `chains` defaults to 4, each running
#'   2000 iterations of which the first half are warmup. Results for
#'   publication should use at least four. The examples use two for
#'   speed. If the
#'   sampler reports divergent transitions, refit with
#'   `control = list(adapt_delta = 0.95)` or simplify the model.
#'   [mvgam_diagnostics] describes the checks. `cores` sets how many
#'   chains sample at once. It defaults to `getOption("mc.cores")`
#'   when that option is set and otherwise to one fewer than the
#'   machine's cores, up to `chains`.
#'
#'   `silent` sets how much the fit prints. `0` shows everything,
#'   Stan's own messages included. `1`, the default, shows the
#'   sampler's progress and mvgam's notices. `2` prints warnings alone.
#'
#'   `algorithm` selects how the posterior is explored. It accepts
#'   `"sampling"` (the default), `"meanfield"`, `"fullrank"` or
#'   `"fixed_param"` on either backend, plus `"pathfinder"` and
#'   `"laplace"` when `backend = "cmdstanr"`.
#'
#'   `init` sets the starting values. It accepts `"random"` (the
#'   default), `"0"`, a numeric value, a list or a function. With
#'   `backend = "cmdstanr"` it also accepts `"pathfinder"`. That
#'   keyword runs Stan's Pathfinder approximation on the compiled model
#'   and draws one starting value per chain from it. Sampling then
#'   proceeds as usual from those values. It helps a model whose chains
#'   stall at a poor starting point or fill warmup with divergences. On
#'   a model that already warms up cleanly it adds about a second and
#'   lowers effective samples per second.
#'
#'   With `backend = "cmdstanr"`, `stanc_options = list("O1")` compiles the
#'   program with the Stan compiler's first optimisation level. It rearranges
#'   the gradient's memory and leaves its value unchanged. A model whose
#'   likelihood integrates over distance, as a [distsamp()] hazard-rate fit
#'   does, then takes about a quarter less time per gradient. `cpp_options`
#'   passes C++ compiler options to cmdstanr in the same way.
#'
#'   Five arguments shape the Stan program and reach brms unchanged:
#'   \itemize{
#'     \item `knots` gives knot positions by covariate name, for the
#'       observation and trend formulas alike.
#'     \item `drop_unused_levels` decides whether a factor level with
#'       no observations still takes a coefficient.
#'     \item `sample_prior` takes `"no"`, `"yes"` or `"only"`. Under
#'       `"only"` the observation likelihood drops out and the latent
#'       process keeps its prior. The draws then show what the model
#'       implies before any response is observed.
#'     \item `normalize = FALSE` drops the normalising constants from
#'       the sampling statements. Sampling is faster and the posterior
#'       is unchanged.
#'     \item `save_model` names a file to write the Stan program to.
#'   }
#' @return An object of class `mvgam`.
#'
#' @section Structured loadings priors:
#' A factor trend loads each series on a few latent factors through the
#' matrix `Z`. By default each entry of `Z` takes an independent
#' `student_t(3, 0, 0.5)` prior. The static factors of `ZMVN()` take
#' `std_normal()`, as [jsdgam()] describes. Both scales widen with the
#' responses' spread on their link scale. `loadings_prior` replaces the
#' default with the
#' structured prior of Heaps and Jermyn (2024). Each column of `Z`
#' then follows a multivariate normal whose covariance `Phi` makes
#' similar series load alike. `Phi` is the product of a kernel over
#' series features and one factor `exp(-d / theta)` per distance
#' matrix. The argument requires a `trend_formula` whose trend has
#' latent factors.
#'
#' The list takes these fields:
#' \describe{
#'   \item{`features`}{Per-series features, as a numeric matrix, a data
#'     frame or the name of an element of `data2`. Numeric, integer and
#'     logical columns are z-scored. An ordered factor is z-scored on
#'     its codes. An unordered factor or character column is one-hot
#'     encoded with every level kept (Heaps and Jermyn 2024, Section
#'     6.2). Each encoded column takes its own length-scale.}
#'   \item{`distances`}{Pairwise distance matrices, as the names of
#'     elements of `data2`, a matrix or a named list of matrices. Each is
#'     rescaled to a largest entry of 1.}
#'   \item{`column_shrinkage`}{`"iid"`, the default, shrinks no column.
#'     `"mgp"` shrinks later columns more strongly through the
#'     multiplicative gamma process of Bhattacharya and Dunson (2011),
#'     applied to the shared innovation scale. `AR()`, `RW()` and
#'     `ZMVN()` trends accept it. A `VAR()` trend builds its own
#'     innovation covariance. It takes `"iid"`.}
#'   \item{`mgp_a1`, `mgp_a2`}{The hyperparameters of `"mgp"`, by
#'     default 2 and 4. Heaps and Jermyn used an `mgp_a2` of 3 and 6 in
#'     their two applications. A lower `mgp_a2` shrinks less, for data
#'     that weakly identify the number of active factors.}
#' }
#'
#' Each length-scale takes a `lognormal(0, 1)` prior. Distances are
#' rescaled to a largest entry of 1. A length-scale of 1 then gives a
#' correlation of `exp(-1)` between the two most distant series. Heaps
#' and Jermyn used the wider `lognormal(0, sqrt(10))`. A `prior()` on
#' `theta_features` or `theta_dist_<name>` replaces the default. They
#' rescaled a phylogeny to a root-to-tip distance of 1, which gives a
#' largest pairwise distance of 2. Rescale a distance matrix before
#' fitting to match their scale.
#'
#' The prior applies to the sampled columns of `Z`. The reported
#' loadings `Z_tilde` come from a QR rotation of them. Each column of
#' `Z_tilde` mixes the sampled columns. [shared_variation()] and
#' [residual_cor()] use `Z Z'`, which the rotation leaves unchanged. The
#' Identification section of [trend_constructors] describes the
#' rotation.
#'
#' A `trend_map` with no fixed entries, `NULL` or a matrix of `NA`, is
#' compatible. A `trend_map` that
#' fixes any loading is refused. Its free entries take the default
#' prior of class `Z`, which the structured prior would duplicate.
#'
#' @section Distributed lags:
#' A covariate can act over several past times at once. Store its lagged
#' values as a matrix column of `data`, one column per lag, with a
#' second matrix column holding the lag numbers. A smooth of matrix
#' columns sums over the lags, as in mgcv. Either formula takes one:
#' \itemize{
#'   \item `s(lag, by = temp, k = 4)` has a linear effect of `temp` whose
#'     size varies smoothly with the lag. [conditional_effects.mvgam()]
#'     draws the effect of one lag at a time.
#'   \item `t2(temp, lag, k = c(6, 4))` has a nonlinear effect at each
#'     lag. It replaces mgcv's `te()`, which brms does not take. mgcv
#'     stops with an error when both margins have `k = 3`.
#' }
#' Every row holds the same lags. The part of a `t2()` surface that
#' depends on the lag alone is then a constant, which the intercept
#' duplicates. Give the coefficients a proper prior, such as
#' `prior(normal(0, 1), class = b)`. Interpret the surface through
#' differences between two values of `temp` at one lag, which that
#' constant leaves unchanged. The
#' [distributed lags post](https://ecogambler.netlify.app/blog/distributed-lags-mgcv/)
#' builds the matrices, fits a surface for each species and plots those
#' differences. In `trend_formula`, the lagged values must be the same in
#' every row of a series at one time. `forecast()` needs them in
#' `newdata`.
#'
#' @section Terms used in this documentation:
#' \describe{
#'   \item{Latent trend, latent state}{The unobserved value
#'     \eqn{z_{t,s}} that the trend constructor evolves over time.}
#'   \item{Innovation}{The random change the trend takes at each time
#'     step, \eqn{\epsilon_{t,s}} above. Other texts call it a process
#'     error or a shock. `cor = TRUE` correlates the innovations of
#'     different series.}
#'   \item{Fitted state, covariate part}{The two versions of the trend
#'     a prediction can use. The section 'Which prediction function?'
#'     of [predict.mvgam()] defines them.}
#'   \item{Prior}{A distribution stating which values of a parameter
#'     are plausible before the data are seen.
#'     [get_prior.mvgam_formula()] lists the defaults.}
#'   \item{Posterior draw}{One joint sample of every parameter from the
#'     posterior distribution. Summaries and predictions average over
#'     the draws.}
#'   \item{Hindcast, forecast}{Predictions at the training times and
#'     after them. See [hindcast.mvgam()] and [forecast.mvgam()].}
#'   \item{Closure unit}{A site, or a site in one season, whose true
#'     occupancy or abundance holds across its repeat visits. See
#'     [occ()], [nmix()] and [distsamp()].}
#'   \item{ELPD, Pareto k}{The expected log predictive density scores
#'     predictions of held-out data. Higher is better. A Pareto k
#'     above 0.7 marks an observation whose leave-one-out approximation
#'     is unreliable. See [loo.mvgam()].}
#' }
#'
#' @section Workflow:
#' A typical analysis takes these steps:
#' \enumerate{
#'   \item Check the data with [mvgam_data()].
#'   \item Choose a family ([mvgam_families]) and a trend
#'     ([trend_constructors]). Inspect the default priors with
#'     [get_prior.mvgam_formula()].
#'   \item Fit with `mvgam()`, then check convergence with
#'     [summary.mvgam()] and [mvgam_diagnostics].
#'   \item Check the fit against the data with [pp_check.mvgam()] and
#'     `plot(fit, type = "residuals")`.
#'   \item Interpret effects with [conditional_effects.mvgam()].
#'   \item Forecast with [forecast.mvgam()]. Compare models with
#'     [lfo_cv.mvgam()] or [loo.mvgam()].
#'   \item Report the model with [how_to_cite()] and [methods_md()].
#' }
#'
#' @examples
#' \dontrun{
#' # One count series with a smooth effect of a covariate x and an
#' # AR(1) latent trend, split into training and test times
#' set.seed(2)
#' simdat <- sim_mvgam(family = poisson(), n_timepoints = 100L,
#'                     trend_model = AR(), prop_trend = 0.5)
#' head(simdat$data_train)
#'
#' # The parameters a model takes, with their default priors, before
#' # any fitting. A `prior` argument to mvgam() replaces any of them
#' get_prior(
#'   mvgam_formula(y ~ 1, trend_formula = ~ s(x, k = 5) + AR(p = 1)),
#'   data   = simdat$data_train,
#'   family = poisson()
#' )
#'
#' # An AR(1) latent trend whose mean moves with a smooth of x.
#' # The test data are stored on the fit for forecasting
#' mod <- mvgam(
#'   y ~ 1,
#'   trend_formula = ~ s(x, k = 5) + AR(p = 1),
#'   data          = simdat$data_train,
#'   newdata       = simdat$data_test,
#'   family        = poisson(),
#'   chains        = 2,
#'   silent        = 2
#' )
#' summary(mod)
#'
#' # Do draws from the model resemble the observed counts?
#' pp_check(mod)
#'
#' # The effect of x on the expected count
#' conditional_effects(mod)
#'
#' # Forecasts of the test times, with the held-out counts overlaid
#' plot(forecast(mod))
#'
#' # A methods paragraph with its references
#' how_to_cite(mod)
#'
#' # Survey estimates of three areas, each with a known standard error
#' # se_y. Area 2 went unsurveyed in years 12 to 14, which leaves its
#' # estimates and standard errors missing. se() takes se_y as the
#' # observation error. The AR(1) trend carries each area's mean through
#' # the gap
#' set.seed(3)
#' survey <- expand.grid(time = 1:30,
#'                       series = factor(paste0("area_", 1:3)))
#' state <- unlist(lapply(1:3, function(i) {
#'   as.numeric(arima.sim(list(ar = 0.8), n = 30, sd = 0.3))
#' }))
#' survey$se_y <- runif(nrow(survey), 0.2, 0.6)
#' survey$y <- 5 + state + rnorm(nrow(survey), sd = survey$se_y)
#' gap <- survey$series == "area_2" & survey$time %in% 12:14
#' survey[gap, c("y", "se_y")] <- NA
#' mod_se <- mvgam(
#'   y | se(se_y) ~ 1,
#'   trend_formula = ~ AR(p = 1),
#'   data   = survey,
#'   family = gaussian(),
#'   chains = 2,
#'   silent = 2
#' )
#'
#' # The estimated mean of area 2. Its interval widens through the
#' # unsurveyed years. A noisy estimate pulls the mean only as far as
#' # its standard error allows
#' plot(hindcast(mod_se, type = "expected"), series = 2)
#'
#' # Next: a slope that drifts over time takes `s(time, by = x)` in
#' # `trend_formula`. loo() and lfo_cv() compare models. The articles under
#' # 'See Also' fit many series, factor models and VAR trends
#' }
#'
#' @references
#' Clark, N. J. and Wells, K. (2023). Dynamic Generalized
#' Additive Models for forecasting discrete ecological time
#' series. \emph{Methods in Ecology and Evolution}, 14:771-784.
#' \doi{10.1111/2041-210X.13974}
#'
#' Burkner, P.-C. (2017). brms: An R package for Bayesian
#' multilevel models using Stan. \emph{Journal of Statistical
#' Software}, 80(1):1-28. \doi{10.18637/jss.v080.i01}
#'
#' Wood, S. N. (2017). \emph{Generalized Additive Models: An
#' Introduction with R} (2nd edition). Chapman and Hall/CRC.
#'
#' Heaps, S. E. and Jermyn, I. H. (2024). Structured prior
#' distributions for the covariance matrix in latent factor
#' models. \emph{Statistics and Computing}, 34:143.
#' \doi{10.1007/s11222-024-10454-0}
#'
#' Bhattacharya, A. and Dunson, D. B. (2011). Sparse Bayesian infinite
#' factor models. \emph{Biometrika}, 98(2):291-306.
#' \doi{10.1093/biomet/asr013}
#'
#' Riutort-Mayol, G., Burkner, P.-C., Andersen, M. R., Solin, A.
#' and Vehtari, A. (2023). Practical Hilbert space approximate
#' Bayesian Gaussian processes for probabilistic programming.
#' \emph{Statistics and Computing}, 33:1.
#' \doi{10.1007/s11222-022-10167-2}
#'
#' @seealso [trend_constructors] lists the latent trends.
#'   [mvgam_families] lists the observation families mvgam adds to
#'   those of brms. [how_to_cite()] writes a methods paragraph for a
#'   fitted model. [methods_md()] writes its equations. [jsdgam()] fits
#'   joint species distribution models. The
#'   `r mvgam_article("mvgam_overview", "overview vignette")` introduces
#'   the package. The `r mvgam_article("data", "data vignette")` sets out
#'   the data format. The
#'   `r mvgam_article("forecast_evaluation", "forecast evaluation article")`
#'   scores and compares forecasts. The
#'   `r mvgam_article("mvbf", "multivariate formula article")` fits
#'   several responses at once. The
#'   `r mvgam_article("idm", "integrated distribution model article")`
#'   ties several observation families to one latent process. The
#'   `r mvgam_cheatsheet("mvgam", "cheatsheet")` summarises the main
#'   functions on one page.
#'
#' @family model fitting
#' @export
mvgam <- function(formula, trend_formula = NULL, data = NULL,
                           newdata = NULL,
                           loadings_prior = NULL,
                           backend = default_backend(),
                           combine = TRUE, family = gaussian(),
                           threads = NULL,
                           save_pars = brms::save_pars(),
                           run_model = TRUE, ...) {

  formula <- formula_from_call(formula, parent.frame())
  trend_formula <- formula_from_call(trend_formula, parent.frame())

  # Translate the deprecated `samples` / `burnin` argument pair to
  # the `iter` / `warmup` pair the backends take. See
  # `translate_samples_burnin()` for the mapping.
  dots <- translate_samples_burnin(list(...))
  reject_removed_args(dots)
  refuse_unread_dots(dots, mvgam_dots_args(), "mvgam")
  if (attr(dots, "translated", exact = TRUE)) {
    attr(dots, "translated") <- NULL
    return(do.call(
      mvgam,
      c(
        list(
          formula = formula,
          trend_formula = trend_formula,
          data = data,
          newdata = newdata,
          loadings_prior = loadings_prior,
          backend = backend,
          combine = combine,
          family = family,
          threads = threads,
          save_pars = save_pars,
          run_model = run_model
        ),
        dots
      )
    ))
  }

  local_mvgam_silent(list(...)$silent %||% 1L)
  # This is the last frame that holds the user's symbols. Every step
  # below reaches the pipeline through `do.call()`, which substitutes
  # each argument's value. A call captured deeper would inline the
  # whole data frame and the family object.
  user_call <- match.call()
  # Validation and the Stan build each pass the formula through brms.
  # One scope covers both. A warning brms raises in each pass then
  # shows once.
  warn_once_per_call(mvgam_from_data(
    formula = formula, trend_formula = trend_formula, data = data,
    newdata = newdata, loadings_prior = loadings_prior, backend = backend,
    combine = combine, family = family, threads = threads,
    save_pars = save_pars, run_model = run_model,
    user_call = user_call, ...
  ))
}


#' Validate the data of an `mvgam()` call and fit the model
#'
#' The body of `mvgam()` once its arguments are translated.
#'
#' @inheritParams mvgam
#' @param user_call The call the user made
#' @return What `mvgam()` returns
#' @noRd
mvgam_from_data <- function(formula, trend_formula, data, newdata,
                            loadings_prior, backend, combine,
                            family, threads, save_pars, run_model,
                            user_call, ...) {
  checkmate::assert_class(user_call, "call")
  validate_model_formulas(formula, trend_formula)

  if (inherits(data, "mids")) {
    insight::check_if_installed("mice", reason = "to complete a 'mids' object")
    data <- lapply(seq_len(data$m), function(i) mice::complete(data, i))
  }
  checkmate::assert(
    checkmate::check_data_frame(data),
    checkmate::check_list(data, types = "data.frame"),
    .var.name = "data"
  )
  imputed <- !is.data.frame(data)
  if (imputed) {
    validate_multiple_imputation_datasets(data, trend_formula)
  }
  # The imputations share every column a prediction frame is checked
  # against. The check uses the first.
  newdata <- check_newdata(newdata, if (imputed) data[[1L]] else data,
                           trend_formula)

  # `build_stan_components()` refuses an absent or missing covariate
  # in `data`. `newdata` does not reach it and is checked here. Its
  # responses may be absent, which marks the occasions to forecast.
  if (!is.null(newdata)) {
    resolved <- resolve_observation_family(formula, family)
    validate_model_columns(
      newdata, resolved$formula, resolved$family, trend_formula,
      data2 = list(...)$data2,
      optional = response_columns(resolved$formula),
      context = "newdata"
    )
  }

  # Response-shape guard. brms reports a family's support from
  # `data_response.brmsframe()`, which names neither the column nor
  # the values that broke it. It states only the bound it reached
  # first. Checking here names both and gives the whole constraint.
  validate_response_shapes(data, formula, family)
  if (!is.null(newdata)) {
    # A forecast frame carries an all-NA or absent response, which
    # the check passes over; a value it does carry has to satisfy
    # the family the same way the training response does.
    validate_response_shapes(newdata, formula, family)
  }
  checkmate::assert_string(backend)
  checkmate::assert_flag(combine)
  checkmate::assert_class(save_pars, "save_pars")
  checkmate::assert_flag(run_model)
  # A `threads` that is no thread count is refused before any data
  # check
  thread_count(threads)
  data_name <- call_data_name(user_call)

  # A positive mean under a link that admits zero needs the linear
  # predictor to stay positive. A latent trend does not guarantee it.
  # One notice covers every imputation.
  warn_positive_mean_link_with_trend(formula, family, trend_formula)

  if (imputed) {
    # The formals reach each imputation's fit only by name. Without
    # them every imputation would take the default family.
    forwarded <- mget(mvgam_imputation_forwarded, envir = environment())
    out <- do.call(
      fit_imputations,
      c(
        list(data_list = data, combine = combine, data_name = data_name),
        forwarded,
        list(...)
      )
    )
    if (inherits(out, "mvgam")) {
      out$call <- user_call
    } else {
      out <- lapply(out, function(fit) {
        fit$call <- user_call
        fit
      })
    }
    return(out)
  }

  mvgam_single_args <- list(
    formula = formula,
    trend_formula = trend_formula,
    data = data,
    newdata = newdata,
    loadings_prior = loadings_prior,
    backend = backend,
    family = family,
    data_name = data_name,
    save_pars = save_pars,
    run_model = run_model,
    threads = threads
  )
  mvgam_object <- do.call(mvgam_single, c(mvgam_single_args, list(...)))
  if (inherits(mvgam_object, "mvgam")) {
    mvgam_object$call <- user_call
  }

  return(mvgam_object)
}


#' The name of the data in a model call, as a summary reports it
#'
#' A call made through `do.call()` holds the data frame itself, whose
#' deparse runs to many lines. A name longer than 80 characters is
#' reported as `"<inline data>"`.
#'
#' @param call A matched call with a `data` argument
#' @return Character scalar
#' @noRd
call_data_name <- function(call) {
  checkmate::assert_class(call, "call")
  name <- paste(deparse(call$data), collapse = " ")
  if (nchar(name) > 80L) "<inline data>" else name
}


#' Validate `newdata` against the training data of an \pkg{mvgam} model
#'
#' Runs the structural checks that [predict.mvgam()] and
#' [forecast.mvgam()] apply to a `newdata` frame. A misaligned frame is
#' refused before an expensive prediction. The trend constructor in
#' `trend_formula` names the time and series columns, `time` and
#' `series` by default. Each of them the training `data` holds must
#' also be in `newdata`. A hierarchical trend identifies its series by
#' its `gr` and `subgr` columns. Those columns are then required. Series
#' levels absent from the training data are refused. The series column
#' of `newdata` is coerced to the training levels. The prediction
#' functions check the columns the formulas use.
#'
#' @param newdata A `data.frame` of prediction covariates in the same
#'   shape as the training data.
#' @param data The training `data.frame` of the model, whose series
#'   levels define the valid set. A fitted model from [mvgam()] or
#'   [jsdgam()] is also accepted. `newdata` is then checked against
#'   every column the fitted formulas use. `trend_formula` is then
#'   ignored.
#' @param trend_formula The trend formula passed to [mvgam()], or
#'   `NULL` for a model without a trend.
#' @return `newdata` with its series column coerced to the training
#'   factor levels, returned invisibly, or `NULL` (invisibly) when
#'   `newdata` is `NULL`. Checked against a fitted model, `newdata`
#'   is returned with the columns that model predicts from.
#' @seealso [predict.mvgam()], [forecast.mvgam()]
#' @examples
#' train <- data.frame(
#'   species = factor(rep(c("a", "b"), each = 3L)),
#'   week = rep(1:3, times = 2L),
#'   y = rnorm(6L)
#' )
#' test_weeks <- data.frame(
#'   species = factor(rep(c("a", "b"), each = 2L)),
#'   week = rep(4:5, times = 2L)
#' )
#' check_newdata(test_weeks, train, ~ AR(time = week, series = species))
#'
#' # A species the model never saw is refused.
#' test_weeks$species <- factor(rep(c("a", "c"), each = 2L))
#' try(check_newdata(test_weeks, train, ~ AR(time = week, series = species)))
#' @family model fitting
#' @export
check_newdata <- function(newdata, data, trend_formula = NULL) {
  if (is.null(newdata)) return(invisible(NULL))
  checkmate::assert_data_frame(newdata)
  checkmate::assert(
    checkmate::check_data_frame(data),
    checkmate::check_class(data, "mvgam"),
    .var.name = "data"
  )
  if (inherits(data, "mvgam")) {
    newdata <- prediction_frame(data, newdata)
    validate_newdata_complete(newdata, data)
    validate_prediction_factor_levels(
      newdata, data$trend_metadata,
      series_label = series_column_label(data)
    )
    return(invisible(newdata))
  }
  if (!is.null(trend_formula)) {
    validate_trend_formula(trend_formula)
  }
  axis <- trend_formula_axis_columns(trend_formula)
  series_var <- axis$series_var
  required <- intersect(c(axis$time_var, axis$series_cols), names(data))
  if (length(required)) {
    validate_required_variables(newdata, required, "newdata")
  }
  train_levels <- levels(data[[series_var]])
  if (!series_var %in% required || is.null(train_levels)) {
    return(invisible(newdata))
  }
  new_chr <- as.character(newdata[[series_var]])
  refuse_unseen_levels("Series", unique(new_chr), train_levels)
  newdata[[series_var]] <- factor(new_chr, levels = train_levels)
  invisible(newdata)
}

# ------------------------------------------------------------------------------
# Single dataset processing
# ------------------------------------------------------------------------------
# The processing pipeline for one dataset, through the two-stage Stan
# assembly with brms.

#' Process a single dataset
#' @param formula Main formula
#' @param trend_formula Trend formula
#' @param data Single data frame
#' @param backend Stan backend
#' @param family Family specification
#' @param data_name Name of the data in the user's call, or `NULL`
#' @param newdata Held-out data frame to store on the fit, or `NULL`
#' @param loadings_prior Structured loadings prior, or `NULL`
#' @param save_pars A [brms::save_pars()] object
#' @param run_model Logical. `FALSE` returns an unfitted stub.
#' @param ... Additional arguments
#' @return mvgam object
#' @noRd
mvgam_single <- function(formula, trend_formula, data, backend,
                        family, data_name = NULL, newdata = NULL,
                        loadings_prior = NULL,
                        save_pars = brms::save_pars(),
                        run_model = TRUE, ...) {
  checkmate::assert_data_frame(data)
  checkmate::assert_string(backend)
  checkmate::assert_string(data_name, null.ok = TRUE)
  checkmate::assert_data_frame(newdata, null.ok = TRUE)
  checkmate::assert_class(save_pars, "save_pars")
  checkmate::assert_flag(run_model)

  mvgam_formula_obj <- mvgam_formula(formula, trend_formula)

  # Reason: brms takes 'prior' (singular). mvgam and jsdgam also accept
  # 'priors'. Without the alias the plural form would fall into `...`,
  # where every consumer that takes `prior = NULL` ignores it.
  forward_dots <- normalise_prior_arg_alias(list(...))

  # The sampler dimensions are checked before any code generation. An
  # impossible iteration count cannot be salvaged later. The user
  # should not wait through a compile to hear about it.
  validate_sampler_iterations(
    iter = forward_dots$iter %||% 2000,
    warmup = forward_dots$warmup
  )

  # The shared infrastructure `stancode()` also uses
  stan_components <- do.call(
    generate_stan_components_mvgam_formula,
    c(
      list(
        formula = mvgam_formula_obj,
        data = data,
        family = family,
        backend = backend,
        loadings_prior = loadings_prior
      ),
      forward_dots
    )
  )

  # `run_model = FALSE`: stop before parse, compile and fit. A caller
  # can then inspect the generated stancode and standata without
  # paying for Stan code generation and sampling.
  if (isFALSE(run_model)) {
    return(create_mvgam_stub_from_stan_components(
      stan_components = stan_components,
      formula = formula,
      trend_formula = trend_formula,
      family = family,
      data = data,
      data_name = data_name,
      newdata = newdata,
      backend = backend,
      save_pars = save_pars,
      user_prior = forward_dots$prior
    ))
  }

  # The alias-normalised list carries the prior through the fitting
  # branch as well.
  dots <- forward_dots

  # Fitting parameters with defaults
  algorithm <- dots$algorithm %||% "sampling"
  iter <- dots$iter %||% 2000
  warmup <- dots$warmup %||% (iter %/% 2)
  thin <- dots$thin %||% 1
  chains <- dots$chains %||% 4
  checkmate::assert_number(chains)
  # A request for the program without a posterior has its own
  # spelling, `run_model = FALSE`. A `chains = 0` request would take a
  # brms branch for parameter-free models. That branch samples one
  # chain of two draws and blanks the simulation slot, leaving a
  # posterior without computable diagnostics.
  if (chains < 1) {
    stop(insight::format_error(c(
      "'chains' must be at least 1.",
      x = paste0("Got 'chains' = ", chains, "."),
      i = "Use 'run_model = FALSE' to build the model without sampling."
    )), call. = FALSE)
  }
  cores <- dots$cores %||% default_cores(chains)
  threads <- dots$threads
  opencl <- dots$opencl
  init <- dots$init %||% "random"
  # The working variables each brms model is built from, which the
  # sampler is told to leave out of the posterior. `save_pars()` says
  # which of them a user keeps.
  exclude <- mvgam_excluded_pars(
    obs_model = stan_components$obs_setup$brmsfit,
    trend_model = stan_components$trend_setup$brmsfit,
    standata = stan_components$combined_components$standata,
    save_pars = save_pars
  )
  seed <- dots$seed %||% sample.int(.Machine$integer.max, 1)
  control <- lift_sampler_control(dots, dots$control)
  silent <- dots$silent %||% 1
  future <- dots$future %||% FALSE
  # cmdstanr compile-time passthroughs. cpp_options accepts
  # entries like `stan_threads = TRUE` (auto-set when `threads`
  # is non-NULL), `CXXFLAGS = "-march=native"` for native-CPU
  # tuning, or any other cmdstan-supported C++ flag.
  # stanc_options accepts the stanc3 optimisation level
  # (e.g. `"O1"`) and other stanc-level flags. Both forward
  # directly to `cmdstanr::cmdstan_model()`.
  cpp_options <- dots$cpp_options
  stanc_options <- dots$stanc_options

  silent <- validate_silent(silent)
  threads <- validate_threads(threads)
  opencl <- validate_opencl(opencl)
  algorithm <- validate_algorithm(algorithm, backend)
  init <- validate_init(init, backend)

  validated_code <- parse_model(
    model = stan_components$combined_components$stancode,
    backend = backend,
    silent = silent
  )

  compile_args <- list(
    model = validated_code,
    backend = backend,
    threads = threads,
    opencl = opencl,
    silent = silent
  )
  if (!is.null(cpp_options)) compile_args$cpp_options <- cpp_options
  if (!is.null(stanc_options)) compile_args$stanc_options <- stanc_options
  compiled_model <- do.call(compile_model, compile_args)

  # Every other named argument goes to the sampler, as `...` does in
  # `brms::brm()`: `refresh`, `save_warmup`, `output_dir` and the rest.
  sampler_dots <- dots[!names(dots) %in% mvgam_consumed_args()]

  combined_fit <- do.call(fit_model, c(
    list(
      model = compiled_model,
      backend = backend,
      sdata = stan_components$combined_components$standata,
      algorithm = algorithm,
      iter = iter,
      warmup = warmup,
      thin = thin,
      chains = chains,
      cores = cores,
      threads = threads,
      opencl = opencl,
      init = if (is_equal(init, "random")) {
        sparse_ar_inits(
          stan_components$combined_components$stancode,
          stan_components$combined_components$standata, chains, seed
        ) %||% init
      } else {
        init
      },
      exclude = exclude,
      seed = seed,
      control = control,
      silent = silent,
      future = future
    ),
    sampler_dots
  ))

  check_chains_finished(combined_fit, chains, algorithm)

  # Backend information for later use. `init` is kept as the user wrote
  # it. Stan records only the resolved value, which for list-valued and
  # Pathfinder starts is a session file path that cannot be replayed
  # on another machine.
  attr(combined_fit, "backend") <- backend
  attr(combined_fit, "init") <- init
  attr(combined_fit, "algorithm") <- algorithm
  attr(combined_fit, "mvgam_version") <- utils::packageVersion("mvgam")
  attr(combined_fit, "fit_time") <- Sys.time()

  # Kernel-relevant extras for trend_metadata (ar_lags, ma_lags,
  # max_lag, has_cor, n_lv, trend_type). Recorded at fit time, the
  # forecasting code need not derive them again on every per-draw
  # call.
  enriched_trend_metadata <- enrich_trend_metadata(
    stan_components$trend_metadata,
    stan_components$mv_spec$trend_specs
  )

  mvgam_object <- create_mvgam_from_combined_fit(
    combined_fit = combined_fit,
    obs_setup = stan_components$obs_setup,
    trend_setup = stan_components$trend_setup,
    mv_spec = stan_components$mv_spec,
    trend_metadata = enriched_trend_metadata,
    data_name = data_name,
    combined_stancode = stan_components$combined_components$stancode,
    combined_standata = stan_components$combined_components$standata,
    user_trend_formula = trend_formula,
    # The user's full `prior` / `priors` argument, aliased to `prior`
    # by `normalise_prior_arg_alias()`. With it the stored prior table
    # marks mvgam-managed trend overrides (sigma_trend, ar1_trend,
    # etc.) as `source = "user"`. The brms-side path marks only the
    # rows of the brms model.
    user_prior = dots$prior,
    newdata = newdata,
    save_pars = save_pars,
    silent = silent
  )

  return(mvgam_object)
}


# ==============================================================================
# mvgam object creation from the combined fit
# ==============================================================================

#' Create an mvgam object from the combined Stan fit
#'
#' @param combined_fit Stan fit object from combined model
#' @param obs_setup Observation model setup components (must include brmsfit)
#' @param trend_setup Trend model setup components (must include brmsfit)
#' @param mv_spec Multivariate trend specification
#' @param trend_metadata Trend metadata for prediction
#' @param data_name Optional name for the dataset
#' @param combined_stancode The assembled Stan code, or `NULL`
#' @param combined_standata The assembled Stan data, or `NULL`
#' @param user_trend_formula The trend formula as the user wrote it
#' @param user_prior The user's `prior` argument, or `NULL`
#' @param newdata Held-out data frame to store on the fit, or `NULL`
#' @param save_pars A [brms::save_pars()] object
#' @param silent The verbosity the fit ran under
#' @return mvgam object with stored brmsfit objects for prediction workflows
#' @noRd
create_mvgam_from_combined_fit <- function(combined_fit, obs_setup,
                                          trend_setup = NULL,
                                          mv_spec = NULL,
                                          trend_metadata = NULL,
                                          data_name = NULL,
                                          combined_stancode = NULL,
                                          combined_standata = NULL,
                                          user_trend_formula = NULL,
                                          user_prior = NULL,
                                          newdata = NULL,
                                          save_pars = brms::save_pars(),
                                          silent = 1L) {
  checkmate::assert_class(combined_fit, "stanfit")
  checkmate::assert_list(obs_setup, names = "named")
  checkmate::assert_list(trend_setup, names = "named", null.ok = TRUE)
  checkmate::assert_list(mv_spec, names = "named", null.ok = TRUE)
  checkmate::assert_list(trend_metadata, names = "named", null.ok = TRUE)
  checkmate::assert_character(combined_stancode, null.ok = TRUE)
  checkmate::assert_list(combined_standata, null.ok = TRUE)
  checkmate::assert_class(save_pars, "save_pars")
  checkmate::assert_number(silent)

  # Predictions evaluate each side through its mock brmsfit
  if (!"brmsfit" %in% names(obs_setup)) {
    stop_missing_fields("The observation brms setup", "brmsfit")
  }
  if (!is.null(trend_setup) && !"brmsfit" %in% names(trend_setup)) {
    stop_missing_fields("The trend brms setup", "brmsfit")
  }

  # `mvgam_single()` records the settings the fit ran under on the
  # stanfit. A stanfit carries no algorithm of its own: neither rstan
  # nor brms's cmdstanr conversion writes one to `@sim`.
  backend <- attr(combined_fit, "backend")
  algorithm <- attr(combined_fit, "algorithm")
  checkmate::assert_choice(backend, backend_choices(),
                           .var.name = "attr(combined_fit, 'backend')")
  checkmate::assert_choice(algorithm, algorithm_choices(),
                           .var.name = "attr(combined_fit, 'algorithm')")

  mvgam_object <- structure(
    list(
      fit = combined_fit,
      formula = obs_setup$formula,
      trend_formula = if (!is.null(trend_setup)) trend_setup$formula else NULL,
      # The user-supplied trend_formula, with its trend constructors
      # such as AR(p = 1) intact. update.mvgam takes it verbatim and
      # need not rebuild the constructor call from
      # `mv_spec$trend_specs`.
      trend_call = user_trend_formula,
      family = obs_setup$family,
      # The obs and trend prior tables are combined before the stanvar
      # rows are added. The fit then stores every user-supplied row.
      # The trend setup has brms's own class names (e.g. `sigma`, `b`,
      # `sds`, `ar1`). They are re-suffixed to the `<class>_trend`
      # convention of `get_prior.mvgam_formula()`. The mvgam-managed
      # user trend priors are then layered back on.
      # `remove_trend_suffix_from_priors()` strips them from the brms
      # pipeline. Stan applies them through the mvgam stanvars.
      prior = assemble_stored_prior_table(
        obs_priors = obs_setup$prior,
        trend_priors = trend_setup$prior,
        user_prior = user_prior,
        combined_stancode = combined_stancode %||% obs_setup$stancode,
        trend_stancode = trend_setup$stancode
      ),
      # The frame the user supplied. `mvgam()` adds a placeholder
      # column when the observation formula has no terms. brms received
      # that column. It is removed here. `fit$data` then holds the
      # user's own frame. `ensure_obs_placeholder()` restores the
      # column wherever the frame reaches brms.
      data = drop_obs_placeholder(obs_setup$data),
      test_data = newdata,
      data.name = data_name,
      # The brms code-generation options the fit was built under. A
      # refit then rebuilds the same program. Everything else in this
      # object records what the generator produced; this records what
      # it was asked for.
      codegen = obs_setup$codegen,
      # The verbosity the fit ran under. `update()` is then as quiet as
      # the call it rebuilds.
      silent = silent,
      stancode = combined_stancode %||% obs_setup$stancode,
      standata = combined_standata %||% obs_setup$standata,
      save_pars = save_pars,
      mv_spec = mv_spec,
      trend_metadata = trend_metadata,
      # Store lightweight brmsfit objects for prediction workflows
      obs_model = obs_setup$brmsfit,
      trend_model = if (!is.null(trend_setup)) trend_setup$brmsfit else NULL,
      backend = backend,
      init = attr(combined_fit, "init"),
      algorithm = algorithm,
      brms_version = utils::packageVersion("brms"),
      mvgam_version = utils::packageVersion("mvgam"),
      stan_version = live_stan_version(backend),
      creation_time = Sys.time()
    ),
    class = c("mvgam", "brmsfit")
  )

  mvgam_object <- prune_stored_formula_envs(mvgam_object)

  mvgam_object$criteria <- list()
  # The user-facing entry point stamps `$call`. That frame holds the
  # symbols the user typed. A `do.call()` frame here would hold the
  # function object and the resolved argument values.

  # Factors with their own coefficients are relabelled to one
  # ordering and orientation. See `R/factor_alignment.R`.
  mvgam_object <- relabel_factors(mvgam_object)

  return(mvgam_object)
}


#' A formula with its environment reduced to the names it uses
#'
#' A formula records the environment it was written in. `saveRDS`
#' serialises an unnamed environment by value. A model fitted inside a
#' function would then write that function's locals into the file:
#' 15.23 MB against 0.60 MB for the same model written at top level.
#' The names the expression uses are copied into a fresh environment
#' whose parent is the first named ancestor. A named environment is
#' serialised by reference and is returned unchanged.
#'
#' @param f A formula, or any other object to return unchanged
#' @return `f` with its environment pruned
#' @noRd
prune_formula_env <- function(f) {
  if (!inherits(f, "formula")) {
    return(f)
  }
  env <- environment(f)
  if (is.null(env) || nzchar(environmentName(env))) {
    return(f)
  }
  anchor <- env
  while (!identical(anchor, emptyenv()) &&
           !nzchar(environmentName(anchor))) {
    anchor <- parent.env(anchor)
  }
  if (identical(anchor, emptyenv())) {
    anchor <- globalenv()
  }
  # `all.names()` covers a function the user defined and named in the
  # formula, which is reached the same way a variable is.
  used <- unique(all.names(f))
  keep <- Filter(
    function(nm) {
      exists(nm, envir = env, inherits = TRUE) &&
        !exists(nm, envir = anchor, inherits = TRUE)
    },
    used
  )
  bindings <- lapply(keep, function(nm) get(nm, envir = env))
  names(bindings) <- keep
  environment(f) <- list2env(bindings, parent = anchor)
  f
}


#' Prune the environment of every formula a fit stores
#'
#' Nine formulas are reachable on a fitted object, each keeping its own
#' environment: the three named slots, four within `mv_spec` and the
#' main formula of each stored brmsfit. One unpruned reference would
#' write the calling frame into the file. `utils::object.size()` does
#' not follow an environment and reports none of this. The size of the
#' saved file shows it.
#'
#' @param x Object to walk
#' @param depth Integer recursion depth
#' @return `x` with every reachable formula pruned
#' @noRd
prune_stored_formula_envs <- function(x, depth = 0L) {
  checkmate::assert_int(depth, lower = 0L)
  if (inherits(x, "formula")) {
    return(prune_formula_env(x))
  }
  if (depth > 6L) {
    return(x)
  }
  # A model frame keeps its `terms` attribute. A terms object records
  # the environment the formula was evaluated in. brms builds those
  # frames while the model is set up, giving each one a reference to
  # the caller that no formula slot shares.
  at <- attributes(x)
  for (nm in names(at)) {
    if (inherits(at[[nm]], "formula")) {
      attr(x, nm) <- prune_formula_env(at[[nm]])
    }
  }
  if (is.data.frame(x) || !is.list(x) || !length(x)) {
    return(x)
  }
  attrs <- attributes(x)
  y <- unclass(x)
  for (i in seq_along(y)) {
    # Assigning NULL back into a list deletes the element. A slot a fit
    # leaves empty has to survive the walk.
    if (is.null(y[[i]])) {
      next
    }
    y[[i]] <- prune_stored_formula_envs(y[[i]], depth + 1L)
  }
  attributes(y) <- attrs
  y
}


#' An unfitted mvgam stub from generated Stan components
#'
#' Serves the `run_model = FALSE` path. The stub is an `mvgam` with
#' `stancode`, `standata`, `data`, `trend_metadata` and the other slots
#' populated. Its `fit` is `NULL`. Every method dispatches to the
#' `mvgam` one. `print()`, `stancode()`, `standata()` and `methods_md()`
#' work on it. The `mvgam_prefit` class records that no sampling
#' happened.
#'
#' @param stan_components List from
#'   `generate_stan_components_mvgam_formula()`
#' @param formula Observation formula
#' @param trend_formula Trend formula as the user wrote it
#' @param family Family specification
#' @param data Training data frame
#' @param data_name Name of the data in the user's call, or `NULL`
#' @param newdata Held-out data frame, or `NULL`
#' @param backend Stan backend
#' @param save_pars A [brms::save_pars()] object
#' @param user_prior The user's `prior` argument, or `NULL`
#' @return An object of class `c("mvgam", "mvgam_prefit")`
#' @noRd
create_mvgam_stub_from_stan_components <- function(
  stan_components,
  formula,
  trend_formula,
  family,
  data,
  data_name,
  newdata,
  backend,
  save_pars = brms::save_pars(),
  user_prior = NULL
) {
  checkmate::assert_list(stan_components)
  checkmate::assert_data_frame(data)
  checkmate::assert_string(backend)
  checkmate::assert_class(save_pars, "save_pars")
  obs_setup <- stan_components$obs_setup
  trend_setup <- stan_components$trend_setup
  mv_spec <- stan_components$mv_spec
  enriched_trend_metadata <- enrich_trend_metadata(
    stan_components$trend_metadata,
    mv_spec$trend_specs
  )
  mvgam_object <- structure(
    list(
      fit = NULL,
      formula = obs_setup$formula,
      trend_formula = if (!is.null(trend_setup)) trend_setup$formula else NULL,
      trend_call = trend_formula,
      family = obs_setup$family %||% family,
      # The same table a fitted object stores, built by the same
      # assembler. The stub describes the model a fit would produce. A
      # prior table missing the trend rows, the user's overrides or the
      # placeholder filter would describe a different model from
      # the one `run_model = TRUE` produces.
      prior = assemble_stored_prior_table(
        obs_priors = obs_setup$prior,
        trend_priors = trend_setup$prior,
        user_prior = user_prior,
        combined_stancode = stan_components$combined_components$stancode,
        trend_stancode = trend_setup$stancode
      ),
      data = drop_obs_placeholder(obs_setup$data %||% data),
      test_data = newdata,
      data.name = data_name,
      stancode = stan_components$combined_components$stancode,
      standata = stan_components$combined_components$standata,
      save_pars = save_pars,
      mv_spec = mv_spec,
      trend_metadata = enriched_trend_metadata,
      obs_model = obs_setup$brmsfit,
      trend_model = if (!is.null(trend_setup)) trend_setup$brmsfit else NULL,
      backend = backend,
      algorithm = "none",
      brms_version = utils::packageVersion("brms"),
      mvgam_version = utils::packageVersion("mvgam"),
      stan_version = live_stan_version(backend),
      creation_time = Sys.time(),
      criteria = list()
    ),
    class = c("mvgam", "mvgam_prefit")
  )
  prune_stored_formula_envs(mvgam_object)
}


# ==============================================================================
# Multiple imputation
# ==============================================================================
# Fits the model to each imputed dataset and pools the draws.

#' Fit mvgam models to multiply imputed datasets
#'
#' @description
#' Fits one model to each of several imputed datasets and pools the
#' draws, as `brms::brm_multiple()` does. The pooled posterior holds
#' the uncertainty the imputations add. `mvgam(data = )` takes the
#' same list and fits the same models.
#'
#' @details
#' The imputations must hold the same columns, of the same classes, in
#' the same order, with the same number of rows. The columns that place
#' each row on the time and series axes must match exactly. Impute only
#' the response and the covariates.
#'
#' `rstan::sflist2stanfit()` concatenates the chains of every
#' imputation fit. The pooled draws then hold both the within- and the
#' between-imputation variance. Because chains from different
#' imputations sample different posteriors, the R-hat of the pooled
#' chains measures disagreement between imputations. `summary()`
#' reports each parameter's largest R-hat and summed ESS over the
#' imputation fits. It also tabulates the convergence of each fit.
#'
#' @inheritParams mvgam
#' @param data_list A list of at least two imputed data frames, or a
#'   `mids` object from \pkg{mice}.
#' @param ... Further arguments to [mvgam()], such as `family`,
#'   `backend`, `newdata`, `chains` or `iter`. Every imputation fit
#'   stores `newdata`.
#'
#' @return With `combine = TRUE`, a pooled fit of class `mvgam_pooled`,
#'   which inherits the class of the imputation fits. Its attribute
#'   `individual_fits` holds those fits. With `combine = FALSE`, the
#'   list of imputation fits. With `run_model = FALSE`, one unfitted
#'   model built from the first dataset. Pooling needs draws, which an
#'   unfitted model lacks.
#'
#' @examples
#' \dontrun{
#' # A covariate with ten missing values, filled three ways. An
#' # imputation model would draw the fills. This example draws them
#' # from a normal distribution.
#' set.seed(1)
#' dat <- sim_mvgam(family = poisson(), n_series = 1L,
#'                  n_timepoints = 60L, trend_model = AR())$data_train
#' missing_x <- sample(nrow(dat), 10L)
#' dat$x[missing_x] <- NA
#' imputed_list <- lapply(1:3, function(i) {
#'   filled <- dat
#'   filled$x[missing_x] <- rnorm(10L, mean(dat$x, na.rm = TRUE),
#'                                sd(dat$x, na.rm = TRUE))
#'   filled
#' })
#'
#' # One fit per imputation, with the posteriors pooled
#' fit_pooled <- mvgam_multiple(
#'   formula = y ~ 1,
#'   trend_formula = ~ x + AR(p = 1),
#'   data_list = imputed_list,
#'   family = poisson(),
#'   chains = 2,
#'   silent = 2
#' )
#'
#' # The summary adds the convergence of each imputation fit
#' summary(fit_pooled)
#'
#' # Next, `combine = FALSE` returns the three fits as a list
#' }
#'
#' @seealso [mvgam()], [summary.mvgam_pooled()]
#'
#' @family model fitting
#' @export
mvgam_multiple <- function(formula, trend_formula = NULL, data_list,
                           combine = TRUE, ...) {
  checkmate::assert(
    checkmate::check_list(data_list, types = "data.frame", min.len = 2L),
    checkmate::check_class(data_list, "mids"),
    .var.name = "data_list"
  )
  # `mvgam()` validates the call and fits the imputations. It receives
  # the caller's own expressions and names the data as the caller wrote
  # it. An expression other than a name is passed as its value, which
  # evaluates it once.
  call <- match.call()
  data_expr <- substitute(data_list)
  call$data_list <- NULL
  call$data <- if (is.name(data_expr)) data_expr else data_list
  call[[1L]] <- quote(mvgam::mvgam)
  eval(call, parent.frame())
}

#' Refuse imputations that differ in more than their imputed values
#'
#' The imputations must share their columns, the classes of those
#' columns and their rows. The columns that place each row on the time
#' and series axes must match exactly. Pooled trend draws would
#' otherwise mix different occasions or series under one label.
#'
#' @param data_list List of imputed data frames
#' @param trend_formula The trend formula, which names the axis columns,
#'   or `NULL`
#' @return `TRUE`, invisibly
#' @noRd
validate_multiple_imputation_datasets <- function(data_list,
                                                  trend_formula = NULL) {
  checkmate::assert_list(data_list, types = "data.frame", min.len = 2L)
  ref <- data_list[[1L]]
  axis <- trend_formula_axis_columns(trend_formula)
  axis_cols <- intersect(c(axis$time_var, axis$series_cols), names(ref))
  quoted <- function(x) paste0("'", x, "'", collapse = ", ")
  refuse <- function(i, problem, detail) {
    stop(insight::format_error(c(
      paste0("Imputed dataset ", i, " ", problem, "."),
      x = detail,
      i = "Impute only the response and covariates."
    )), call. = FALSE)
  }
  for (i in seq_along(data_list)[-1L]) {
    current <- data_list[[i]]
    if (!identical(names(current), names(ref))) {
      alone <- union(setdiff(names(current), names(ref)),
                     setdiff(names(ref), names(current)))
      refuse(i, "holds different columns from dataset 1",
             if (length(alone)) {
               paste0("Columns in one of the two alone: ", quoted(alone),
                      ".")
             } else {
               "The same columns appear in a different order."
             })
    }
    if (nrow(current) != nrow(ref)) {
      refuse(i, paste0("has ", nrow(current), " rows"),
             paste0("Dataset 1 has ", nrow(ref), "."))
    }
    changed <- names(ref)[!mapply(function(a, b) identical(class(a),
                                                           class(b)),
                                  current, ref)]
    if (length(changed)) {
      refuse(i, "changes the class of a column",
             paste0("Changed: ", quoted(changed), "."))
    }
    moved <- axis_cols[!vapply(axis_cols, function(col) {
      identical(current[[col]], ref[[col]])
    }, logical(1L))]
    if (length(moved)) {
      refuse(i, "changes a column that places rows on the time or series axis",
             paste0("Changed: ", quoted(moved), "."))
    }
  }
  invisible(TRUE)
}

#' Fit the model to each imputed dataset
#'
#' `mvgam()` calls this with every formal a fit needs. An unfitted
#' request is met from the first dataset. Pooling needs draws, which an
#' unfitted model lacks. `brms::brm_multiple()` returns one unfitted
#' model the same way under its `chains = 0` spelling.
#'
#' @param data_list List of validated imputed data frames
#' @param combine Logical. `TRUE` pools the fits.
#' @param run_model Logical. `FALSE` returns one unfitted model.
#' @param ... Every other argument of `mvgam_single()`
#' @return A pooled fit, a list of fits or one unfitted model
#' @noRd
fit_imputations <- function(data_list, combine, run_model, ...) {
  checkmate::assert_list(data_list, types = "data.frame", min.len = 2L)
  checkmate::assert_flag(combine)
  checkmate::assert_flag(run_model)
  if (!run_model) {
    return(mvgam_single(data = data_list[[1L]], run_model = FALSE, ...))
  }
  n_imp <- length(data_list)
  # `brms::brm_multiple()` reports each imputed fit as it starts, under
  # the same `silent` setting.
  silent <- list(...)$silent %||% 1L
  fits <- lapply(seq_len(n_imp), function(i) {
    if (silent < 2) {
      rlang::inform(paste0("Fitting imputed model ", i, " out of ", n_imp))
    }
    mvgam_single(data = data_list[[i]], ...)
  })
  names(fits) <- paste0("imputation_", seq_len(n_imp))
  if (combine) pool_mvgam_fits(fits) else fits
}

#' Pool imputation fits by concatenating their chains
#'
#' Combines the chains with `rstan::sflist2stanfit()`, as brms does.
#'
#' @param fits List of imputation fits
#' @return A fit of class `mvgam_pooled` holding the pooled draws, with
#'   the fits in its attribute `individual_fits`
#' @noRd
pool_mvgam_fits <- function(fits) {
  checkmate::assert_list(fits, types = "mvgam", min.len = 2)

  # Pooled draws of `trend[t, s]` describe one cell only when every
  # imputation put the same series and the same occasion there. A model
  # whose axes come from its responses has no axis column to check
  # before the fit.
  ref_axes <- mvgam_axes(fits[[1L]])
  for (i in seq_along(fits)[-1L]) {
    if (!identical(ref_axes, mvgam_axes(fits[[i]]))) {
      stop(insight::format_error(c(
        paste0("Imputation ", i, " has a different time or series axis ",
               "from imputation 1."),
        x = paste0("Pooled trend draws would mix different occasions or ",
                   "series under one label."),
        i = "Impute only the response and covariates."
      )), call. = FALSE)
    }
  }

  ref_vars <- sort(variables(fits[[1L]]))
  for (i in seq_along(fits)[-1L]) {
    current_vars <- sort(variables(fits[[i]]))
    if (!identical(ref_vars, current_vars)) {
      stop(insight::format_error(c(
        sprintf("Model 1 and %d have different parameters.", i),
        x = paste0("Parameters in one fit alone: ",
                   paste(utils::head(c(setdiff(ref_vars, current_vars),
                                       setdiff(current_vars, ref_vars)),
                                     5L), collapse = ", "), "."),
        i = "Fit the same model to every imputed dataset."
      )), call. = FALSE)
    }
  }

  pooled <- fits[[1L]]
  pooled$fit <- repair_stanfit(
    rstan::sflist2stanfit(lapply(fits, function(fit) fit$fit))
  )
  # Each imputation fit orders and signs its factors against its own
  # draws. The pooled draws take one reference.
  pooled <- relabel_factors(pooled)
  attr(pooled, "individual_fits") <- fits
  class(pooled) <- c("mvgam_pooled", class(fits[[1L]]))
  pooled
}
