# Trend system: the registry of trend types and their properties,
# validation of trend specifications, trend formula parsing and the
# trend constructors (RW, AR, VAR, CAR, ZMVN, PW).

# =============================================================================
# Trend registry
# =============================================================================
# Each trend type records its properties and its Stan generator here.
# `get_trend_info()` and `trend_property()` return them.

# Global trend registry
trend_registry <- new.env(parent = emptyenv())
#' Record a trend type in the registry
#'
#' The package registers each of its trends through this at load, from
#' the trend's `<name>_trend_properties()`.
#'
#' @param name Character string name of the trend type
#' @param supports_factors Logical indicating if trend supports factor
#'   models (n_lv parameter)
#' @param covariance_pattern How the innovations are parameterised:
#'   `"none"` for a deterministic trend with no innovation,
#'   `"cholesky_scaled"` for `diag(sigma_trend) * L_Omega_trend` and
#'   `"full_covariance"` for a sampled `Sigma_trend`. A
#'   `"cholesky_scaled"` trend fitted without correlations has the
#'   independent innovations `effective_covariance_pattern()` names
#'   `"diagonal"`.
#' @param stationary_source How the covariance a marginal prediction
#'   integrates over is obtained: `"lift"` raises the innovation
#'   covariance to the stationary one, `"omega"` takes the stationary
#'   covariance the Stan model already derives, `"none"` keeps the
#'   innovation covariance.
#' @param requires_regular_intervals Logical; does the trend index its
#'   lags by position, which an uneven time grid breaks?
#' @param per_factor_coefficients Logical; does each latent factor
#'   take its own dynamic coefficients? Such factors may be reordered
#'   and flipped in sign. `factor_identification()` relabels them.
#'   Factors without their own coefficients may be rotated freely.
#' @param completes_time_grid Logical; does the trend hold a latent
#'   state for a series at a time the data has no row for? Such a
#'   trend takes series observed at their own times.
#' @param independent_states Logical; is the state at each time
#'   independent of the states at every other time? Such a trend's
#'   states are its scaled innovations.
#' @param shared_innovations Logical; does the trend take its
#'   innovations from the shared system, which emits `sigma_trend`,
#'   `L_Omega_trend`, the grouped correlations and the multiplicative
#'   gamma process column scale? A trend that scales its own
#'   innovations declares them in its generator.
#' @param pooling_components Character vector of the parameters the
#'   trend's `pooling` argument can pool across series, such as
#'   `"sigma"`. Empty for a trend with none.
#' @param generator_func Function that generates Stan code for this
#'   trend type
#' @param incompatibility_reason Character string explaining why factor
#'   models are unavailable, required when `supports_factors` is FALSE
#' @return Invisibly returns TRUE on successful registration
#' @noRd
register_trend_type <- function(name, supports_factors, covariance_pattern,
                                stationary_source,
                                requires_regular_intervals,
                                per_factor_coefficients,
                                completes_time_grid,
                                independent_states,
                                shared_innovations,
                                pooling_components,
                                generator_func,
                                incompatibility_reason = NULL) {
  checkmate::assert_string(name, min.chars = 1)
  checkmate::assert_flag(supports_factors)
  checkmate::assert_choice(
    covariance_pattern,
    c("none", "cholesky_scaled", "full_covariance")
  )
  checkmate::assert_choice(stationary_source, c("none", "lift", "omega"))
  checkmate::assert_flag(requires_regular_intervals)
  checkmate::assert_flag(per_factor_coefficients)
  checkmate::assert_flag(completes_time_grid)
  checkmate::assert_flag(independent_states)
  checkmate::assert_flag(shared_innovations)
  checkmate::assert_character(pooling_components, any.missing = FALSE,
                              unique = TRUE)
  checkmate::assert_function(generator_func,
                             args = c("trend_specs", "data_info"))
  checkmate::assert_string(incompatibility_reason,
                           null.ok = supports_factors)

  trend_registry[[name]] <- list(
    supports_factors = supports_factors,
    covariance_pattern = covariance_pattern,
    stationary_source = stationary_source,
    requires_regular_intervals = requires_regular_intervals,
    per_factor_coefficients = per_factor_coefficients,
    completes_time_grid = completes_time_grid,
    independent_states = independent_states,
    shared_innovations = shared_innovations,
    pooling_components = pooling_components,
    generator = generator_func,
    incompatibility_reason = incompatibility_reason
  )

  invisible(TRUE)
}

#' Get Trend Type Information
#'
#' @description
#' Retrieve information about a registered trend type.
#'
#' @param name Character string name of the trend type
#' @return List containing trend type information
#' @noRd
get_trend_info <- function(name) {
  checkmate::assert_string(name, min.chars = 1)

  if (!exists(name, envir = trend_registry)) {
    available_trends <- ls(trend_registry)
    stop(insight::format_error(c(
      cli::format_inline("Unknown trend type: {.field {name}}"),
      did_you_mean(name, available_trends),
      i = cli::format_inline("Available types: {.val {available_trends}}")
    )), call. = FALSE)
  }

  trend_registry[[name]]
}

#' List the available trend types
#'
#' @description
#' List all registered trend types and their factor model support.
#'
#' @return Data frame with trend types and their properties
#' @family trend models
#' @export
list_trend_types <- function() {
  trend_names <- ls(trend_registry)

  if (length(trend_names) == 0) {
    return(data.frame(
      trend_type = character(0),
      supports_factors = logical(0),
      incompatibility_reason = character(0)
    ))
  }

  trend_info <- lapply(trend_names, function(name) {
    info <- trend_registry[[name]]
    data.frame(
      trend_type = name,
      supports_factors = info$supports_factors,
      incompatibility_reason = info$incompatibility_reason %||% "",
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, trend_info)
}

#' Register the package's trend types
#'
#' @description
#' Registers every trend type the package defines, found by naming
#' convention. Trend type "FOO" defines two functions.
#' `generate_foo_trend_stanvars()` emits its Stan code.
#' `foo_trend_properties()` returns the arguments of
#' `register_trend_type()` other than the name and the generator.
#' Called on first use of the registry.
#'
#' @return Invisibly returns TRUE
#' @noRd
register_core_trends <- function() {
  ns <- getNamespace("mvgam")
  generator_pattern <- "^generate_(.+)_trend_stanvars$"
  generator_functions <- grep(generator_pattern, ls(ns), value = TRUE)
  if (length(generator_functions) == 0) {
    stop_mvgam_fault(
      "The mvgam namespace lacks trend generators.",
      "mvgam searched its namespace for 'generate_*_trend_stanvars'."
    )
  }

  for (generator_name in generator_functions) {
    trend_type <- toupper(gsub(generator_pattern, "\\1", generator_name))
    properties_name <- paste0(tolower(trend_type), "_trend_properties")
    properties <- get0(properties_name, envir = ns, mode = "function",
                       inherits = FALSE)
    if (is.null(properties)) {
      stop_mvgam_fault(
        paste0("The '", trend_type, "' trend lacks a properties function."),
        paste0("mvgam looked for '", properties_name, "()'.")
      )
    }
    trend_info <- properties()
    validate_trend_properties(trend_info, properties_name)
    # A trend is registered once it defines a function for every task.
    for (template in trend_method_templates) {
      trend_method(trend_type, template)
    }
    do.call(register_trend_type, c(
      list(name = trend_type,
           generator_func = get(generator_name, envir = ns)),
      trend_info
    ))
  }

  invisible(TRUE)
}

#' The tasks each trend performs with its own function
#'
#' `%s` takes the lower-case trend type. `register_core_trends()`
#' requires each trend to define all of them. `trend_method()` finds
#' one.
#' @noRd
trend_method_templates <- c(
  monitor_params = "generate_%s_monitor_params",
  last_state = "extract_%s_state",
  propagate = "propagate_%s",
  latent_rows = "render_latent_%s",
  glossary = "glossary_%s"
)

#' The tasks a trend may perform with its own function
#'
#' A trend without one takes the `default` passed to `trend_method()`.
#' `forecast_context` returns the named arguments of
#' `propagate_trend()` a forecast derives from the fit and the new
#' times. `parameter_prior` returns the prior and bounds of a
#' parameter whose default depends on the trend, or NULL.
#' `validate_data` takes the specification, the data's resolved axes
#' and the model specification. It refuses data the trend cannot
#' model. `components` takes the specification and returns the state
#' components `hindcast()` and `forecast()` report through `component`,
#' as `trend_components()` describes.
#' @noRd
trend_method_optional_templates <- c(
  forecast_context = "forecast_context_%s",
  parameter_prior = "get_%s_parameter_prior",
  validate_data = "validate_data_%s",
  components = "trend_components_%s"
)


#' The function a trend type supplies for one task
#'
#' Found by name, as `register_core_trends()` finds a trend's
#' generator. Each task's functions share one signature.
#'
#' @param trend_type A registered trend type, such as `"AR"`
#' @param template One of `trend_method_templates` or
#'   `trend_method_optional_templates`
#' @param default The function an optional task falls back to
#' @return The function
#' @noRd
trend_method <- function(trend_type, template,
                         default = function(...) list()) {
  checkmate::assert_string(trend_type, min.chars = 1L)
  checkmate::assert_choice(
    template, c(trend_method_templates, trend_method_optional_templates)
  )
  name <- sprintf(template, tolower(trend_type))
  fn <- get0(name, envir = asNamespace("mvgam"), mode = "function",
             inherits = FALSE)
  if (is.null(fn) && template %in% trend_method_optional_templates) {
    return(default)
  }
  if (is.null(fn)) {
    stop_mvgam_fault(
      paste0("The '", trend_type, "' trend lacks '", name, "()'."),
      "Each registered trend defines one function per task."
    )
  }
  fn
}


#' Validate Trend Properties Function Output
#'
#' Every property is declared by each trend and none has a default.
#' `register_trend_type()` checks the values.
#'
#' @param trend_info Output from trend properties function
#' @param func_name Properties function name for context
#' @return Invisibly returns TRUE
#' @noRd
validate_trend_properties <- function(trend_info, func_name) {
  checkmate::assert_string(func_name, min.chars = 1)
  what <- paste0("The value of '", func_name, "()'")
  if (!is.list(trend_info)) {
    stop_wrong_class(what, trend_info, "a list")
  }
  missing_fields <- setdiff(
    c("supports_factors", "covariance_pattern", "stationary_source",
      "requires_regular_intervals", "per_factor_coefficients",
      "completes_time_grid", "independent_states", "shared_innovations",
      "pooling_components", "incompatibility_reason"),
    names(trend_info)
  )
  if (length(missing_fields) > 0) {
    stop_missing_fields(what, missing_fields)
  }
  invisible(TRUE)
}

# Core Trend Properties Functions
# These define the capabilities of each built-in trend type. A trend
# that indexes its lags by position requires regular intervals, since
# an uneven grid breaks that indexing.

#' AR Trend Properties
#' @noRd
ar_trend_properties <- function() {
  list(
    supports_factors = TRUE,
    covariance_pattern = "cholesky_scaled",
    # Every lag set settles at the covariance
    # `ar_stationary_factor()` computes from the moving-average weights.
    stationary_source = "lift",
    requires_regular_intervals = TRUE,
    per_factor_coefficients = TRUE,
    completes_time_grid = FALSE,
    independent_states = FALSE,
    shared_innovations = TRUE,
    pooling_components = c("sigma", "ar", "ma"),
    incompatibility_reason = NULL
  )
}

#' RW Trend Properties
#' @noRd
rw_trend_properties <- function() {
  list(
    supports_factors = TRUE,
    covariance_pattern = "cholesky_scaled",
    # A random walk has no stationary distribution.
    stationary_source = "none",
    requires_regular_intervals = TRUE,
    per_factor_coefficients = FALSE,
    completes_time_grid = FALSE,
    independent_states = FALSE,
    shared_innovations = TRUE,
    pooling_components = c("sigma", "ma"),
    incompatibility_reason = NULL
  )
}

#' VAR Trend Properties
#' @noRd
var_trend_properties <- function() {
  list(
    supports_factors = TRUE,
    covariance_pattern = "full_covariance",
    # The Stan model already derives `Omega_trend` from `Phi_trend` and
    # `Sigma_trend`. Nothing is recomputed here.
    stationary_source = "omega",
    requires_regular_intervals = TRUE,
    per_factor_coefficients = FALSE,
    completes_time_grid = FALSE,
    independent_states = FALSE,
    shared_innovations = FALSE,
    pooling_components = "sigma",
    incompatibility_reason = NULL
  )
}

#' LLT Trend Properties
#'
#' The level takes the shared innovations. Under sampled loadings the
#' factors share one slope scale and one damping, which keeps the
#' factors exchangeable under rotation.
#' @noRd
llt_trend_properties <- function() {
  list(
    supports_factors = TRUE,
    covariance_pattern = "cholesky_scaled",
    # An undamped trend has no stationary covariance. The marginal
    # prediction keeps the innovation covariance.
    stationary_source = "none",
    requires_regular_intervals = TRUE,
    per_factor_coefficients = FALSE,
    completes_time_grid = FALSE,
    independent_states = FALSE,
    shared_innovations = TRUE,
    pooling_components = c("sigma", "slope", "season", "damping"),
    incompatibility_reason = NULL
  )
}

#' The state components of a local linear trend
#'
#' The level is the stochastic level, `lv_trend` less any season. The
#' slope is the level's growth per time step, stored as `slope_trend`.
#' It adds nothing to the trend. The season is `season_trend`. Several
#' periods add one component each, named as `llt_season_periods()`
#' names them. They part the season and add nothing beyond it. The
#' predictor is the remainder: the trend formula's effects, `mu_trend`.
#'
#' @param spec The parsed `LLT()` specification
#' @return Named list of components, as `trend_components()` describes
#' @noRd
trend_components_llt <- function(spec) {
  seasonal <- !is.null(spec$season)
  periods <- llt_season_periods(spec)
  per_period <- if (nrow(periods) > 1L) {
    stats::setNames(
      lapply(periods$path, function(p) list(path = p, additive = FALSE)),
      periods$component
    )
  }
  c(
    list(
      level = list(path = "lv_trend", additive = TRUE,
                   less = if (seasonal) "season"),
      slope = list(path = "slope_trend", additive = FALSE)
    ),
    if (seasonal) {
      list(season = list(path = "season_trend", additive = TRUE))
    },
    per_period,
    list(predictor = list(path = NULL, additive = TRUE))
  )
}

#' Check the seasonal periods of a local linear trend
#'
#' Each period takes harmonics `1, ..., K` with `K < s / 2`. A harmonic
#' at half the period would rotate by `pi` at each step: its second
#' state would never reach the season. Two periods may not share a
#' frequency. The two harmonics would then be one state pair sampled
#' twice.
#'
#' @param season Periods in time steps, or `NULL`
#' @param harmonics Harmonics per period, or `NULL` for the default
#'   `min(10, ceiling(s / 2) - 1)`
#' @return List of `season` and `harmonics`, both `NULL` without a
#'   season
#' @noRd
resolve_llt_season <- function(season, harmonics) {
  checkmate::assert_numeric(season, finite = TRUE, any.missing = FALSE,
                            min.len = 1L, unique = TRUE, null.ok = TRUE)
  checkmate::assert_integerish(harmonics, lower = 1, any.missing = FALSE,
                               min.len = 1L, null.ok = TRUE)
  if (is.null(season)) {
    if (!is.null(harmonics)) {
      stop(insight::format_error(c(
        "'harmonics' requires 'season'.",
        i = "Give each period in time steps, as 'season = 12'."
      )), call. = FALSE)
    }
    return(list(season = NULL, harmonics = NULL))
  }
  if (any(season <= 2)) {
    stop(insight::format_error(c(
      "Each 'season' period must exceed 2 time steps.",
      x = paste0("Got: ", paste(season[season <= 2], collapse = ", "),
                 "."),
      i = paste0("The first harmonic of such a period turns half a ",
                 "cycle or more per step.")
    )), call. = FALSE)
  }
  max_k <- ceiling(season / 2) - 1
  harmonics <- as.integer(harmonics %||% pmin(max_k, 10))
  if (length(harmonics) != length(season)) {
    stop(insight::format_error(c(
      "'harmonics' needs one value per 'season' period.",
      x = paste0("Got ", length(harmonics), " for ", length(season),
                 " periods.")
    )), call. = FALSE)
  }
  over <- which(harmonics > max_k)
  if (length(over)) {
    stop(insight::format_error(c(
      "Each period takes fewer harmonics than half its length.",
      x = paste0("Period ", season[over[1L]], " allows ", max_k[over[1L]],
                 ". Got ", harmonics[over[1L]], "."),
      i = paste0("Harmonic s / 2 turns half a cycle per step, leaving ",
                 "its second state outside the season.")
    )), call. = FALSE)
  }
  cycles <- unlist(lapply(seq_along(season), function(p) {
    seq_len(harmonics[p]) / season[p]
  }))
  if (anyDuplicated(signif(cycles, 10))) {
    stop(insight::format_error(c(
      "Two 'season' periods share a harmonic.",
      x = "The harmonics of one period repeat those of another.",
      i = "Drop the period that divides the other, or lower its 'harmonics'."
    )), call. = FALSE)
  }
  list(season = as.numeric(season), harmonics = harmonics)
}

#' The seasonal periods of a local linear trend, one row each
#'
#' A trend with several periods stores the season of each period as
#' its own path, `season_<p>_trend` for the period's position `p`. A
#' single period's season is `season_trend`, the sum. The component
#' names follow `season_period_names()`.
#'
#' @param spec The parsed `LLT()` specification
#' @return Data frame of `period`, `harmonics`, `first` and `last`
#'   (the period's harmonics within one process's block), `component`
#'   and `path`. No rows without a season.
#' @noRd
llt_season_periods <- function(spec) {
  if (is.null(spec$season)) {
    return(data.frame(period = numeric(0), harmonics = integer(0),
                      first = integer(0), last = integer(0),
                      component = character(0), path = character(0)))
  }
  last <- cumsum(spec$harmonics)
  several <- length(spec$season) > 1L
  data.frame(
    period = spec$season,
    harmonics = spec$harmonics,
    first = last - spec$harmonics + 1L,
    last = last,
    component = season_period_names(spec$season),
    path = if (several) {
      paste0("season_", seq_along(spec$season), "_trend")
    } else {
      "season_trend"
    }
  )
}

#' The angular frequency of each seasonal harmonic
#'
#' Harmonic `j` of period `s` rotates by `2 pi j / s` per time step.
#' The harmonics of the first period come first.
#'
#' @param spec The parsed `LLT()` specification
#' @return Numeric vector, empty without a season
#' @noRd
llt_season_frequencies <- function(spec) {
  if (is.null(spec$season)) {
    return(numeric(0L))
  }
  2 * pi * unlist(lapply(seq_along(spec$season), function(p) {
    seq_len(spec$harmonics[p]) / spec$season[p]
  }))
}

#' Refuse a series that an AR or VAR trend's largest lag spans
#'
#' The first states take the lags they have. A series of at most the
#' largest lag in length has no state that takes every lag. Its start
#' rows overrun it.
#'
#' @param spec The parsed `AR()` or `VAR()` specification
#' @param dimensions The data's resolved axes
#' @param mv_spec The model specification
#' @return `NULL`, invisibly
#' @noRd
validate_data_ar <- function(spec, dimensions, mv_spec) {
  checkmate::assert_list(spec)
  checkmate::assert_list(dimensions)
  max_lag <- max(derive_ar_lags(spec))
  if (dimensions$n_time <= max_lag) {
    stop(insight::format_error(c(
      paste0("'", spec$trend, "()' needs more time points than its ",
             "largest lag."),
      x = paste0("Largest lag: ", max_lag, ". The data have ",
                 dimensions$n_time, " time points."),
      i = "Use smaller lags or a longer series."
    )), call. = FALSE)
  }
  invisible(NULL)
}
validate_data_var <- validate_data_ar


#' Refuse data too short for a local linear trend
#'
#' The slope variance is the variance of the level's second
#' differences, which a short series barely informs. A time term in a
#' formula competes with the slope for the same variation.
#'
#' @param spec The parsed `LLT()` specification
#' @param dimensions The data's resolved axes
#' @param mv_spec The model specification
#' @return `NULL`, invisibly
#' @noRd
validate_data_llt <- function(spec, dimensions, mv_spec) {
  n_time <- dimensions$n_time
  if (n_time < 5L) {
    stop(insight::format_error(c(
      "'LLT()' needs at least 5 time points.",
      x = paste0("The data have ", n_time, "."),
      i = "Use 'RW()' for a shorter series."
    )), call. = FALSE)
  }
  if (n_time < 20L) {
    insight::format_warning(c(
      paste0("'LLT()' on ", n_time, " time points barely informs ",
             "'sigma_slope_trend'."),
      i = paste0("Use 'RW()', or give 'sigma_slope_trend' an ",
                 "informative prior.")
    ))
  }
  long <- spec$season[spec$season > n_time]
  if (length(long)) {
    insight::format_warning(c(
      paste0("A 'season' period of ", long[1L], " exceeds the ", n_time,
             " time points."),
      x = "The data hold less than one cycle for the season to repeat.",
      i = "The slope and the season then explain the same variation."
    ))
  }
  time_var <- spec$time
  in_formula <- time_var %in% c(
    all.vars(mv_spec$base_formula),
    if (!is.null(mv_spec$obs_formula)) {
      all.vars(brms_terms(mv_spec$obs_formula)$allvars)
    }
  )
  if (in_formula) {
    insight::format_warning(c(
      paste0("'", time_var, "' appears in a formula with 'LLT()'."),
      x = paste0("A function of time and the latent ",
                 if (is.null(spec$season)) "slope" else "slope and season",
                 " explain the same variation."),
      i = paste0("Drop the '", time_var, "' term or use 'RW()'.")
    ))
  }
  invisible(NULL)
}

#' ZMVN Trend Properties
#' @noRd
zmvn_trend_properties <- function() {
  list(
    supports_factors = TRUE,
    covariance_pattern = "cholesky_scaled",
    # Nothing propagates the state between times, which makes the
    # innovation covariance the state's own covariance.
    stationary_source = "none",
    # A multivariate normal indexed by series is exchangeable in time.
    requires_regular_intervals = FALSE,
    per_factor_coefficients = FALSE,
    completes_time_grid = FALSE,
    # Each time takes its own draw, which makes the scaled innovations
    # the states.
    independent_states = TRUE,
    shared_innovations = TRUE,
    pooling_components = "sigma",
    incompatibility_reason = NULL
  )
}

#' CAR Trend Properties
#' @noRd
car_trend_properties <- function() {
  list(
    supports_factors = FALSE,
    covariance_pattern = "cholesky_scaled",
    # Each gap scales the decay and the innovation together. The
    # state then has covariance `Sigma[a, b] / (1 - ar_a * ar_b)` at
    # every occasion of an irregular grid, the factor a lag-1
    # autoregression takes.
    stationary_source = "lift",
    # The kernel carries the elapsed gap between observations.
    requires_regular_intervals = FALSE,
    per_factor_coefficients = FALSE,
    # Every series has a state at every time of the union grid. A time
    # added between two others leaves the model unchanged.
    completes_time_grid = TRUE,
    independent_states = FALSE,
    shared_innovations = FALSE,
    pooling_components = c("sigma", "ar"),
    incompatibility_reason = paste0(
      "Continuous-time AR dynamics follow each series' own irregular ",
      "time gaps."
    )
  )
}

#' PW Trend Properties
#' @noRd
pw_trend_properties <- function() {
  list(
    supports_factors = FALSE,
    # The piecewise path is a deterministic function of its
    # changepoints. It has no innovation to carry a scale.
    covariance_pattern = "none",
    stationary_source = "none",
    requires_regular_intervals = TRUE,
    per_factor_coefficients = FALSE,
    completes_time_grid = FALSE,
    independent_states = FALSE,
    shared_innovations = FALSE,
    pooling_components = c("rate", "changepoint"),
    incompatibility_reason =
      "Piecewise trends model changepoints separately for each series."
  )
}

#' The trend constructors with given properties, for a message
#'
#' @param require Names of logical registry properties every listed
#'   trend holds, such as `"supports_factors"`
#' @return Character scalar such as `"AR(), RW()"`
#' @noRd
registered_trend_constructors <- function(require = character(0)) {
  checkmate::assert_character(require, any.missing = FALSE)
  ensure_registry_initialized()
  trends <- ls(trend_registry)
  keep <- vapply(trends, function(tt) {
    all(vapply(require, function(field) {
      isTRUE(trend_registry[[tt]][[field]])
    }, logical(1L)))
  }, logical(1L))
  paste(paste0(sort(trends[keep]), "()"), collapse = ", ")
}

#' Check if Registry is Initialized
#'
#' @return Logical indicating if the trends have been registered
#' @noRd
is_registry_initialized <- function() {
  length(ls(trend_registry)) > 0L
}

#' Initialize Registry if Needed
#'
#' @description
#' Registers the trends on first use. Called by every function that
#' queries the registry.
#'
#' @return Invisibly returns TRUE
#' @noRd
ensure_registry_initialized <- function() {
  if (!is_registry_initialized()) {
    register_core_trends()
  }
  invisible(TRUE)
}

# -----------------------------------------------------------------------------
# Monitor Parameter Generation for Trend Objects
# -----------------------------------------------------------------------------

#' Does this trend sample an innovation standard deviation?
#'
#' Two things remove it. A deterministic trend is registered with
#' covariance pattern `"none"`. `PW()` draws its path from
#' changepoints. Its program declares no `sigma_trend`. Sampled factor
#' loadings fix the factor scale at one, as `samples_factor_loadings()`
#' describes.
#'
#' The table that reports priors and the generator that emits them
#' both call this function. Every prior the table offers is then one
#' the model declares.
#'
#' @param trend_spec An `mvgam_trend` object.
#' @return `TRUE` when the model samples `sigma_trend`.
#' @noRd
samples_innovation_scale <- function(trend_spec) {
  checkmate::assert_list(trend_spec, min.len = 1)
  ensure_registry_initialized()
  info <- get_trend_info(get_trend_name(trend_spec))
  !identical(info$covariance_pattern, "none") &&
    !samples_factor_loadings(trend_spec)
}


#' Does this trend sample its factor loadings?
#'
#' A factor model samples every entry of `Z` unless a `trend_map`
#' fixes some of them. The likelihood sees the factors only through
#' `Z %*% lv`, where any scale or rotation of the factors passes into
#' the loadings. Identification needs the factor innovations at unit
#' scale and zero correlation. `Z` then sets the covariance among
#' series. Fixed loadings pin the factors' scale. Those models keep a
#' sampled scale and correlation. An all-`NA` mask fixes nothing.
#' `normalise_trend_map_on_specs()` leaves `fixed_Z` unset for it.
#'
#' @param trend_spec A normalised trend specification, or a
#'   per-response list of them.
#' @return `TRUE` when every loading is sampled.
#' @noRd
samples_factor_loadings <- function(trend_spec) {
  spec <- trend_spec_head(trend_spec)
  !is.null(spec$n_lv) && is.null(spec$fixed_Z)
}


#' Does this trend sample any factor loading?
#'
#' A partial `trend_map` samples the entries it leaves `NA` under the
#' `Z` prior. A fully fixed one samples none. The prior table
#' lists a `Z` row exactly when this holds, matching the program
#' `generate_matrix_z_multiblock_stanvars()` emits.
#'
#' @param trend_spec A normalised trend specification, or a
#'   per-response list of them.
#' @return `TRUE` when at least one entry of `Z` is sampled.
#' @noRd
samples_any_loading <- function(trend_spec) {
  spec <- trend_spec_head(trend_spec)
  !is.null(spec$n_lv) && (is.null(spec$fixed_Z) || anyNA(spec$fixed_Z))
}


#' How a trend's stationary covariance is obtained
#'
#' A marginal prediction integrates over the covariance the latent
#' state settles at. Each trend obtains it in one of three ways.
#' `"lift"` raises the innovation covariance. `"omega"` takes what the
#' Stan model already derived. `"none"` keeps the innovation
#' covariance. Each trend declares its own in
#' `<name>_trend_properties()`. A fit with no trend, which
#' `get_trend_type()` reports as `"None"`, has no covariance to lift.
#'
#' @param trend_type A registered trend type name, or `"None"`
#' @return One of `"none"`, `"lift"` or `"omega"`
#' @noRd
trend_stationary_source <- function(trend_type) {
  trend_property(trend_type, "stationary_source")
}


#' One registered property of a trend type
#'
#' A fit with no trend, which `get_trend_type()` reports as `"None"`,
#' has neither innovations nor a stationary covariance. A character
#' property asked of it is `"none"` and a logical one `FALSE`.
#'
#' @param trend_type A registered trend type name, or `"None"`
#' @param field The property's name
#' @return The registered value
#' @noRd
trend_property <- function(trend_type,
                           field = c("stationary_source",
                                     "covariance_pattern",
                                     "per_factor_coefficients",
                                     "independent_states",
                                     "shared_innovations",
                                     "supports_factors")) {
  checkmate::assert_string(trend_type, min.chars = 1)
  field <- match.arg(field)
  if (identical(trend_type, "None")) {
    return(if (field %in% c("stationary_source", "covariance_pattern")) {
      "none"
    } else {
      FALSE
    })
  }
  ensure_registry_initialized()
  get_trend_info(trend_type)[[field]]
}


#' The parameters a trend samples
#'
#' A `trend_map` and a loadings prior both join the specification
#' after the constructor builds it. Each changes which parameters the
#' program samples. The function computes the list from the
#' specification it receives. The prior table and the set of classes
#' mvgam withholds from brms both call it.
#'
#' @param trend_spec An `mvgam_trend` object
#' @return Character vector of parameter names
#' @noRd
generate_monitor_params <- function(trend_spec) {
  checkmate::assert_list(trend_spec, min.len = 1)
  ensure_registry_initialized()
  trend_type <- get_trend_name(trend_spec)

  # A grouped trend scales its innovations through `L_group_trend`,
  # declaring `sigma_group_trend` with a group-scoped correlation
  # block. The ungrouped spellings stay out of its prior surface,
  # which keeps every offered class one the program declares.
  is_grouped <- named_var(trend_spec$gr)

  # The table offers `sigma_trend` only where the program declares
  # it. A user who copies an offered class into a prior must never
  # be refused for it.
  sigma_mode <- pooling_mode(trend_spec, "sigma")
  base_params <- if (!is_grouped && samples_innovation_scale(trend_spec)) {
    pooled_monitor_names("sigma_trend", sigma_mode)
  } else {
    character(0)
  }

  trend_specific <- trend_method(
    trend_type, trend_method_templates[["monitor_params"]]
  )(trend_spec)

  # The correlation factor takes a prior. `Sigma_trend` is derived
  # from it and takes none.
  correlation_params <- if (!is_grouped && (trend_spec$cor %||% FALSE) &&
                            !samples_factor_loadings(trend_spec)) {
    "L_Omega_trend"
  } else {
    character(0)
  }

  # A fully fixed `trend_map` samples no loading. A loadings prior
  # cannot join a fixed `Z`, per `assert_loadings_prior_compatible()`.
  factor_params <- if (!is.null(trend_spec$n_lv)) {
    c(
      if (samples_any_loading(trend_spec)) "Z",
      loadings_monitor_params(trend_spec$loadings_prior_spec)
    )
  }

  # Estimated innovation degrees of freedom. Listing the class here
  # lets `get_prior()` report it with `sigma_trend` and the
  # autoregressive coefficients. A user sets its prior from that table
  # without knowing the class name beforehand. Absent when the
  # innovations are Gaussian or the degrees of freedom are fixed.
  df_params <- if (is.na(trend_spec$df %||% Inf)) {
    "nu_trend"
  } else {
    character(0)
  }

  # Add hierarchical correlation parameters if grouping is specified
  hierarchical_params <- if (is_grouped) {
    c("alpha_cor_trend", "L_Omega_global_trend",
      "L_deviation_group_trend",
      pooled_monitor_names("sigma_group_trend", sigma_mode))
  } else {
    character(0)
  }

  unique(c(
    base_params, trend_specific, correlation_params, factor_params,
    df_params, hierarchical_params
  ))
}

#' Parameters an `ma` term adds, by trend type
#'
#' Named once so the trends cannot drift apart on it. `RW()` and
#' `AR()` sample the moving-average coefficient itself; a VARMA
#' samples the hyperparameters its stationary parameterisation is
#' built from. A trend given the term without its parameters listed
#' samples under a prior nothing reports and nothing can override.
#'
#' @noRd
ma_monitor_params <- list(
  RW = "theta1_trend",
  AR = "theta1_trend",
  VAR = c("Dmu_trend", "Domega_trend")
)


#' Monitor parameters an `ma` term contributes to one trend
#'
#' @param trend_spec Trend specification
#' @param trend_type Base trend type, one of `names(ma_monitor_params)`
#' @return Character vector, empty when the term was not asked for.
#'   A pooled `theta1_trend` adds its pooling's parameters.
#'
#' @noRd
ma_params_for <- function(trend_spec, trend_type) {
  if (!isTRUE(trend_spec$ma %||% FALSE)) {
    return(character(0))
  }
  params <- ma_monitor_params[[trend_type]] %||% character(0)
  if (!identical(params, "theta1_trend")) {
    return(params)
  }
  pooled_monitor_names(params, pooling_mode(trend_spec, "ma"))
}


#' Generate RW-specific monitor parameters
#'
#' @param trend_spec RW trend specification
#' @return Character vector of RW-specific parameters
#'
#' @noRd
generate_rw_monitor_params <- function(trend_spec) {
  ma_params_for(trend_spec, "RW")
}

#' Generate AR-specific monitor parameters
#' @param trend_spec AR trend specification
#' @return Character vector of AR-specific parameters
#' @noRd
generate_ar_monitor_params <- function(trend_spec) {
  # One resolution of the lag set, shared with the Stan generator.
  lag_vec <- resolve_active_lags(trend_spec$p %||% 1)
  # Every AR parameter the pooling mode gives this spec, including
  # the per-series coefficient that summary labels and the brms
  # interception set both need. The prior generator narrows the list
  # to the rows a user can edit.
  c(ar_monitor_coef_names(lag_vec, pooling_mode(trend_spec, "ar")),
    ma_params_for(trend_spec, "AR"))
}

#' Generate VAR-specific monitor parameters
#' @param trend_spec VAR trend specification
#' @return Character vector of VAR-specific parameters
#' @noRd
generate_var_monitor_params <- function(trend_spec) {
  # The hyperparameters of the stationary prior of Heaps (2023).
  # `sigma_trend` and `L_Omega_trend` come from the main list.
  c("Amu_trend", "Aomega_trend", ma_params_for(trend_spec, "VAR"))
}

#' Generate CAR-specific monitor parameters
#' @param trend_spec CAR trend specification
#' @return The damping `ar1_trend`, with its pooling's parameters
#' @noRd
generate_car_monitor_params <- function(trend_spec) {
  pooled_monitor_names("ar1_trend", pooling_mode(trend_spec, "ar"))
}


#' LLT monitor parameters
#'
#' The slope scale, any damping and the free initial slope. A season
#' adds its shock scale and its starting state pairs. Each pooled
#' parameter adds its pooling's parameters.
#' @param trend_spec LLT trend specification
#' @return Character vector of LLT-specific parameters
#' @noRd
generate_llt_monitor_params <- function(trend_spec) {
  pooled <- function(name, component) {
    pooled_monitor_names(name, pooling_mode(trend_spec, component))
  }
  c(pooled("sigma_slope_trend", "slope"),
    if (isTRUE(trend_spec$damped)) pooled("ar1_slope_trend", "damping"),
    "init_slope_trend",
    if (!is.null(trend_spec$season)) {
      c(pooled("sigma_season_trend", "season"), "init_season_trend")
    })
}


#' ZMVN monitor parameters
#'
#' The shared innovation system declares every ZMVN parameter.
#' @param trend_spec ZMVN trend specification
#' @return An empty character vector
#' @noRd
generate_zmvn_monitor_params <- function(trend_spec) {
  character(0)
}


#' Generate PW-specific monitor parameters
#' @param trend_spec PW trend specification
#' @return Character vector of PW-specific parameters
#' @noRd
generate_pw_monitor_params <- function(trend_spec) {
  # Piecewise trend parameters. The logistic form adds the `m_trend`
  # offset that positions its curve along time.
  changepoint <- pooling_mode(trend_spec, "changepoint")
  c(
    pooled_monitor_names("k_trend", pooling_mode(trend_spec, "rate")),
    if (pw_is_logistic(trend_spec)) "m_trend",
    "delta_trend",
    if (!identical(changepoint, "none")) {
      pooled_monitor_names("changepoint_scale_trend", changepoint)
    }
  )
}

#' The constructor name a trend specification records
#'
#' @param trend_spec A trend specification, a list of them, or NULL
#' @return The name every registry lookup takes, or `NA` for no
#'   specification
#' @noRd
get_trend_name <- function(trend_spec) {
  trend_spec_head(trend_spec)$trend %||% NA_character_
}

#' The growth form of a PW model
#'
#' A `PW()` specification names the field `growth`. A fit's
#' `trend_metadata` stores it as `pw_growth`, which post-fit callers
#' hold where the specification is out of reach. Prophet's default form
#' is linear.
#'
#' @param x A `PW()` specification, a fit's `trend_metadata`, or NULL
#' @return "linear" or "logistic"
#' @noRd
pw_growth <- function(x) {
  checkmate::assert_list(x, null.ok = TRUE)
  x$growth %||% x$pw_growth %||% "linear"
}

#' Does a PW model take the logistic form?
#'
#' The logistic form needs a carrying capacity. Its `m_trend` offset
#' places the curve along time. The observation formula supplies the
#' level of the linear form.
#'
#' @inheritParams pw_growth
#' @return Logical scalar
#' @noRd
pw_is_logistic <- function(x) {
  identical(pw_growth(x), "logistic")
}

#' The carrying-capacity column of a logistic PW model
#'
#' `create_mvgam_trend()` records it on a `PW()` specification: the
#' name the user gave, or `"cap"`. The Stan data builder and the
#' forecast both take the name from here.
#'
#' @param spec A trend specification, or a list of them
#' @return Character scalar
#' @noRd
pw_cap_var <- function(spec) {
  cap_var <- spec_field(trend_spec_head(spec), "cap")
  if (!named_var(cap_var)) {
    stop(insight::format_error(c(
      "The PW specification lacks a carrying-capacity column.",
      i = "Build the trend with 'PW(cap = ...)' to record the column."
    )), call. = FALSE)
  }
  cap_var
}

# =============================================================================
# The mvgam_trend object
# =============================================================================

#' Fields of an mvgam_trend object
#'
#' @description
#' Every trend constructor, [AR()], [RW()], [VAR()], [CAR()], [PW()] and
#' [ZMVN()], returns an object of class `mvgam_trend`. The object
#' records the arguments of the call. Model building adds the fields
#' that need the data.
#'
#' @section Fields every trend has:
#' \describe{
#'   \item{trend}{The trend type, such as `"AR"`. Stan code generation
#'     and the registry look the type up by this name.}
#'   \item{time, series}{The names of the time and series columns,
#'     `"time"` and `"series"` unless given.}
#'   \item{gr, subgr}{The names of the grouping and subgrouping
#'     columns of a hierarchical trend, or `"NA"`.}
#'   \item{ma}{`TRUE` for a moving-average term.}
#'   \item{cor}{`TRUE` for correlated innovations. A grouped trend
#'     always has them.}
#'   \item{validation_rules}{What the trend assumes about the data.
#'     `"requires_regular_intervals"` marks a trend that indexes its
#'     lags by position. Fitting it requires evenly spaced times.
#'     [CAR()] and [ZMVN()] carry no rule.}
#' }
#'
#' @section Fields a constructor adds:
#' \describe{
#'   \item{n_lv}{The number of latent factors, or `NULL` for none.}
#'   \item{trend_map}{The loadings as supplied to the constructor.}
#'   \item{p}{The autoregressive lags of [AR()] and [VAR()].}
#'   \item{pooling}{How each pooled parameter varies across series,
#'     as given to `pooling`.}
#'   \item{df}{The degrees of freedom of the innovations: `Inf` for
#'     Gaussian, `NA` to estimate them.}
#'   \item{growth, n_changepoints, changepoint_range,
#'     changepoint_scale}{The arguments of [PW()].}
#'   \item{damped}{`TRUE` for an [LLT()] whose slope is damped.}
#'   \item{season, harmonics}{The seasonal periods of an [LLT()] and
#'     the number of harmonics of each, `NULL` without a season.}
#'   \item{cap}{The name of the carrying-capacity column that a
#'     logistic [PW()] trend uses, `"cap"` unless given.}
#' }
#'
#' @section Fields model building adds:
#' \describe{
#'   \item{fixed_Z}{The loadings matrix a `trend_map` gives, with `NA`
#'     marking a sampled entry. `NULL` when every loading is sampled.}
#'   \item{loadings_prior_spec}{The structured loadings prior built
#'     from the `loadings_prior` argument of [mvgam()].}
#'   \item{dimensions}{The series and time axes the data defines.}
#' }
#'
#' @section Parameters and priors:
#' Which parameters a trend samples depends on its fields at the time
#' the model is built. A fully fixed `trend_map` samples no loadings.
#' A loadings prior with column shrinkage derives the innovation
#' scale. [get_prior()] lists the parameters for a given model.
#'
#' @seealso [list_trend_types()]
#' @name mvgam_trend_specification
#' @author Nicholas J Clark
NULL

# The one declaration a trend carries, from its registered
# `requires_regular_intervals`. `trend_requires_regular_intervals()`
# scans the specifications for it.
rule_requires_regular_intervals <- "requires_regular_intervals"


# =============================================================================
# Trend formula parsing
# =============================================================================
# Turns a `trend_formula` into its trend constructor and the brms terms
# that build the trend's linear predictor.

#' Trend type registry for extensible dispatch
#'
#' The names of the registered trend types, which formula parsing and
#' validation recognise as constructors.
#'
#' @return Character vector of trend type names
#' @noRd
mvgam_trend_registry <- function() {
  ls(trend_registry)
}

#' Split a trend formula into its trend and its regular terms
#'
#' A term is a trend term when its outermost call is a registered
#' trend constructor. A formula with none takes the default `ZMVN()`.
#' The entry points refuse a malformed trend formula through
#' `validate_model_formulas()` before any caller reaches this.
#'
#' @param trend_formula A one-sided formula
#' @return A list with three elements: `trend_model` (the evaluated
#'   constructor), `base_formula` (the formula without it) and
#'   `regular_terms` (the labels of the other terms)
#' @noRd
parse_trend_formula <- function(trend_formula) {
  checkmate::assert_class(trend_formula, "formula")
  ensure_registry_initialized()

  # The call is evaluated as written. A deparsed term label would turn
  # `NA_real_` into `NA` and `2L` into `2`.
  calls <- trend_constructor_calls(rlang::f_rhs(trend_formula))
  trend_model <- if (length(calls) > 0L) {
    eval_trend_constructor(
      calls[[1L]],
      formula_env = environment(trend_formula) %||% globalenv()
    )
  } else {
    ZMVN()
  }
  base_formula <- parse_base_formula_safe(
    trend_formula, vapply(calls, deparse1, character(1L))
  )

  list(
    trend_model = trend_model,
    base_formula = base_formula,
    regular_terms = attr(
      stats::terms(base_formula, keep.order = TRUE), "term.labels"
    )
  )
}

#' The trend constructor calls among the terms of a formula
#'
#' Walks the added terms of the right-hand side, in the order they are
#' written. A subtracted term removes itself from the model and is not
#' one of them. Neither is a constructor inside another term. A call
#' counts by its function name, with or without `mvgam::`. A covariate
#' such as `lagAR(x)` does not.
#'
#' @param expr The right-hand side of a trend formula
#' @return List of the constructor calls, as written
#' @noRd
trend_constructor_calls <- function(expr) {
  if (!rlang::is_call(expr)) return(list())
  fn_name <- rlang::call_name(expr)
  if (is.null(fn_name)) return(list())
  if (fn_name %in% mvgam_trend_registry()) return(list(expr))
  args <- rlang::call_args(expr)
  added <- switch(fn_name,
    "+" = args,
    "(" = args,
    # `a - b` keeps `a`. A unary minus keeps nothing.
    "-" = if (length(args) == 2L) args[1L],
    NULL
  )
  do.call(c, c(list(list()), lapply(added, trend_constructor_calls)))
}

#' Set arguments on every trend constructor of a trend formula
#'
#' The trend registry decides which calls are constructors. The rest of
#' the formula stays as written.
#'
#' @param formula A trend formula
#' @param values Named list of argument values to set
#' @return `formula`, its constructors given `values`
#' @noRd
set_trend_constructor_args <- function(formula, values) {
  checkmate::assert_formula(formula)
  checkmate::assert_list(values, names = "unique")
  rewrite <- function(expr) {
    if (!rlang::is_call(expr)) return(expr)
    fn_name <- rlang::call_name(expr)
    if (!is.null(fn_name) && fn_name %in% mvgam_trend_registry()) {
      args <- rlang::call_args(expr)
      args[names(values)] <- values
      return(rlang::call2(fn_name, !!!args))
    }
    parts <- as.list(expr)
    rlang::call2(parts[[1L]], !!!lapply(parts[-1L], rewrite))
  }
  rlang::new_formula(NULL, rewrite(rlang::f_rhs(formula)),
                     env = environment(formula))
}

#' Evaluate a trend constructor call
#'
#' The constructor comes from the mvgam namespace, which a caller of
#' `mvgam::mvgam()` need not attach. The arguments evaluate in the
#' formula's environment, where an inline `trend_map` matrix is found.
#'
#' @param trend_call A call to a registered trend constructor, as
#'   `trend_constructor_calls()` returns it
#' @param formula_env The environment of the originating formula
#' @return A validated mvgam_trend object
#' @noRd
eval_trend_constructor <- function(trend_call, formula_env) {
  checkmate::assert_true(is.call(trend_call))
  checkmate::assert_environment(formula_env)
  name <- rlang::call_name(trend_call)
  checkmate::assert_choice(name, mvgam_trend_registry())
  constructor <- get(name, envir = asNamespace("mvgam"),
                     mode = "function", inherits = FALSE)
  # R's own message names neither the constructor nor its arguments
  given <- setdiff(names(rlang::call_args(trend_call)), "")
  unknown <- setdiff(given, names(formals(constructor)))
  if (length(unknown)) {
    stop(insight::format_error(c(
      paste0("Unknown argument '", unknown[1L], "' in '", name, "()'."),
      did_you_mean(unknown[1L], names(formals(constructor))),
      i = paste0("See ?", name, " for its arguments.")
    )), call. = FALSE)
  }
  trend_call[[1L]] <- constructor
  eval(trend_call, envir = formula_env)
}

#' @param x An `mvgam_trend` object.
#' @param ... Unused.
#' @name trend_constructors
#' @rdname trend_constructors
#' @export
print.mvgam_trend <- function(x, ...) {
  label <- trend_metadata_label(list(
    trend_type = x$trend,
    ar_lags = derive_ar_lags(x),
    ma_lags = derive_ma_lags(x),
    growth = x$growth
  ))
  lines <- c(
    paste0("Type: ", label),
    paste0("Time variable: ", x$time),
    paste0("Series variable: ", x$series)
  )
  if (isTRUE(x$cor)) {
    lines <- c(lines, "Correlated innovations")
  }
  if (isTRUE(x$centred)) {
    lines <- c(lines, "Centred states")
  }
  if (!is.null(x$df) && !identical(x$df, Inf)) {
    df <- if (is.na(x$df)) "estimated" else x$df
    lines <- c(lines, paste0("Student-t innovations, df: ", df))
  }
  if (!is.null(x$n_lv)) {
    lines <- c(lines, paste0("Dynamic factors: ", x$n_lv))
  }
  if (!is.null(x$trend_map)) {
    lines <- c(lines, "Loadings fixed by 'trend_map'")
  }
  if (named_var(x$gr)) {
    lines <- c(lines, paste0("Hierarchical grouping: ", x$gr))
  }
  if (named_var(x$subgr)) {
    lines <- c(lines, paste0("Subgroups: ", x$subgr))
  }
  pooled <- trend_pooling_summary(x)
  if (nzchar(pooled)) {
    lines <- c(lines, paste0("Pooled across series: ", pooled))
  }
  if (isTRUE(x$damped)) {
    lines <- c(lines, "Damped slope")
  }
  if (!is.null(x$season)) {
    lines <- c(lines, paste0(
      "Season: ", paste0("period ", x$season, " (", x$harmonics,
                         " harmonics)", collapse = ", ")
    ))
  }
  if (identical(x$trend, "PW")) {
    lines <- c(lines, paste0(
      "Changepoints: ", x$n_changepoints, " in the first ",
      100 * x$changepoint_range, "% of times, scale ",
      x$changepoint_scale
    ))
    if (pw_is_logistic(x)) {
      lines <- c(lines, paste0("Carrying capacity variable: ", x$cap))
    }
  }
  cat("mvgam trend specification:\n")
  cat(paste0("  ", lines), sep = "\n")
  invisible(x)
}

# =============================================================================
# Trend constructors
# =============================================================================
# The trend constructors are the user-facing API for trend
# specifications. Each validates its arguments, sets defaults and
# returns the trend object that Stan generation takes.

#' Latent trend models for \pkg{mvgam}
#'
#' Specify the latent trend of a state-space model. Each constructor
#' goes inside `trend_formula`, as in `trend_formula = ~ AR(p = 1)`. A
#' constructor records its arguments. The model evaluates them against
#' the data. The trends suit different series:
#' \describe{
#'   \item{`RW()`}{A level that wanders with no pull back to a mean.}
#'   \item{`AR()`}{Movement around a mean, with memory of the previous
#'     `p` times. It is a common first choice.}
#'   \item{`VAR()`}{Series whose past values drive one another, such as
#'     predators and prey.}
#'   \item{`CAR()`}{An AR(1) for series observed at irregular times.}
#'   \item{`ZMVN()`}{Correlated effects with no dependence on time,
#'     such as among sites or species.}
#'   \item{`LLT()`}{A level with a slope that changes over time, with
#'     an optional season.}
#'   \item{`PW()`}{Linear or logistic growth with changepoints.}
#' }
#' Each trend moves by a random innovation at every time step. Other
#' texts call it a process error or a shock. The innovations are
#' independent across series unless `cor = TRUE`.
#'
#' @param df Degrees of freedom for the latent process innovations.
#'   Defaults to \code{Inf}, which gives Gaussian innovations: a t with
#'   infinite degrees of freedom is a normal. Set \code{df = NA} to
#'   estimate them, or supply a number above \code{2} to fix them.
#'
#'   Finite degrees of freedom let the latent process absorb an
#'   occasional large shock while \code{sigma_trend} stays at the scale
#'   of ordinary variation. That suits boom-and-bust population series
#'   and outbreak dynamics. The innovations follow a multivariate t.
#'   Because it shares one innovation \emph{scale} across the series at
#'   each time point, large innovations tend to occur together. Each
#'   series keeps its own direction and magnitude. A shock in one series
#'   says nothing about the sign of the others. One series can also stay
#'   unmoved by an event that moves its neighbours. \code{cor} sets the
#'   correlation between series exactly as it does for Gaussian
#'   innovations. The degrees of freedom set how heavy the tails of the
#'   innovations are.
#'
#'   When \code{df = NA} the degrees of freedom are estimated as
#'   \code{nu_trend}, with a default \code{gamma(4, 0.3)} prior. The
#'   \code{prior} argument replaces it, for example
#'   \code{prior(gamma(2, 0.1), class = "nu_trend")}.
#'   \code{\link{get_prior}} lists \code{nu_trend} with the other trend
#'   classes.
#'
#'   Three caveats apply:
#'   \itemize{
#'     \item A fixed value must exceed \code{2}. Below it the innovations
#'       have no finite variance. An autoregressive trend then has no
#'       stationary covariance to start from.
#'     \item The first states of an autoregressive trend take the
#'       stationary mean and covariance. Under t innovations the true
#'       stationary distribution has heavier tails than that.
#'     \item Only the tails of the latent process inform the degrees of
#'       freedom. Below roughly 200 time points their posterior stays
#'       close to the prior.
#'   }
#'   \code{VAR()} samples its states directly and \code{PW()} has no
#'   innovations. Neither takes \code{df}.
#' @param ma \code{Logical}. Include moving average terms of order \code{1}?
#'   Default is \code{FALSE}.
#'
#' @param cor \code{Logical}. Correlate the innovations of different
#'   series? \code{TRUE} estimates a full covariance matrix of the
#'   innovations when the data hold more than one series. \code{AR()}
#'   and \code{RW()} default to \code{NULL}. That means \code{FALSE}
#'   for an ungrouped trend and \code{TRUE} when \code{gr} names a
#'   grouping variable. \code{VAR()}, \code{ZMVN()} and grouped
#'   \code{AR()} and \code{RW()} trends always estimate correlations.
#'   They refuse \code{cor = FALSE}. \code{CAR()} defaults to
#'   \code{FALSE}.
#'
#'   In a factor model with every loading sampled, the factors take
#'   independent shocks. The loadings carry the correlation among
#'   series, which [residual_cor()] reports. A correlation among the
#'   factors would trade off against the loadings. `AR()`, `RW()` and
#'   `LLT()` refuse `cor = TRUE` there. A `trend_map` that fixes the
#'   loadings keeps the factors apart. `cor = TRUE` then estimates
#'   their correlation.
#'
#' @param centred Logical. Sample each latent state with its level and
#'   recover the innovations from the states? Default `FALSE`. The model
#'   and its posterior are unchanged. Only the geometry the sampler
#'   explores differs. See *Centred states* below.
#'
#' @param p The autoregressive lags. The accepted form depends on the
#'   trend type:
#'   * For `AR()` models: a positive integer or a positive integer
#'     vector. A scalar \code{p = k} is the textbook AR(k) and expands
#'     to the consecutive lags \code{1:k}. The fit then estimates
#'     \code{ar1_trend} through \code{ark_trend}. A vector
#'     \code{p = c(...)} selects a sparse lag set. \code{p = c(1, 12)}
#'     declares only \code{ar1_trend} and \code{ar12_trend}, a seasonal
#'     AR with no intermediate lags. \code{p = c(2, 4)} declares only
#'     \code{ar2_trend} and \code{ar4_trend}. The states before the
#'     first are zero. Each early state takes the lags it has: under
#'     \code{p = c(1, 12)} the second state already follows lag 1. A
#'     series needs more time points than its largest lag.
#'   * For `VAR()` models: a positive integer. \code{p = k} is the
#'     VAR(k), with one coefficient matrix for each of the lags
#'     \code{1:k}. The stationarity prior of Heaps (2023) needs
#'     consecutive lags. A sparse lag vector is not supported. Use
#'     \code{AR(p = c(...))} for sparse lags.
#'
#' @param time The unquoted name of the `numeric` or `integer` variable in
#'   `data` that holds each row's time. Defaults to `time`.
#'
#' @param series The unquoted name of the `factor` variable in `data` that
#'   names each row's series. Its levels fix the order of the series. A
#'   trend needs this column even for a single series. Defaults to `series`.
#'
#' @details
#' A `trend_formula` takes one trend constructor. The arguments of that
#' constructor express richer dynamics:
#' \itemize{
#'   \item For seasonal patterns: `AR(p = c(1, 12))`. A sum such as
#'     `RW() + AR(p = 12)` is refused
#'   \item For several time scales: `AR(p = c(1, 7, 30))` for daily,
#'     weekly and monthly lags
#'   \item For cross-series dynamics: `VAR(p = 2)`
#' }
#'
#' **Centred states**: by default the sampler draws standard
#' innovations and builds the states from them. This suits data that
#' say little about each state, such as small counts, presence-absence,
#' N-mixture counts or short series. When the data pin the states down,
#' as large counts or low-noise Gaussian series do, every innovation
#' constrains every later state. The sampler then takes long
#' trajectories and can hit the maximum tree depth.
#'
#' `centred = TRUE` samples each state with its level, the trend
#' predictor plus the observation intercept. Inverting the recursion
#' recovers the innovations. Centring needs every location term on the
#' trend side. A series-level intercept, random effect or `gp()` left in
#' the observation formula slides against the states. The chains then
#' mix badly. Effects on the latent process belong in `trend_formula`.
#' The observation formula keeps the terms of the observation process:
#' distributional parameters, detection and effort offsets.
#'
#' In benchmarks with every location term in `trend_formula`, a weekly
#' AR(1) on large counts ran about six times faster per effective draw
#' centred. A seasonal Poisson model on large counts ran about 250 times
#' faster. Bernoulli and small-count models ran 10 to 400 times slower.
#' Factor models and `trend_map` sample their states without a level.
#' `VAR()` samples its states as parameters under either setting. By
#' default those states have mean zero. The intercept and the
#' `trend_formula` predictor are added outside them. `centred = TRUE`
#' puts that mean inside the sampled states. With a random effect left
#' in the observation formula, centring cut a VAR's worst effective
#' sample size five-fold.
#'
#' **Stationarity of `AR(p)`**: a consecutive lag set with
#' \code{p >= 2} is sampled as partial autocorrelations,
#' \code{ar1_pacf_trend} through \code{ark_pacf_trend}, each
#' declared on \code{(-1, 1)}. The Levinson-Durbin recursion derives
#' \code{ar1_trend} through \code{ark_trend} from them. Every
#' summary, forecast and hypothesis test uses those coefficients.
#' Any vector of partial autocorrelations in \code{(-1, 1)} gives a
#' stationary process. Bounding the coefficients directly admits
#' explosive draws. With \code{ar1_trend} and \code{ar2_trend} both
#' at 0.9 the declared bounds hold, yet that process grows without
#' limit. Priors for these models name the \code{ar{k}_pacf_trend}
#' classes.
#'
#' \code{AR(p = 1)} samples \code{ar1_trend} directly. At one lag
#' the declared interval is already the stationary region. A sparse
#' lag set such as \code{AR(p = c(1, 12))} also samples
#' \code{ar{k}_trend} directly. It fixes its intermediate
#' coefficients at zero, a constraint the recursion cannot express. It
#' carries no stationarity guarantee. Both take priors on the
#' \code{ar{k}_trend} classes.
#'
#' \code{CAR()} steps a continuous-time AR(1) over the gaps the data
#' records. A gap \code{dt} is measured in units of the median gap
#' between two consecutive observations of one series.
#' \code{ar1_trend} and \code{sigma_trend} then describe a typical
#' step. The model is the same whatever unit the time column records.
#' Across a gap \code{dt} the decay is
#' \code{ar1_trend^dt} and the innovation standard deviation is
#' \code{sigma_trend * sqrt((1 - ar1_trend^(2 dt)) /
#' (1 - ar1_trend^2))}. The decay and the innovation scale together.
#' The marginal variance is then
#' \code{sigma_trend^2 / (1 - ar1_trend^2)} at every occasion of an
#' irregular grid. The first state comes from that marginal.
#'
#' \code{CAR(cor = TRUE)} correlates the innovations of several
#' series. \code{Sigma_trend} is their covariance over a gap of one.
#' Series \code{a} and \code{b} have stationary covariance
#' \code{Sigma_trend[a, b] / (1 - ar1_trend[a] * ar1_trend[b])}. The
#' innovations across a gap \code{dt} have that covariance times
#' \code{1 - (ar1_trend[a] * ar1_trend[b])^dt}. This is the exact
#' transition of the continuous-time process. A time point added
#' between two others leaves the model for the remaining times
#' unchanged. \code{L_Omega_trend} is the Cholesky factor of the
#' correlation between the series' shocks over an instant. Its prior
#' is placed there. The correlation of \code{Sigma_trend} is
#' closer to zero than that correlation when the series damp at
#' different rates. On a regular grid the likelihood is that of
#' \code{AR(p = 1, cor = TRUE)} with positive coefficients.
#'
#' The series of a \code{CAR()} trend may be observed at their own
#' times. The trend has a state for every series at each time any
#' series was observed. A series contributes to the likelihood at the
#' times it has a row. This is the model a frame gives when every
#' unobserved time of a series has a row with a missing response.
#' \code{forecast()} takes each series at its own future times.
#' \code{df} needs the series on shared times. With one mixing scale
#' per time, a multivariate t would let the times of one series change
#' the trend of another.
#'
#' @note **VAR fits and `init = 0`**: the stationary map of Heaps
#'   (2023) takes matrix square roots by eigendecomposition. The
#'   gradient of an eigendecomposition divides by differences between
#'   eigenvalues. `init = 0` in the call to [mvgam()] sets every raw
#'   coefficient to zero and every innovation scale to one. Each matrix
#'   the map decomposes is then the identity, with repeated eigenvalues,
#'   and the first gradient is not finite. Leave `init` at its default
#'   random draws for `VAR()` fits. `AR()`, `RW()`, `CAR()` and `ZMVN()`
#'   are unaffected.
#'
#' @param gr An optional `factor` in `data` that groups the series, such
#'   as region. Each level of `gr` takes its own correlation matrix among
#'   the innovations of its series. The matrices are pooled toward one
#'   global matrix:
#'
#'   \eqn{\Omega_{group} = \alpha_{cor}\Omega_{global} +
#'   (1 - \alpha_{cor})\Omega_{group, local}}
#'
#'   Here \eqn{\Omega_{global}} is shared by every group,
#'   \eqn{\Omega_{group, local}} is the deviation of one group and
#'   \eqn{\alpha_{cor}} sets the weight on the global matrix. An
#'   \eqn{\alpha_{cor}} near 1 pools the groups strongly. Without
#'   `subgr`, the series column names the series within each group.
#'
#'   Within a `VAR()` it sets up a hierarchical panel vector
#'   autoregression. Each group learns its autoregressive, moving-average
#'   and correlation matrices from shared hyperparameters. The groups do
#'   not interact.
#'
#'   Two constraints apply to hierarchical trend models:
#'   \itemize{
#'     \item Each series belongs to one group. `mvgam()` refuses a `gr`
#'       that varies within a series.
#'     \item Every group must hold the same number of series. The Stan
#'       program sizes each group's correlation block from one shared
#'       count. Validation refuses unbalanced groups before fitting.
#'   }
#'
#' @param coef_sharing Deprecated. Use `pooling = list(ar = ...)`,
#'   which takes the same three settings.
#'
#' @param pooling How each per-series parameter varies across the latent
#'   series: `"none"` (the default), `"shared"` or `"hierarchical"`. One
#'   string sets every parameter the trend holds, as in
#'   `AR(pooling = "hierarchical")`. A named list sets each component,
#'   as in `AR(pooling = list(sigma = "hierarchical", ar = "shared"))`.
#'   The section on pooling across series lists the components of each
#'   constructor.
#'
#' @param subgr A subgrouping `factor` variable naming the time series
#'   within each level of `gr`. Defaults to `series`. A model with
#'   hierarchical correlations builds its series from `gr` and `subgr`,
#'   and `data` then needs no `series` column.
#'
#'   For example, to model counts of several species (`species` in
#'   `data`) across three regions (`region`) with innovations correlated
#'   within regions, specify `gr = region` and `subgr = species`.
#'   `mvgam()` then builds the series as
#'
#'   `series = interaction(gr, subgr, drop = TRUE, sep = "_",`
#'   `lex.order = TRUE)`
#'
#'   A region `r1` and a species `sp1` give the series `"r1_sp1"`. The
#'   levels sort lexically. `summary()`, `plot()` and `forecast()`
#'   all label that series `"r1_sp1"`. A `series` column that disagrees
#'   with the derived series is replaced by it, with a warning.
#'
#' @return An object of class \code{mvgam_trend} holding the
#'   constructor's arguments. [mvgam()] builds the trend from it.
#'   `print()` shows the label a fit would print, such as `AR({1, 12})`,
#'   with the columns and the settings that differ from their defaults.
#'
#' @section Pooling across series:
#' Each per-series trend parameter takes one of three settings through
#' `pooling`:
#' \itemize{
#'   \item `"none"` estimates each series' value under the parameter's
#'     own prior.
#'   \item `"shared"` estimates one value for every series, sampled as
#'     `shared_<name>` under the same prior.
#'   \item `"hierarchical"` draws each series' value from a population.
#'     A scale is lognormal, `log(sigma_trend[i]) ~ normal(mu, tau)`.
#'     A coefficient on (-1, 1) is normal on the `atanh()` scale and a
#'     damping is normal on the logit scale. A growth rate is normal.
#'     The population mean and SD are sampled as `mu_<name>` and
#'     `tau_<name>`. The program writes each value as
#'     `mu + tau * z` with `z` standard normal, a non-centred form that
#'     samples well whether the series pool weakly or strongly.
#' }
#' One string pools every component the trend holds. A named list sets
#' components one at a time and leaves the rest at `"none"`:
#' \preformatted{
#' # Every series' scale and coefficient from a population
#' AR(p = 1, pooling = "hierarchical")
#'
#' # Scales from a population, one coefficient for every series
#' AR(p = 1, pooling = list(sigma = "hierarchical", ar = "shared"))
#' }
#' The components each constructor takes, with the parameters they
#' pool:
#' \tabular{ll}{
#'   \strong{Constructor} \tab \strong{Components} \cr
#'   `RW()` \tab `sigma` (`sigma_trend`), `ma` (`theta1_trend`) \cr
#'   `AR()` \tab `sigma`, `ar` (`ar{lag}_trend` or
#'     `ar{lag}_pacf_trend`), `ma` \cr
#'   `CAR()` \tab `sigma`, `ar` (`ar1_trend`) \cr
#'   `VAR()`, `ZMVN()` \tab `sigma` \cr
#'   `LLT()` \tab `sigma`, `slope` (`sigma_slope_trend`), `season`
#'     (`sigma_season_trend`), `damping` (`ar1_slope_trend`) \cr
#'   `PW()` \tab `rate` (`k_trend`), `changepoint` \cr
#' }
#' `PW()` holds the scale of its changepoint effects `delta_trend`
#' fixed at the value `changepoint_scale` gives. A pooled
#' `changepoint` learns that scale per series as
#' `changepoint_scale_trend`, with a prior whose median is the fixed
#' value. `ma`, `damping` and `season` pool with their term in the
#' model.
#'
#' A trend grouped by `gr` pools within each level of `gr`, which then
#' takes its own shared value, or its own population mean and SD. The
#' scales of a grouped trend are `sigma_group_trend`. A factor model
#' whose loadings are all sampled fixes the factors' scale, which
#' leaves no `sigma` to pool. Its `LLT()` factors take one slope scale,
#' season scale and damping.
#'
#' Every setting keeps the per-series parameter under its own name.
#' Forecasts, impulse responses and summaries use that parameter
#' whatever the setting. A contiguous `AR(p)` with two or more lags
#' samples partial autocorrelations `ar{lag}_pacf_trend`, which pool in
#' place of the coefficients they map to. [get_prior()] lists the
#' parameters each setting samples, with their default priors. The
#' default population mean is centred on the median of the parameter's
#' own default prior. Under the defaults of the population mean and
#' SD, each series' value keeps a prior about as wide as its unpooled
#' default.
#'
#' The observation model pools through \pkg{brms}. A shape or
#' dispersion modelled as `bf(y ~ x, shape ~ (1 | series))` varies by
#' series about a common mean. The smooths
#' `s(x) + s(x, series, bs = "fs")` give each series a deviation from a
#' common curve, the deviations sharing one smoothness penalty.
#'
#' @param n_lv The number of latent factors to estimate for dynamic
#'   factor models. When `n_lv` is smaller than the number of series,
#'   the latent processes are modelled as `n_lv` factors with estimated
#'   loadings onto the series. Defaults to `NULL`, in which case one
#'   latent process is used per series.
#' @param trend_map Optional map of the series onto the latent
#'   processes, which fixes some or all loadings of a dynamic factor
#'   model. One of three forms:
#'   \itemize{
#'     \item a numeric `n_series x n_lv` matrix of loadings. `NA`
#'       entries are sampled and finite entries stay fixed. An all-`NA`
#'       matrix, such as `matrix(NA, n_series, 2)`, fixes nothing and
#'       sets two factors.
#'     \item a `data.frame(series, trend)` placing each series on one
#'       process, with a loading of one.
#'     \item `"identity"`, one process per series, or `"shared"`, one
#'       process for every series.
#'   }
#'   Its columns set the number of factors, which an `n_lv` given too
#'   must match. Without a `trend_map` every loading is sampled and
#'   identified after sampling by a thin QR rotation (Heaps and Jermyn
#'   2024). A map that fixes any loading takes no rotation. The
#'   `loadings_prior` of [mvgam()] accepts a map with no fixed entries.
#'   Defaults to `NULL`.
#'
#' @rdname trend_constructors
#' @aliases trend_constructors
#'
#' @seealso [get_prior()] lists the parameters a trend adds and their
#'   default priors. [residual_cor()], [irf()], [fevd()] and
#'   [stability()] interpret fitted latent dynamics. [forecast()]
#'   propagates them forward. The
#'   `r mvgam_article("mvgam_overview", "overview vignette")` compares
#'   the trend types. The `r mvgam_article("var", "VAR article")`
#'   interprets a fitted `VAR()` with `irf()`, `fevd()` and
#'   `stability()`. The
#'   `r mvgam_article("hierarchical_var", "hierarchical VAR article")`
#'   fits `gr` and `subgr`. The
#'   `r mvgam_article("dfm", "dynamic factor vignette")` fits `n_lv` and
#'   `trend_map`.
#'
#' @section Parameter Naming Convention:
#' Every trend parameter carries a `_trend` suffix, which keeps it
#' distinct from an observation model parameter of the same name. The
#' innovation scale is \code{sigma_trend}, the moving-average
#' coefficient \code{theta1_trend}, the autoregressive coefficients
#' \code{ar1_trend} to \code{ark_trend} and the VAR coefficient
#' matrices \code{Phi_trend}. Priors take these class names, as in
#' \code{prior(inv_gamma(5, 1), class = sigma_trend)}. Parameter
#' extraction takes the same names. A \code{constant()} prior holds a
#' parameter at its value, as in \pkg{brms}:
#' \code{prior(constant(1), class = sigma_trend)} fixes the latent
#' scales of a multivariate probit. A class the model computes from
#' other parameters, such as \code{Z} under a \code{trend_map} with
#' free rows, takes a proper prior only.
#'
#' @section Identification:
#' A factor model with sampled loadings fits equally well under any
#' reordering or sign change of its factors. Some models also fit
#' equally well under any rotation. mvgam reports one version, chosen
#' by the dynamics of the factors:
#' \itemize{
#'   \item \code{AR()} factors take their own coefficients, as do
#'     \code{RW()} and \code{AR()} factors with \code{ma = TRUE}. A
#'     rotation would mix those coefficients. After sampling, the
#'     factors of every draw are reordered and signed to agree with one
#'     reference. The loadings `Z`, the factor paths `lv_trend` and the
#'     coefficients `ar1_trend` or `theta1_trend` move together.
#'     Factors are numbered by the variance they explain, largest
#'     first.
#'   \item \code{RW()}, \code{VAR()} and \code{ZMVN()} factors
#'     without a moving-average term are unchanged by rotation. So are
#'     \code{AR()} factors whose coefficients are shared, through
#'     \code{pooling = list(ar = "shared")}. A shared moving-average
#'     term keeps \code{RW()} and \code{AR()} factors unchanged too.
#'     Following Heaps & Jermyn (2024), generated quantities rotate each
#'     draw to lower-triangular loadings `Z_tilde` with a non-negative
#'     diagonal. The factor paths rotate to `lv_trend_tilde`. A VAR
#'     factor model rotates its coefficients to `Phi_trend_tilde`.
#' }
#' Post-fit methods use the identified loadings and factor paths.
#' `shared_variation()` and `residual_cor()` are the same under every
#' version.
#'
#' A \code{trend_map} keeps its fixed entries on `Z` exactly. A
#' `by = lv_axis()` smooth ties each factor to its own covariate
#' effect. Neither takes a rotation. For a model with every loading
#' sampled, the \code{loadings_prior}
#' argument of \code{mvgam()} replaces the default iid Student-t prior
#' on `Z` with a structured matrix-normal prior. That prior is built
#' from per-series features, pairwise distance matrices or both. See
#' \code{\link{mvgam}} for its arguments.
#'
#' Setting \code{loadings_prior = "mgp"} (or
#' \code{loadings_prior = list(column_shrinkage = "mgp")}) switches
#' the column scaling to the multiplicative gamma process prior of
#' Bhattacharya & Dunson (2011), which shrinks later columns of `Z`
#' toward zero with increasing strength. `n_lv` is then a truncation
#' ceiling on the factor count. \code{\link{active_factors}} reports
#' the posterior distribution of the number of active factors.
#'
#' @references
#' Heaps, S. E. and Jermyn, I. H. (2024). Structured prior
#' distributions for the covariance matrix in latent factor
#' models. \emph{Statistics and Computing}, 34:143.
#' \doi{10.1007/s11222-024-10454-0}
#'
#' Heaps, S. E. (2023). Enforcing stationarity through the prior
#' in vector autoregressions. \emph{Journal of Computational and
#' Graphical Statistics}, 32(1):74-83.
#' \doi{10.1080/10618600.2022.2079648}
#'
#' `r reference_db()$clark_multispecies$text`
#'
#' @author Nicholas J Clark
#'
#' @examples
#' \dontrun{
#' # A constructor records a trend before any data are seen. Printing
#' # one shows the settings the model will use
#' AR(p = c(1, 12))
#' VAR(p = 2, ma = TRUE)
#' RW(gr = region, subgr = species)
#'
#' # A regularly spaced series usually starts with AR(p = 1). ?mvgam
#' # fits one. The rest of this example handles irregular sampling.
#'
#' # Three Poisson series with a seasonal cycle, each surveyed at its
#' # own irregular times. sim_mvgam(type = 6L) draws the gaps between
#' # occasions. Every series keeps about 60 percent of the occasions
#' set.seed(11)
#' simdat <- sim_mvgam(type = 6L, family = poisson(), n_series = 3L,
#'                     n_timepoints = 80L)
#' keep_some <- function(d) d[runif(nrow(d)) < 0.6, ]
#' own_times <- keep_some(simdat$data_train)
#'
#' # The parameters a trend adds, with their default priors, before
#' # any fitting
#' get_prior(
#'   mvgam_formula(y ~ s(season, bs = "cc", k = 6),
#'                 trend_formula = ~ CAR(cor = TRUE)),
#'   data   = own_times,
#'   family = poisson()
#' )
#'
#' # A continuous-time AR(1) steps each series over its own gaps
#' mod <- mvgam(
#'   y ~ s(season, bs = "cc", k = 6),
#'   trend_formula = ~ CAR(cor = TRUE),
#'   data          = own_times,
#'   family        = poisson(),
#'   chains        = 2,
#'   silent        = 2
#' )
#' summary(mod)
#'
#' # Correlations among the series' latent states
#' residual_cor(mod)
#'
#' # Residual checks. Each series has gaps of differing length. A
#' # semivariogram by time lag replaces the ACF
#' plot(mod, type = "residuals", series = 2)
#'
#' # Each series is forecast at its own future times
#' plot(forecast(mod, newdata = keep_some(simdat$data_test)),
#'      series = 2)
#'
#' # Counts near 150 pin each latent state down. Sampled centred, this
#' # random walk ran about five times faster per effective draw
#' n_t <- 60
#' big <- data.frame(time = 1:n_t, series = factor("s1"),
#'                   y = rpois(n_t, exp(5 + cumsum(rnorm(n_t, 0, 0.1)))))
#' mod_big <- mvgam(
#'   y ~ 1,
#'   trend_formula = ~ RW(centred = TRUE),
#'   data          = big,
#'   family        = poisson(),
#'   chains        = 2,
#'   silent        = 2
#' )
#' summary(mod_big)
#'
#' # Next: hindcast() returns the fitted latent trends. The articles
#' # under 'See Also' fit VAR, hierarchical and factor trends
#' }
#'
#' @family trend models
#' @export
RW <- function(
    time = NA,
    series = NA,
    ma = FALSE,
    cor = NULL,
    gr = NA,
    subgr = NA,
    n_lv = NULL,
    trend_map = NULL,
    df = Inf,
    centred = FALSE,
    pooling = NULL) {

  assert_trend_map_input(trend_map)

  create_mvgam_trend(
    "RW",
    df = assert_trend_df(df),
    .time = substitute(time),
    .series = substitute(series),
    .gr = substitute(gr),
    .subgr = substitute(subgr),
    ma = ma,
    cor = cor,
    cor_requested = isTRUE(cor),
    n_lv = n_lv,
    trend_map = trend_map,
    centred = centred,
    pooling = pooling
  )
}

#' @rdname trend_constructors
#' @export
AR <- function(time = NA, series = NA, p = 1, ma = FALSE, cor = NULL,
              gr = NA, subgr = NA, n_lv = NULL, trend_map = NULL,
              coef_sharing = NULL, df = Inf, centred = FALSE,
              pooling = NULL) {
  if (length(p) == 1) {
    checkmate::assert_int(p, lower = 1)
  } else {
    checkmate::assert_integerish(p, lower = 1, unique = TRUE, sorted = TRUE)
  }

  assert_trend_map_input(trend_map)
  pooling <- ar_pooling_from_coef_sharing(coef_sharing, pooling)

  # The raw `trend_map` joins the spec. `normalise_trend_map()` turns
  # it into loadings once the data is in scope.
  create_mvgam_trend(
    "AR",
    df = assert_trend_df(df),
    .time = substitute(time),
    .series = substitute(series),
    .gr = substitute(gr),
    .subgr = substitute(subgr),
    p = p,
    ma = ma,
    cor = cor,
    cor_requested = isTRUE(cor),
    n_lv = n_lv,
    trend_map = trend_map,
    centred = centred,
    pooling = pooling
  )
}

#' @rdname trend_constructors
#' @export
CAR <- function(time = NA, series = NA, cor = FALSE, n_lv = NULL,
               trend_map = NULL, df = Inf, centred = FALSE, pooling = NULL) {
  # A continuous-time process evolves per series and has no factor
  # form. The two arguments exist here to refuse a factor request
  # with the reason the registry records, matching the refusal the
  # other three routes to a factor CAR produce.
  refuse_constructor_factor_request(n_lv, trend_map, "CAR")
  checkmate::assert_flag(cor)

  create_mvgam_trend(
    "CAR",
    df = assert_trend_df(df),
    .time = substitute(time),
    .series = substitute(series),
    p = 1,        # CAR is always first-order
    ma = FALSE,   # CAR takes no moving-average term
    cor = cor,
    centred = centred,
    pooling = pooling
  )
}

#' @rdname trend_constructors
#' @export
VAR <- function(time = NA, series = NA, p = 1, ma = FALSE, cor = TRUE,
               gr = NA, subgr = NA, n_lv = NULL, trend_map = NULL,
               centred = FALSE, pooling = NULL) {
  # A VAR has correlated innovations by definition. `cor` is accepted
  # for symmetry with AR(), RW() and ZMVN(), and only TRUE is valid.
  if (isFALSE(cor)) {
    stop(insight::format_error(c(
      "VAR(cor = FALSE) is not supported.",
      i = "'AR()' fits independent series."
    )), call. = FALSE)
  }
  # A scalar order `p` means the consecutive lags 1..p. The `p`
  # documentation in `?trend_constructors` gives the reason a sparse
  # lag set is refused.
  if (length(p) != 1L) {
    stop(insight::format_error(c(
      "Sparse-lag VAR (vector 'p') is not supported.",
      x = paste0("Got 'p' = ", paste(p, collapse = ", "), "."),
      i = "'AR()' takes sparse lags."
    )), call. = FALSE)
  }
  checkmate::assert_int(p, lower = 1)
  assert_trend_map_input(trend_map)

  create_mvgam_trend(
    "VAR",
    .time = substitute(time),
    .series = substitute(series),
    .gr = substitute(gr),
    .subgr = substitute(subgr),
    p = p,
    ma = ma,
    cor = TRUE,
    n_lv = n_lv,
    trend_map = trend_map,
    centred = centred,
    pooling = pooling
  )
}

#' Local linear trends, with optional damping and seasons
#'
#' @description
#' A latent level that moves with a latent growth rate, the local
#' linear trend of Harvey (1989). Each latent process carries a level
#' and a slope:
#'
#' \deqn{\mu_t = \mu_{t-1} + \beta_{t-1} + \eta_t}
#' \deqn{\beta_t = \phi \beta_{t-1} + \zeta_t}
#'
#' The level innovations \eqn{\eta_t} have scale `sigma_trend` and the
#' slope innovations \eqn{\zeta_t} scale `sigma_slope_trend`. A small
#' `sigma_slope_trend` gives a trend that keeps its direction. A zero
#' scale gives a random walk with a fixed drift. `damped = TRUE`
#' estimates \eqn{\phi} on (0, 1) as `ar1_slope_trend`, which pulls
#' the growth rate back toward zero over the horizon (Gardner and
#' McKenzie 1985). The undamped trend has \eqn{\phi = 1}. Its
#' forecasts extend the current growth rate.
#'
#' @inheritParams RW
#' @param damped Logical. Estimate a damping coefficient for the
#'   slope? Default `FALSE`.
#' @param season Optional numeric vector of seasonal periods in time
#'   steps, each above 2, such as `12` for monthly data or `c(7,
#'   365.25)` for daily data. Periods need not be whole. Default `NULL`
#'   fits no season.
#' @param harmonics Optional integer vector with the number of
#'   trigonometric harmonics of each period, each below half its
#'   period. Fewer harmonics give a smoother seasonal shape. Defaults to
#'   the most each period allows, up to 10.
#'
#' @details
#' The level shocks take the innovation structure of `RW()`: `cor`
#' correlates them across series, `gr` and `subgr` pool their
#' correlations hierarchically and `df` gives them a multivariate t.
#' The slope and seasonal shocks are Gaussian and take the level's
#' correlation matrix with scales of their own. [residual_cor()]
#' reports that one matrix.
#'
#' The slope starts at a free value, `init_slope_trend`, damped or not,
#' as in the damped trends of exponential smoothing. Damping serves a
#' series that starts with fast growth and slows. The initial slope of
#' such a series can lie far outside the slope's stationary
#' distribution. The level starts at its first shock. The observation
#' intercept carries its mean.
#'
#' Default priors scale with the number of time points \eqn{N} and
#' with the factor \eqn{s} that brms uses to widen its own default
#' scales, as [get_prior()] describes:
#' \itemize{
#'   \item `sigma_trend` and `sigma_slope_trend` take `gamma(2, .)`
#'     priors. At its prior median, each kind of shock alone moves the
#'     trend by a standard deviation of \eqn{s} over the series. The
#'     slope prior allows for damping at the prior median of
#'     `ar1_slope_trend`. A `gamma(2, .)` density is zero at zero. It
#'     allows a nearly fixed level or slope and keeps the sampler off
#'     that boundary.
#'   \item `init_slope_trend` takes `normal(0, 2 / r)`. Here
#'     \eqn{r = 1 + \phi + \dots + \phi^{N - 2}} is how far a unit
#'     initial slope moves the level by the end of the series. It is
#'     \eqn{N - 1} without damping. One prior standard deviation then
#'     gives growth of \eqn{2 s} over the series.
#'   \item `ar1_slope_trend` takes `beta(18, 2)`, with median 0.91.
#' }
#' A factor model with every loading sampled measures these scales in
#' units of \eqn{\sqrt{N}}, the spread of its level over the series.
#' Its loadings carry \eqn{s}. `get_prior()` prints the resolved values.
#'
#' A smooth or linear function of time in either formula competes with
#' the slope for the same variation. `mvgam()` warns when the time
#' variable appears in one. The slope variance is weakly identified on
#' short series: `LLT()` warns below 20 time points and refuses fewer
#' than 5. On informative data, such as large counts, a chain started
#' at random can stall far from the posterior. `init = "pathfinder"`
#' in [mvgam()] starts every chain from Stan's Pathfinder
#' approximation.
#'
#' In a factor model with every loading sampled, the loadings set
#' each factor's scale. The level shocks take a fixed scale of one.
#' Every factor keeps its level noise. The factors share one
#' `sigma_slope_trend` and one `ar1_slope_trend`. A rotation of the
#' factors then leaves the model unchanged. The QR rotation of `RW()`
#' factors identifies the loadings. A `trend_map` that fixes loadings
#' keeps one slope scale per factor. The factors' shocks are
#' independent, as `cor` describes.
#'
#' *Seasonality*:
#' `season` adds a stochastic season \eqn{\gamma_t} to the level, the
#' trigonometric form of Harvey (1989) with the non-integer and multiple
#' periods of De Livera et al. (2011). The latent state is
#' \eqn{\mu_t + \gamma_t}. Harmonic \eqn{j} of period \eqn{m}
#' holds a state pair that turns by \eqn{\lambda_j = 2 \pi j / m} at
#' each step and takes Gaussian shocks of scale `sigma_season_trend`:
#'
#' \deqn{\gamma_{j,t} = \cos\lambda_j \gamma_{j,t-1} +
#'   \sin\lambda_j \gamma^*_{j,t-1} + \omega_{j,t}}
#' \deqn{\gamma^*_{j,t} = \cos\lambda_j \gamma^*_{j,t-1} -
#'   \sin\lambda_j \gamma_{j,t-1} + \omega^*_{j,t}}
#'
#' Common periods are 4 for quarterly data, 12 for monthly data, 52.18
#' for weekly data over years, 7 and 365.25 for daily data and 24 and
#' 168 for hourly data. `LLT(season = 12, harmonics = K)` fits the
#' season that `AddTrig(period = 12, frequencies = 1:K)` specifies in
#' \pkg{bsts}.
#'
#' The season is the sum of the first states over the harmonics. A
#' small `sigma_season_trend` keeps the seasonal shape nearly fixed. A
#' zero scale fixes it, as a cyclic smooth does. A larger scale lets
#' the shape drift. Every harmonic of a process shares one scale.
#'
#' Each harmonic averages to zero over its period, which separates the
#' season from the level and the observation intercept. Two periods
#' sharing a harmonic, such as 6 and 12 with three or more harmonics,
#' are refused. A period longer than the data overlaps the slope and
#' draws a warning. The starting pairs `init_season_trend` are
#' estimated under one prior for both states of every harmonic. That
#' prior treats every phase at the first time point alike. Under `cor`
#' or `gr` each harmonic's shocks are correlated across series, as the
#' level shocks are. Series correlated in their shocks shift their
#' seasons together. In a factor model each factor has its own season,
#' mapped to the series through the loadings.
#'
#' `sigma_season_trend` takes a `gamma(2, .)` prior whose median puts
#' the season's drift over the series at \eqn{s / 4}. A season that
#' drifts by its own size over the series would barely repeat. Each
#' starting state takes `normal(0, s / sqrt(K))` over \eqn{K}
#' harmonics, which gives the starting seasonal pattern a root mean
#' square of \eqn{s}. [get_prior()] prints the resolved values.
#'
#' *Components*:
#' [hindcast.mvgam()], [forecast.mvgam()] and `plot(type = "trend")`
#' report the parts of the trend through `component`. `"level"` is the
#' stochastic level and `"slope"` its growth per time step. `"season"`
#' is the season. `"predictor"` holds the effects of the trend
#' formula's covariates. Several names add their components:
#' `component = c("level", "predictor")` gives the level with the
#' covariate effects it moves with. Level, season and predictor sum to
#' the trend. A factor model reports each component at the series
#' grain, through its loadings. A rotation of the factors leaves them
#' unchanged. [seasonality()] summarises the swing and peak of the
#' season in each cycle. It also reports how both changed over the
#' series.
#'
#' @return An object of class `mvgam_trend`.
#'
#' @references
#' Harvey, A. C. (1989). \emph{Forecasting, Structural Time Series
#' Models and the Kalman Filter}. Cambridge University Press.
#'
#' Gardner, E. S. and McKenzie, E. (1985). Forecasting trends in time
#' series. \emph{Management Science}, 31:1237-1246.
#'
#' De Livera, A. M., Hyndman, R. J. and Snyder, R. D. (2011).
#' Forecasting time series with complex seasonal patterns using
#' exponential smoothing. \emph{Journal of the American Statistical
#' Association}, 106:1513-1527.
#'
#' @seealso [RW()], [PW()], [trend_constructors], [get_prior()] for the
#'   scale of the default priors, [hindcast.mvgam()] and
#'   [forecast.mvgam()] for the level, the slope and the season,
#'   [seasonality()] for the swing and peak of each seasonal cycle,
#'   [series_to_mvgam()] for the periods a `ts`, `msts` or `tsibble`
#'   carries
#'
#' @examples
#' \dontrun{
#' # A series that grows fast, then slows: its slope starts at 0.25
#' # and shrinks by a factor of 0.93 at each step
#' set.seed(2)
#' n_t <- 85
#' slope <- 0.25 * 0.93^(0:(n_t - 1))
#' dat <- data.frame(
#'   time = 1:n_t,
#'   series = factor("s1"),
#'   y = rpois(n_t, exp(1 + cumsum(slope) + cumsum(rnorm(n_t, 0, 0.03))))
#' )
#'
#' # Fit the first 45 points, while the series is still growing
#' mod <- mvgam(
#'   y ~ 1,
#'   trend_formula = ~ LLT(damped = TRUE),
#'   data = dat[1:45, ],
#'   family = poisson(),
#'   chains = 2,
#'   silent = 2
#' )
#'
#' # The posterior for `ar1_slope_trend` covers the simulated 0.93
#' summary(mod)
#'
#' # The slope decays toward zero over the fitted times and the horizon
#' plot(forecast(mod, newdata = dat[46:85, ], type = "trend",
#'               component = "slope"))
#'
#' # On the link scale the damped forecast levels off. An undamped slope
#' # carries the last growth rate forward.
#' plot(forecast(mod, newdata = dat[46:85, ], type = "link"))
#' mod_undamped <- update(mod, trend_formula = ~ LLT())
#' plot(forecast(mod_undamped, newdata = dat[46:85, ], type = "link"))
#'
#' # Ten years of monthly counts: a slow rise, a seasonal swing that
#' # widens from 0.3 to 0.9 on the log scale and a rainfall effect
#' set.seed(3)
#' n_t <- 120
#' season <- seq(0.3, 0.9, length.out = n_t) * sin(2 * pi * (1:n_t) / 12)
#' dat_s <- data.frame(time = 1:n_t, series = factor("s1"),
#'                     rain = rnorm(n_t))
#' dat_s$y <- rpois(n_t, exp(2.5 + 0.008 * dat_s$time + season +
#'                             0.3 * dat_s$rain))
#'
#' # Two harmonics of a twelve-month season, with rainfall acting on the
#' # latent state. The last year is held out.
#' mod_s <- mvgam(
#'   y ~ 1,
#'   trend_formula = ~ rain + LLT(season = 12, harmonics = 2),
#'   data = dat_s[1:108, ],
#'   family = poisson(),
#'   chains = 2,
#'   silent = 2
#' )
#'
#' # A small `sigma_season_trend` lets the seasonal shape drift slowly
#' summary(mod_s)
#'
#' # Simulated counts match the distribution of the observed ones
#' pp_check(mod_s, type = "ecdf_overlay")
#'
#' # The rainfall effect on the expected count
#' conditional_effects(mod_s, type = "expected")
#'
#' # The fitted season widens over the years and carries its shape into
#' # the held-out year
#' fc_s <- forecast(mod_s, newdata = dat_s[109:120, ], type = "trend",
#'                  component = "season")
#' plot(fc_s)
#'
#' # The swing of each year's season and its peak month. Comparing the
#' # first and last years gives the widening and its probability
#' s <- seasonality(mod_s, newdata = dat_s[109:120, ])
#' s
#' plot(s)
#' summary(s)$change
#'
#' # Draws of the seasonal shock scale
#' head(as.data.frame(mod_s, variable = "sigma_season_trend"))
#'
#' # Two regions whose levels move together, with shocks correlated at
#' # 0.7. Counts near 20 pin the states down, which the centred form
#' # samples fastest
#' set.seed(4)
#' n_t <- 60
#' z <- rnorm(n_t)
#' shock <- 0.25 * cbind(z, 0.7 * z + sqrt(1 - 0.7^2) * rnorm(n_t))
#' dat_r <- data.frame(
#'   time = rep(1:n_t, 2),
#'   series = factor(rep(c("north", "south"), each = n_t))
#' )
#' dat_r$y <- rpois(2 * n_t, exp(3 + c(apply(shock, 2, cumsum)) +
#'                                 0.5 * sin(2 * pi * dat_r$time / 12)))
#'
#' # `cor = TRUE` correlates the level, slope and seasonal shocks
#' mod_r <- mvgam(
#'   y ~ 1,
#'   trend_formula = ~ LLT(season = 12, harmonics = 1, cor = TRUE,
#'                         centred = TRUE),
#'   data = dat_r,
#'   family = poisson(),
#'   chains = 2,
#'   silent = 2
#' )
#'
#' # The one correlation matrix the three kinds of shock share
#' residual_cor(mod_r)
#' }
#'
#' @family trend models
#' @export
LLT <- function(time = NA, series = NA, damped = FALSE, cor = NULL,
                gr = NA, subgr = NA, n_lv = NULL, trend_map = NULL,
                df = Inf, season = NULL, harmonics = NULL,
                centred = FALSE, pooling = NULL) {
  checkmate::assert_flag(damped)
  assert_trend_map_input(trend_map)
  seasonal <- resolve_llt_season(season, harmonics)

  create_mvgam_trend(
    "LLT",
    df = assert_trend_df(df),
    .time = substitute(time),
    .series = substitute(series),
    .gr = substitute(gr),
    .subgr = substitute(subgr),
    damped = damped,
    season = seasonal$season,
    harmonics = seasonal$harmonics,
    cor = cor,
    cor_requested = isTRUE(cor),
    n_lv = n_lv,
    trend_map = trend_map,
    centred = centred,
    pooling = pooling
  )
}

#' Piecewise linear or logistic trends
#'
#' A trend that grows at a constant rate between changepoints, as in
#' Prophet (Taylor and Letham 2018). Linear growth is unbounded.
#' Logistic growth saturates at a carrying capacity that `data`
#' supplies. The constructor records its arguments. The model
#' evaluates them against the data.
#'
#' @param cap The unquoted name of the variable in `data` that holds
#'   the carrying capacity of a logistic model, on the response scale.
#'   It is numeric and can vary by time and series. Defaults to `cap`. A
#'   logistic model whose data lack the column is refused.
#' @param n_changepoints A positive integer: the number of potential
#'   changepoints, spaced evenly over the first `changepoint_range` of
#'   the time points in `data`. Defaults to `10`.
#' @param changepoint_range A number in `(0, 1]`: the share of the
#'   series that holds the potential changepoints. The default `0.8`
#'   leaves the last fifth with the growth rate of the last changepoint.
#'   A changepoint among the final points would be estimated from too
#'   few observations to trust in a forecast.
#' @param changepoint_scale A positive number: the typical change in
#'   growth at one changepoint over the whole series, in link units for
#'   linear growth and in logits for logistic growth. For a series of
#'   `N` time points each per-step rate change takes
#'   `double_exponential(0, s * changepoint_scale / N)`, where `s` is
#'   the factor [get_prior()] describes for linear growth and 1 for
#'   logistic growth. Larger values give a more flexible trend. The
#'   default `0.3` gives the ten default changepoints a prior median
#'   movement of the level of about half a unit over the series, the
#'   movement the [LLT()] slope prior allows. Prophet's default of
#'   `0.05` holds a link-scale trend close to a straight line.
#' @param growth `'linear'` (the default) or `'logistic'`.
#' @param n_lv,trend_map Factor models are not supported for `PW()`.
#'   Supplying either is refused.
#' @inheritParams AR
#'
#' @return An object of class `mvgam_trend`.
#'
#' @details
#' *Intercepts*:
#' A linear trend takes its level from the observation formula, as
#' every other trend in \pkg{mvgam} does. `y ~ 1` is its ordinary
#' observation formula.
#'
#' A logistic trend contributes `cap * inv_logit(...)` on the link
#' scale. Its offset `m_trend` places the inflection in time. The
#' expectation saturates at `cap` when the observation formula omits
#' its intercept (`y ~ -1` or `y ~ 0 + ...`). An intercept raises the
#' ceiling above `cap`.
#'
#' *Priors*:
#' Time runs in steps `1, ..., N`. The base growth rate takes
#' `k_trend ~ normal(0, 2 s / (N - 1))`, two units of growth over the
#' series at one standard deviation. The logistic inflection takes
#' `m_trend ~ normal((N + 1) / 2, N / 2)`, centred on the middle of the
#' series. [get_prior()] shows the values for a given model.
#'
#' *The carrying capacity*:
#' A market size, a population size or an ecological carrying capacity
#' can bound a series. `growth = 'logistic'` takes it from the `cap`
#' column, which can vary by series and by time. Every observation
#' needs a value. Under a non-identity link the capacity is moved to
#' the link scale, such as its log under `poisson()` or
#' `negbinomial()`. Give it on the scale of the response.
#'
#' @author Nicholas J Clark
#'
#' @references
#' Taylor, S. J. and Letham, B. (2018). Forecasting at scale.
#'   *The American Statistician*, 72, 37-45.
#'   \doi{10.1080/00031305.2017.1380080}
#'
#' @seealso [LLT()] for a trend whose growth changes continuously.
#'   [get_prior()] lists the default priors. The
#'   `r mvgam_article("forecast_evaluation", "forecast evaluation article")`
#'   compares a piecewise trend with other trends out of sample.
#'
#' @rdname piecewise_trends
#'
#' @examples
#' \dontrun{
#' set.seed(2024)
#' simdat <- sim_mvgam(family = poisson(), n_series = 1L,
#'                      n_timepoints = 120L)
#' mod <- mvgam(
#'   y ~ 1,
#'   trend_formula = ~ PW(growth = "linear"),
#'   data          = simdat$data_train,
#'   family        = poisson(),
#'   chains        = 2,
#'   silent        = 2
#' )
#' summary(mod)
#'
#' # The base growth rate and the rate change at each changepoint
#' mcmc_plot(mod, variable = "trend_params")
#'
#' # The forecast continues the growth rate of the last changepoint
#' plot(forecast(mod, newdata = simdat$data_test))
#'
#' # Next, score() rates the forecast against the held-out points
#' }
#'
#' @family trend models
#' @export
PW <- function(time = NA, series = NA, cap = NA, n_changepoints = 10,
              changepoint_range = 0.8, changepoint_scale = 0.3,
              growth = 'linear', n_lv = NULL, trend_map = NULL,
              pooling = NULL) {
  # Validate arguments
  growth <- match.arg(growth, choices = c('linear', 'logistic'))
  checkmate::assert_number(changepoint_range, lower = .Machine$double.eps,
                           upper = 1)
  checkmate::assert_int(n_changepoints, lower = 1)
  checkmate::assert_number(changepoint_scale, lower = .Machine$double.eps,
                           finite = TRUE)

  # A factor request written on the constructor is refused here.
  # `CAR()` uses the same helper.
  refuse_constructor_factor_request(n_lv, trend_map, "PW")

  # A logistic PW needs a carrying capacity. The constructor runs
  # while the trend formula is parsed, before the data is in scope.
  # `build_pw_cap_matrix()` checks the data for the `cap` column
  # instead. Its refusal names the missing column.
  create_mvgam_trend(
    "PW",
    .time = substitute(time),
    .series = substitute(series),
    .cap = substitute(cap),
    n_changepoints = n_changepoints,
    changepoint_range = changepoint_range,
    changepoint_scale = changepoint_scale,
    growth = growth,
    pooling = pooling
  )
}

#' Correlated latent effects with no time dependence
#'
#' A latent effect for each unit, such as a site, plot or time point,
#' drawn from a multivariate normal that correlates the series. Unlike
#' the other trends, the effect at one unit does not depend on the
#' previous one. The constructor records its arguments. The model
#' evaluates them against the data.
#'
#' @inheritParams AR
#' @param time The unquoted name of the `numeric` or `integer` variable
#'   in `data` that indexes the units, such as sites, plots or times.
#'   Defaults to `time`, as for the other trends.
#'
#'   The values may have any spacing. Each unit's effects follow
#'   \eqn{x_{u, :} \sim MVN(0, \Sigma)}, with \eqn{\Sigma} indexed by
#'   series alone. The gap between two units plays no part. That suits
#'   sites, dropped units, k-fold refits and irregular sampling.
#'
#' @param gr An optional grouping `factor` in `data`. Each of its levels
#'   takes its own correlation matrix among the latent effects. Each matrix
#'   shrinks toward a global one by the weight `alpha_cor_trend`, as
#'   [trend_constructors] sets out. Without `subgr`, the series column
#'   names the series within each level.
#'
#' @param subgr A subgrouping `factor` in `data` naming the units within
#'   each level of `gr`, from which the series are built as
#'   [trend_constructors] describes. For species (`species`) counted at
#'   sites (`site`) in regions (`region`), `time = site`, `gr = region`
#'   and `subgr = species` correlate the species' latent effects within
#'   each region.
#'
#' @return An object of class `mvgam_trend`.
#'
#' @inheritSection RW Identification
#'
#' @references
#' Heaps, S. E. and Jermyn, I. H. (2024). Structured prior
#' distributions for the covariance matrix in latent factor
#' models. \emph{Statistics and Computing}, 34:143.
#' \doi{10.1007/s11222-024-10454-0}
#'
#' @seealso [jsdgam()] fits `ZMVN()` factors across species.
#'   [residual_cor()] and [ordinate()] interpret the fitted
#'   correlations. The
#'   `r mvgam_article("dfm", "dynamic factor vignette")` builds factor
#'   models with a partial `trend_map`. The
#'   `r mvgam_article("idm", "integrated distribution model article")`
#'   shares one latent process across several observation families.
#'
#' @examples
#' \dontrun{
#' # Simulate counts of four series whose latent effects are correlated
#' # at each time point but independent over time.
#' set.seed(2)
#' simdat <- sim_mvgam(
#'   family       = poisson(),
#'   n_series     = 4L,
#'   n_timepoints = 120L,
#'   trend_model  = ZMVN(),
#'   prop_trend   = 0.9
#' )
#'
#' mod <- mvgam(
#'   y ~ 1,
#'   trend_formula = ~ ZMVN(),
#'   data          = simdat$data_train,
#'   family        = poisson(),
#'   chains        = 2,
#'   silent        = 2
#' )
#' summary(mod)
#'
#' # The correlations among the series that ZMVN() estimates
#' rc <- residual_cor(mod)
#' rc
#' plot(rc)
#'
#' # Next: jsdgam() fits ZMVN() factors across many species
#' }
#'
#' @family trend models
#' @export
ZMVN <- function(time = NA, series = NA, gr = NA, subgr = NA,
                 n_lv = NULL, cor = TRUE, trend_map = NULL,
                 df = Inf, centred = FALSE, pooling = NULL) {
  # `cor` is accepted for symmetry with `AR()` and `VAR()`. ZMVN is a
  # multivariate normal whose purpose is the correlation among series.
  checkmate::assert_flag(cor)
  assert_trend_map_input(trend_map)
  if (!cor) {
    stop(insight::format_error(c(
      "'cor = FALSE' is not supported for 'ZMVN()'.",
      x = "ZMVN is a multivariate normal with correlated series.",
      i = "'AR()' and 'RW()' fit independent series."
    )), call. = FALSE)
  }

  create_mvgam_trend(
    "ZMVN",
    df = assert_trend_df(df),
    .time = substitute(time),
    .series = substitute(series),
    .gr = substitute(gr),
    .subgr = substitute(subgr),
    n_lv = n_lv,
    ma = FALSE,
    cor = TRUE,
    trend_map = trend_map,
    centred = centred,
    pooling = pooling
  )
}

# =============================================================================
# Trend constructor helpers
# =============================================================================
# The defaults and checks every trend constructor shares.

#' Get Universal mvgam Trend Defaults
#'
#' @description
#' Returns universal default values that apply to all trend types.
#' Trend-specific defaults should be handled within individual constructors.
#'
#' @return Named list of universal default values
#' @noRd
get_mvgam_trend_defaults <- function() {
  list(
    # Universal variable defaults
    time = "time",
    series = "series",
    gr = "NA",
    subgr = "NA",

    # Universal behavior defaults
    ma = FALSE,
    cor = FALSE,
    centred = FALSE
  )
}

#' Apply mvgam Trend Defaults
#'
#' @description
#' Fills in missing fields in a trend object with the universal
#' defaults, then assigns the validation rules of its trend type.
#'
#' @param trend_obj Partial trend object (list)
#' @return Trend object with all fields filled
#' @noRd
apply_mvgam_trend_defaults <- function(trend_obj) {
  checkmate::assert_list(trend_obj)
  checkmate::assert_character(trend_obj$trend, len = 1, min.chars = 1,
                             null.ok = FALSE, .var.name = "trend_obj$trend")

  # Get universal defaults
  defaults <- get_mvgam_trend_defaults()

  # Apply universal defaults for missing fields
  for (field in names(defaults)) {
    if (!field %in% names(trend_obj)) {
      trend_obj[[field]] <- defaults[[field]]
    }
  }

  trend_obj$validation_rules <- get_default_validation_rules(trend_obj$trend)

  return(trend_obj)
}

#' Validation rules of a trend type
#'
#' @param trend_type Character string, the trend type
#' @return Character vector of validation rule strings, from the
#'   type's registered `requires_regular_intervals`
#' @noRd
get_default_validation_rules <- function(trend_type) {
  checkmate::assert_string(trend_type, min.chars = 1)
  ensure_registry_initialized()
  if (get_trend_info(trend_type)$requires_regular_intervals) {
    return(rule_requires_regular_intervals)
  }
  character(0)
}

#' Create mvgam Trend Object
#'
#' @description
#' Builds the `mvgam_trend` object every trend constructor returns,
#' filling the universal defaults and the trend type's validation
#' rules, then validating it.
#'
#' @param trend_type Registered trend type (e.g., "AR", "RW", "VAR")
#' @param ... Additional trend-specific parameters
#' @param .time Time variable (quoted or unquoted)
#' @param .series Series variable (quoted or unquoted)
#' @param .gr Grouping variable (quoted or unquoted)
#' @param .subgr Subgrouping variable (quoted or unquoted)
#' @param .cap Optional carrying-capacity variable (quoted or unquoted) for
#'   logistic piecewise trends
#' @return mvgam_trend object
#' @noRd
create_mvgam_trend <- function(trend_type, ...,
                               .time = NULL,
                               .series = NULL,
                               .gr = NULL,
                               .subgr = NULL,
                               .cap = NULL) {
  checkmate::assert_string(trend_type, min.chars = 1)

  # Helper to process substituted arguments - handles both quoted and unquoted
  process_arg <- function(x) {
    # An unset constructor argument substitutes to its default, `NA`.
    # A column the user names `gr` or `subgr` is a real column.
    if (is.null(x)) return("NA")
    if (is.character(x)) return(x)
    deparsed <- deparse0(x)
    # Remove surrounding quotes if present (from quoted strings)
    if (grepl('^".*"$', deparsed)) {
      return(substr(deparsed, 2, nchar(deparsed) - 1))
    }
    deparsed
  }

  time_var <- process_arg(.time)
  series_var <- process_arg(.series)
  gr_var <- process_arg(.gr)
  subgr_var <- process_arg(.subgr)
  if (time_var == "NA") time_var <- "time"
  if (series_var == "NA") series_var <- "series"

  trend_obj <- list(
    trend = trend_type,
    time = time_var,
    series = series_var,
    gr = gr_var,
    subgr = subgr_var,
    ...
  )
  # A carrying capacity belongs to the constructor that names one
  if (!is.null(.cap)) {
    cap_var <- process_arg(.cap)
    trend_obj$cap <- if (cap_var == "NA") "cap" else cap_var
  }

  # The arguments the constructors share, checked once for all of
  # them
  checkmate::assert_int(trend_obj$n_lv, lower = 1, null.ok = TRUE,
                        .var.name = "n_lv")
  checkmate::assert_flag(trend_obj$ma, null.ok = TRUE, .var.name = "ma")
  checkmate::assert_flag(trend_obj$cor, null.ok = TRUE, .var.name = "cor")
  checkmate::assert_flag(trend_obj$centred, null.ok = TRUE,
                         .var.name = "centred")
  trend_obj$pooling <- assert_trend_pooling(trend_obj, trend_type)

  # A grouping estimates correlations among the `subgr` units within
  # each level of `gr`. The generated Stan program declares the group
  # correlation parameters whenever `gr` is named, for either value of
  # `cor`. `cor` resolves to TRUE for a grouped trend. An explicit
  # `cor = FALSE` is refused the way `VAR()` and `ZMVN()` refuse it.
  if (named_var(gr_var)) {
    if (isFALSE(trend_obj$cor)) {
      stop(insight::format_error(c(
        "A grouped trend requires correlated innovations.",
        x = paste0(
          "'gr' models correlations among the '", subgr_var,
          "' units within each level of '", gr_var, "'."
        ),
        i = paste0(
          "Drop 'cor = FALSE' to keep the grouping, or drop 'gr' and ",
          "'subgr' for independent per-series innovations."
        )
      )), call. = FALSE)
    }
    trend_obj$cor <- TRUE
  } else if (is.null(trend_obj$cor)) {
    trend_obj$cor <- FALSE
  }

  trend_obj <- apply_mvgam_trend_defaults(trend_obj)

  # Set class
  class(trend_obj) <- "mvgam_trend"

  # Validate the assembled object
  validate_mvgam_trend(trend_obj)

  return(trend_obj)
}



# Validate innovation degrees of freedom supplied to a trend
# constructor. `Inf` gives Gaussian innovations: a t with infinite
# degrees of freedom is a normal. `NA` estimates them. A finite value
# fixes them and must exceed 2. The stationary initialisation of an
# autoregressive trend divides by `sqrt(1 - phi^2)`, which presumes
# the innovations have a finite second moment. A t has one only above
# 2 degrees of freedom.
#' @noRd
assert_trend_df <- function(df) {
  usage <- paste0(
    "Use 'df = Inf' for Gaussian innovations, 'df = NA' to estimate ",
    "the degrees of freedom, or a number above 2 to fix them."
  )
  if (length(df) != 1L || !(is.numeric(df) || is.logical(df))) {
    stop(insight::format_error(c(
      "Argument 'df' must be a single number, 'Inf' or 'NA'.",
      x = paste0("Got an object of class '", class(df)[1], "' of length ",
                 length(df), "."),
      i = usage
    )), call. = FALSE)
  }
  if (is.na(df)) {
    return(NA_real_)
  }
  df <- as.numeric(df)
  if (is.infinite(df)) {
    if (df < 0) {
      stop(insight::format_error(c(
        "Argument 'df' must be positive.",
        x = "Got '-Inf'.",
        i = usage
      )), call. = FALSE)
    }
    return(Inf)
  }
  if (df <= 2) {
    stop(insight::format_error(c(
      "Argument 'df' must be greater than 2.",
      x = paste0("Got 'df = ", df, "'."),
      x = paste0("At or below 2 the innovations have infinite variance ",
                 "and the stationary start is undefined.")
    )), call. = FALSE)
  }
  df
}
