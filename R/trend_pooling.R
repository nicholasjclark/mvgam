#' The pooling modes of a trend parameter
#'
#' `"none"` gives each series its own value under the parameter's own
#' prior. `"shared"` samples one value for every series, or for every
#' series of a group. `"hierarchical"` draws each series' value from a
#' population distribution whose mean and scale are sampled.
#'
#' @format Character vector
#' @noRd
TREND_POOLING_MODES <- c("none", "shared", "hierarchical")


#' Check a trend constructor's `pooling` argument
#'
#' A component of an optional term pools only with the term in the
#' model: `ma` with `ma = TRUE`, `damping` with `damped = TRUE` and
#' `season` with a `season`. One mode, given as a string, sets every
#' component whose term the trend holds.
#'
#' @param trend_obj The constructor's specification, holding `pooling`
#' @param trend_type The constructor's trend type, such as `"AR"`
#' @return The `pooling` list, with every mode checked and a string
#'   expanded. NULL gives an empty list.
#' @noRd
assert_trend_pooling <- function(trend_obj, trend_type) {
  checkmate::assert_list(trend_obj)
  checkmate::assert_string(trend_type, min.chars = 1L)
  pooling <- trend_obj$pooling
  if (is.null(pooling)) {
    return(list())
  }
  allowed <- trend_pooling_components(trend_type)
  # One mode sets every component whose term the trend holds
  if (is.character(pooling)) {
    checkmate::assert_choice(pooling, TREND_POOLING_MODES,
                             .var.name = "pooling")
    held <- setdiff(allowed, names(absent_pooling_terms(trend_obj)))
    return(stats::setNames(as.list(rep(pooling, length(held))), held))
  }
  checkmate::assert_list(pooling, names = "unique", .var.name = "pooling")
  unknown <- setdiff(names(pooling), allowed)
  if (length(unknown)) {
    stop(insight::format_error(c(
      paste0("Pooling '", unknown[1L], "' is not supported for ",
             trend_type, "()."),
      i = if (length(allowed)) {
        paste0(trend_type, "() pools ",
               paste0("'", allowed, "'", collapse = ", "), ".")
      } else {
        paste0(trend_type, "() has no parameters to pool.")
      }
    )), call. = FALSE)
  }
  for (component in names(pooling)) {
    checkmate::assert_choice(pooling[[component]], TREND_POOLING_MODES,
                             .var.name = paste0("pooling$", component))
  }
  absent <- absent_pooling_terms(trend_obj)
  missing_term <- intersect(names(pooling), names(absent))
  if (length(missing_term)) {
    term <- absent[[missing_term[1L]]]
    stop(insight::format_error(c(
      paste0("Pooling '", missing_term[1L], "' requires ", term, "."),
      i = paste0("Add ", term, " or drop 'pooling$", missing_term[1L],
                 "'.")
    )), call. = FALSE)
  }
  pooling
}


#' The optional terms a trend specification leaves out
#'
#' @param trend_obj A trend specification
#' @return Named character vector: each pooling component whose term is
#'   absent, with the argument that adds the term
#' @noRd
absent_pooling_terms <- function(trend_obj) {
  checkmate::assert_list(trend_obj)
  terms <- c(ma = "ma = TRUE", damping = "damped = TRUE",
             season = "a 'season'")
  terms[c(!isTRUE(trend_obj$ma), !isTRUE(trend_obj$damped),
          is.null(trend_obj$season))]
}


#' The parameters a trend type can pool
#'
#' @param trend_type A registered trend type
#' @return Character vector of component names
#' @noRd
trend_pooling_components <- function(trend_type) {
  checkmate::assert_string(trend_type, min.chars = 1L)
  ensure_registry_initialized()
  get_trend_info(trend_type)$pooling_components %||% character(0L)
}


#' How a trend specification pools one component
#'
#' A fit saved by mvgam 2.0.0 records the AR coefficients' mode as
#' `coef_sharing`.
#'
#' @param spec A trend specification
#' @param component A component name, such as `"sigma"`
#' @return One of `TREND_POOLING_MODES`
#' @noRd
pooling_mode <- function(spec, component) {
  checkmate::assert_list(spec)
  checkmate::assert_string(component, min.chars = 1L)
  mode <- spec$pooling[[component]]
  if (is.null(mode) && identical(component, "ar")) {
    mode <- spec$coef_sharing
  }
  mode %||% "none"
}


#' The support of a trend parameter that pools
#'
#' One record of each pooled parameter's support serves the Stan
#' builder and the default priors of its companions.
#'
#' @param name The parameter's Stan name, such as `"sigma_trend"`
#' @param trend_type The trend type, or NULL
#' @return List of two elements. `support` is one of `"positive"`,
#'   `"signed"`, `"interval"` or `"real"`. `bounds` holds the numeric
#'   bounds of an interval. NULL for a parameter that does not pool.
#' @noRd
pooled_base <- function(name, trend_type = NULL) {
  checkmate::assert_string(name)
  checkmate::assert_string(trend_type, null.ok = TRUE)
  positive <- c("sigma_trend", "sigma_group_trend", "sigma_slope_trend",
                "sigma_season_trend", "changepoint_scale_trend")
  # A continuous-time damping is raised to a real power, which needs it
  # strictly inside the unit interval
  if (name == "ar1_trend" && identical(trend_type, "CAR")) {
    return(list(support = "interval", bounds = c(0.001, 0.999)))
  }
  if (name == "ar1_slope_trend") {
    return(list(support = "interval", bounds = c(0, 1)))
  }
  support <- if (name %in% positive) {
    "positive"
  } else if (grepl("^ar[0-9]+(_pacf)?_trend$", name) ||
             name == "theta1_trend") {
    "signed"
  } else if (name == "k_trend") {
    "real"
  }
  if (!is.null(support)) list(support = support, bounds = NULL)
}


#' The Stan text of a parameter's support
#'
#' @param support,bounds From `pooled_base()`
#' @return A list of two elements. `constraint` is the declaration's
#'   Stan constraint, such as `"<lower=0>"`. `link` is a function from
#'   the Stan expression of an unconstrained value to the Stan
#'   expression of the parameter.
#' @noRd
pooled_support <- function(support, bounds = NULL) {
  checkmate::assert_choice(support,
                           c("positive", "signed", "interval", "real"))
  switch(
    support,
    positive = list(
      constraint = "<lower=0>",
      link = function(x) paste0("exp(", x, ")")
    ),
    signed = list(
      constraint = "<lower=-1, upper=1>",
      link = function(x) paste0("tanh(", x, ")")
    ),
    interval = {
      checkmate::assert_numeric(bounds, len = 2L, any.missing = FALSE,
                                sorted = TRUE)
      lb <- format(bounds[1L])
      width <- format(bounds[2L] - bounds[1L])
      list(
        constraint = paste0("<lower=", lb, ", upper=", format(bounds[2L]),
                            ">"),
        link = function(x) {
          scaled <- paste0("inv_logit(", x, ")")
          if (bounds[1L] == 0 && bounds[2L] == 1) {
            return(scaled)
          }
          paste0(lb, " + ", width, " * ", scaled)
        }
      )
    },
    real = list(constraint = "", link = function(x) x)
  )
}


#' The Stan names of a pooled parameter's companions
#'
#' A parameter `sigma_trend` pools through `mu_sigma_trend`,
#' `tau_sigma_trend` and the standard normal `sigma_raw_trend`. Shared,
#' it samples `shared_sigma_trend`.
#'
#' @param name The parameter's Stan name, ending in `_trend`
#' @return Named character vector: `mu`, `tau`, `raw` and `shared`
#' @noRd
pooled_names <- function(name) {
  checkmate::assert_string(name, pattern = "_trend$")
  c(mu = paste0("mu_", name), tau = paste0("tau_", name),
    raw = sub("_trend$", "_raw_trend", name), shared = paste0("shared_", name))
}


#' Stanvars of one per-series trend parameter under its pooling mode
#'
#' Every mode keeps the parameter's own name, which the rest of the
#' program and every post-fit reader use. A derived value's stanvar is
#' named `pooled_<name>`, which `sort_stanvars()` places before every
#' other transformed parameter. Under `"none"` it is sampled directly.
#' Under `"shared"` one value is sampled per pool and copied to the
#' pool's series. Under `"hierarchical"` each series' value is
#' `link(mu + tau * raw)` with `raw` standard normal. This non-centred
#' form keeps one geometry however strongly the series pool. The link
#' maps the real line onto the parameter's support, which leaves no
#' truncation term to compute. `pooled_base()` gives the support.
#'
#' A positive parameter with a `unit` is sampled in units of that
#' datum. A random start on the unconstrained scale then lies within a
#' few units of zero. Under `"none"` and `"shared"` the sampled value
#' is rescaled, which needs no Jacobian adjustment for the prior on
#' the parameter. Under `"hierarchical"` the population mean takes the
#' offset `log(unit)`, which changes its sampling scale alone. A real
#' parameter with a `multiplier` is sampled in those units under every
#' mode. Its population scale `tau` is a rescaled draw in the same
#' units.
#'
#' Three layouts hold the series:
#' * `"vector"`: a `vector[dim]`, one pool of every series. An
#'   ungrouped trend takes it by default.
#' * `"members"`: a `vector[dim]` pooled within each group of
#'   `group_members_trend`. A grouped trend takes it by default.
#' * `"array"`: an `array[N_groups_trend] vector[dim]`, one vector per
#'   group, pooled within each.
#'
#' @param name The parameter's Stan name, such as `"sigma_trend"`
#' @param mode One of `TREND_POOLING_MODES`
#' @param dim Stan expression of the number of series, or of the series
#'   per group under `"array"`
#' @param layout One of `"vector"`, `"members"` or `"array"`. The
#'   default follows the grouping of `trend_obj`.
#' @param unit For a positive parameter, the Stan name of a positive
#'   datum it is sampled in units of, or NULL
#' @param multiplier For a real parameter, a Stan expression it is
#'   sampled in units of, or NULL
#' @param prior A `brmsprior` or NULL
#' @param trend_obj The trend specification, for its type, grouping and
#'   default priors
#' @return A stanvars object
#' @noRd
pooled_parameter_stanvars <- function(name, mode = "none",
                                      dim = "N_lv_trend", layout = NULL,
                                      unit = NULL, multiplier = NULL,
                                      prior = NULL, trend_obj = NULL) {
  checkmate::assert_string(name, pattern = "_trend$")
  checkmate::assert_choice(mode, TREND_POOLING_MODES)
  checkmate::assert_string(dim, min.chars = 1L)
  checkmate::assert_string(unit, min.chars = 1L, null.ok = TRUE)
  checkmate::assert_string(multiplier, min.chars = 1L, null.ok = TRUE)
  checkmate::assert_class(prior, "brmsprior", null.ok = TRUE)
  checkmate::assert_list(trend_obj, null.ok = TRUE)
  base <- pooled_base(name, trend_obj$trend)
  if (is.null(base) ||
      (!is.null(unit) && base$support != "positive") ||
      (!is.null(multiplier) && base$support != "real")) {
    stop_mvgam_fault(
      paste0("'", name, "' has no pooled form with these arguments."),
      "A unit takes a positive parameter and a multiplier a real one."
    )
  }
  layout <- layout %||%
    if (named_var(trend_obj$gr)) "members" else "vector"
  checkmate::assert_choice(layout, c("vector", "members", "array"))
  sup <- pooled_support(base$support, base$bounds)
  constraint <- if (is.null(multiplier)) {
    sup$constraint
  } else {
    paste0("<multiplier=", multiplier, ">")
  }
  nm <- pooled_names(name)
  groups <- "N_groups_trend"

  # A value per series, declared in the layout's shape
  per_series <- function(constraint, par, rhs = NULL) {
    type <- if (layout == "array") {
      paste0("array[", groups, "] vector", constraint, "[", dim, "]")
    } else {
      paste0("vector", constraint, "[", dim, "]")
    }
    paste0(type, " ", par, if (!is.null(rhs)) paste0(" = ", rhs), ";")
  }
  # A value per pool: one per group, or one for every series
  grouped <- layout != "vector"
  per_pool <- function(constraint, par, rhs = NULL) {
    type <- if (grouped) {
      paste0("vector", constraint, "[", groups, "]")
    } else {
      paste0("real", constraint)
    }
    paste0(type, " ", par, if (!is.null(rhs)) paste0(" = ", rhs), ";")
  }
  at_pool <- if (grouped) "[g_idx]" else ""
  # Fills the parameter from a Stan expression of `g_idx`, the pool
  fill <- function(rhs) {
    switch(
      layout,
      vector = paste0(name, " = ", rhs, ";"),
      array = paste0("for (g_idx in 1:", groups, ") {\n  ", name,
                     "[g_idx] = ", rhs, ";\n}"),
      members = paste0("for (g_idx in 1:", groups, ") {\n  ", name,
                       "[group_members_trend[g_idx]] = ", rhs, ";\n}")
    )
  }
  # A statement over every value of a parameter held in the layout
  each_group <- function(statement) {
    paste0("for (g_idx in 1:", groups, ") { ", statement, " }")
  }
  series_prior <- function(par) {
    if (layout != "array") {
      return(trend_prior_line(par, prior, trend_obj = trend_obj))
    }
    line <- trend_prior_line(paste0("to_vector(", par, "[g_idx])"), prior,
                             class = par, trend_obj = trend_obj)
    if (length(line)) each_group(line)
  }
  derived <- function(scode) {
    brms::stanvar(name = paste0("pooled_", name), scode = scode,
                  block = "tparameters")
  }
  parameters <- function(scode, stanvar_name) {
    brms::stanvar(name = stanvar_name, scode = scode, block = "parameters")
  }
  # A positive draw in units of `scale`, with the parameter it rescales
  # to. `declare()` gives both their shape. A fixed rescaling leaves the
  # prior on the parameter without a Jacobian adjustment.
  rescaled <- function(declare, par, scale) {
    draw <- sub("_trend$", "_raw_trend", par)
    list(
      draw = declare("<lower=0>", draw),
      value = paste0("// ", par, " in units of ", scale, "\n",
                     declare("<lower=0>", par, paste0(scale, " * ", draw)))
    )
  }

  if (mode == "none") {
    own_prior <- prior_stanvar(series_prior(name), paste0(name, "_prior"))
    if (is.null(unit)) {
      return(combine_stanvars(
        parameters(per_series(constraint, name), name), own_prior
      ))
    }
    draw <- rescaled(per_series, name, unit)
    return(combine_stanvars(
      parameters(draw$draw, name), derived(draw$value), own_prior
    ))
  }

  if (mode == "shared") {
    shared <- nm[["shared"]]
    # The shared value takes the per-series prior unless its own class
    # has one
    own <- trend_prior_line(shared, prior, trend_obj = trend_obj)
    shared_prior <- prior_stanvar(
      if (length(own)) own else {
        trend_prior_line(shared, prior, class = name, trend_obj = trend_obj)
      },
      paste0(shared, "_prior")
    )
    count <- if (layout == "members") "N_subgroups_trend" else dim
    copies <- paste0(per_series(sup$constraint, name), "\n",
                     fill(paste0("rep_vector(", shared, at_pool, ", ",
                                 count, ")")))
    if (is.null(unit)) {
      return(combine_stanvars(
        parameters(per_pool(constraint, shared), shared),
        derived(copies),
        shared_prior
      ))
    }
    draw <- rescaled(per_pool, shared, unit)
    return(combine_stanvars(
      parameters(draw$draw, shared),
      derived(paste0(draw$value, "\n", copies)),
      shared_prior
    ))
  }

  raw_at <- switch(layout,
    vector = nm[["raw"]],
    array = paste0(nm[["raw"]], "[g_idx]"),
    members = paste0(nm[["raw"]], "[group_members_trend[g_idx]]")
  )
  # The population mean lies on the link's scale, the whole real line.
  # A unit or a multiplier sets its sampling scale alone.
  mu_constraint <- if (!is.null(unit)) {
    paste0("<offset=log(", unit, ")>")
  } else if (!is.null(multiplier)) {
    constraint
  } else {
    ""
  }
  # A multiplier also sets the units of the population scale
  tau <- if (!is.null(multiplier)) {
    rescaled(per_pool, nm[["tau"]], multiplier)
  } else {
    list(draw = per_pool("<lower=0>", nm[["tau"]]))
  }
  # Written as a density, which `mvgam_stancode_prior_rows()` leaves
  # out of the prior table for a `_raw_trend` draw. Its normalising
  # constant stays, as in every other mvgam prior statement.
  raw_prior <- paste0("target += std_normal_lpdf(", nm[["raw"]],
                      if (layout == "array") "[g_idx]", ");")
  combine_stanvars(
    parameters(
      paste(per_pool(mu_constraint, nm[["mu"]]), tau$draw,
            per_series("", nm[["raw"]]), sep = "\n"),
      paste0(name, "_pool")
    ),
    derived(paste0(
      if (!is.null(tau$value)) paste0(tau$value, "\n"),
      "// Each series' value from its population, non-centred\n",
      per_series(sup$constraint, name), "\n",
      fill(sup$link(paste0(nm[["mu"]], at_pool, " + ", nm[["tau"]],
                           at_pool, " * ", raw_at)))
    )),
    prior_stanvar(
      c(trend_prior_line(nm[["mu"]], prior, trend_obj = trend_obj),
        trend_prior_line(nm[["tau"]], prior, trend_obj = trend_obj),
        if (layout == "array") each_group(raw_prior) else raw_prior),
      paste0(name, "_pool_prior")
    )
  )
}


#' Carry `AR(coef_sharing)` into `pooling`
#'
#' `coef_sharing` is the deprecated spelling of `pooling$ar`.
#'
#' @param coef_sharing The `AR()` argument, or NULL
#' @param pooling The `AR()` argument, or NULL
#' @return `pooling`, holding the mode of `coef_sharing` as `ar`
#' @noRd
ar_pooling_from_coef_sharing <- function(coef_sharing, pooling) {
  if (is.null(coef_sharing)) {
    return(pooling)
  }
  checkmate::assert_choice(coef_sharing, TREND_POOLING_MODES)
  # One mode given as a string sets `ar` with every other component
  ar <- if (is.character(pooling)) pooling else pooling$ar
  if (!is.null(ar) && !identical(ar, coef_sharing)) {
    stop(insight::format_error(c(
      "Arguments 'coef_sharing' and 'pooling' disagree on 'ar'.",
      x = paste0("Got coef_sharing = '", coef_sharing, "' and '", ar,
                 "' from 'pooling'."),
      i = "Drop 'coef_sharing'. 'pooling' replaces it."
    )), call. = FALSE)
  }
  warn_once(c(
    "Argument 'coef_sharing' of 'AR()' is deprecated.",
    i = paste0("Use pooling = list(ar = '", coef_sharing, "').")
  ), id = "mvgam_coef_sharing_deprecated")
  if (is.character(pooling)) {
    return(pooling)
  }
  checkmate::assert_list(pooling, names = "unique", null.ok = TRUE)
  pooling$ar <- coef_sharing
  pooling
}


#' The pooled components of a trend, for `print()`
#'
#' @param spec A trend specification
#' @return A string such as `"sigma (hierarchical), ar (shared)"`, or
#'   `""` for a trend that pools nothing
#' @noRd
trend_pooling_summary <- function(spec) {
  checkmate::assert_list(spec)
  components <- trend_pooling_components(spec$trend)
  modes <- vapply(components, pooling_mode, character(1L), spec = spec)
  pooled <- modes != "none"
  paste0(components[pooled], " (", modes[pooled], ")", collapse = ", ")
}


#' The methods text describing a trend's pooling
#'
#' @param spec A trend specification
#' @return A sentence for each pooling mode in use, or an empty string
#' @noRd
pooling_cite_text <- function(spec) {
  checkmate::assert_list(spec)
  nouns <- c(sigma = "innovation SDs", ar = "autoregressive coefficients",
             ma = "moving-average coefficients",
             slope = "SDs of the slope shocks",
             season = "SDs of the seasonal shocks",
             damping = "slope dampings", rate = "base growth rates",
             changepoint = "scales of the changepoint effects")
  components <- trend_pooling_components(spec$trend)
  modes <- vapply(components, pooling_mode, character(1L), spec = spec)
  within <- if (named_var(spec$gr)) {
    paste0(" within each level of ", spec$gr)
  } else {
    ""
  }
  listed <- function(mode) {
    hit <- unname(nouns[components[modes == mode]])
    if (length(hit) == 0L) return(NULL)
    paste0(toupper(substr(hit[1L], 1L, 1L)), substring(hit[1L], 2L),
           if (length(hit) > 1L) paste0(", ", paste(hit[-1L], collapse = ", ")))
  }
  shared <- listed("shared")
  hier <- listed("hierarchical")
  if (is.null(shared) && is.null(hier)) return("")
  paste0(
    if (!is.null(shared)) {
      paste0(" ", sub(", ([^,]+)$", " and \\1", shared),
             " took one value for every series", within, ".")
    },
    if (!is.null(hier)) {
      paste0(" ", sub(", ([^,]+)$", " and \\1", hier),
             " were drawn for each series", within, " from a population ",
             "normal on the link scale, with estimated mean and SD, in ",
             "non-centred form (Papaspiliopoulos et al. 2007).")
    }
  )
}


#' Default priors of a pooled parameter's companions
#'
#' Each default follows from the parameter's own default prior, which
#' keeps one source for every trend's parameters.
#' * `shared_<name>` takes the parameter's default.
#' * `mu_<name>` takes `normal(link^-1(m), s / sqrt(2))`, where `m` is
#'   the median of the parameter's default and `link^-1` the inverse of
#'   the link `pooled_support()` gives: the log of a scale, the inverse
#'   hyperbolic tangent of a coefficient on (-1, 1), the logit of a
#'   damping or the identity for a real parameter. `s` is the default's
#'   spread on that scale, half the distance between its 16% and 84%
#'   quantiles.
#' * `tau_<name>` takes `normal(0, s / sqrt(2))`, truncated at zero.
#'
#' Each series' value then has a marginal prior about as wide as the
#' unpooled default.
#'
#' @param param_name A prior class
#' @param trend_obj An `mvgam_trend`, or NULL
#' @return List of `prior`, `lb` and `ub`, or NULL for a class that is
#'   no pooled companion
#' @noRd
pooled_default_prior <- function(param_name, trend_obj = NULL) {
  checkmate::assert_string(param_name)
  role <- regmatches(param_name, regexpr("^(mu|tau|shared)_", param_name))
  if (!length(role)) {
    return(NULL)
  }
  name <- substring(param_name, nchar(role) + 1L)
  base <- pooled_base(name, trend_obj$trend)
  if (is.null(base)) {
    return(NULL)
  }
  own <- get_default_trend_parameter_prior(name, trend_obj)
  if (role == "shared_") {
    return(own)
  }
  bounds <- base$bounds %||% switch(base$support,
                                    positive = c(0, Inf),
                                    signed = c(-1, 1),
                                    real = c(-Inf, Inf))
  to_link <- switch(
    base$support,
    positive = log,
    signed = atanh,
    interval = function(x) stats::qlogis((x - bounds[1L]) / diff(bounds)),
    real = identity
  )
  # The default's centre on the link scale is its median. Its spread is
  # half the distance between its 16% and 84% quantiles, one SD for a
  # normal. A population mean and SD with SD `spread / sqrt(2)` each give
  # each series a marginal prior about as wide as the default.
  linked <- to_link(prior_quantile(own$prior, bounds,
                                   c(0.5, stats::pnorm(c(-1, 1)))))
  hyper_sd <- signif(diff(linked[2:3]) / 2 / sqrt(2), 2)
  centre <- if (role == "mu_") signif(linked[1L], 4) else 0
  list(prior = paste0("normal(", centre, ", ", hyper_sd, ")"),
       lb = if (role == "tau_") "0" else "", ub = "")
}


#' Quantiles of a default trend prior on its support
#'
#' @param law A Stan distribution among the defaults of the trend
#'   parameters: `inv_gamma(a, b)`, `gamma(a, b)`, `beta(a, b)` or
#'   `normal(m, s)`. A normal law is truncated to `bounds`.
#' @param bounds Numeric lower and upper bounds of the support
#' @param p Numeric probabilities
#' @return Numeric quantiles inside `bounds`, along `p`
#' @noRd
prior_quantile <- function(law, bounds, p) {
  checkmate::assert_string(law, min.chars = 1L)
  checkmate::assert_numeric(bounds, len = 2L, any.missing = FALSE,
                            sorted = TRUE)
  checkmate::assert_numeric(p, lower = 0, upper = 1, any.missing = FALSE)
  if (identical(law, "std_normal()")) law <- "normal(0, 1)"
  parts <- regmatches(law, regexec("^([a-z_]+)\\((.*)\\)$", law))[[1L]]
  args <- as.numeric(strsplit(parts[3L], ",", fixed = TRUE)[[1L]])
  switch(
    parts[2L],
    inv_gamma = args[2L] / stats::qgamma(1 - p, args[1L]),
    gamma = stats::qgamma(p, args[1L], rate = args[2L]),
    beta = stats::qbeta(p, args[1L], args[2L]),
    normal = {
      ends <- stats::pnorm(bounds, args[1L], args[2L])
      stats::qnorm(ends[1L] + p * diff(ends), args[1L], args[2L])
    },
    stop_mvgam_fault(
      paste0("No quantile is defined for the prior '", law, "'."),
      "A pooled parameter takes its population from its default's quantiles."
    )
  )
}


#' The Stan names a pooled parameter saves
#'
#' The parameter keeps its name under every mode. `"shared"` adds the
#' sampled value. `"hierarchical"` adds the population mean and scale.
#' Their standard normal draws are working values, hidden from every
#' summary.
#'
#' @param base The parameter's Stan names, such as `"sigma_trend"`
#' @param mode One of `TREND_POOLING_MODES`
#' @return Character vector
#' @noRd
pooled_monitor_names <- function(base, mode = "none") {
  checkmate::assert_character(base, pattern = "_trend$")
  checkmate::assert_choice(mode, TREND_POOLING_MODES)
  switch(
    mode,
    none = base,
    shared = c(paste0("shared_", base), base),
    hierarchical = c(base, paste0("mu_", base), paste0("tau_", base))
  )
}
