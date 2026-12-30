#' Display conditional effects of predictors for mvgam models
#'
#' Plots how the prediction changes with each predictor, holding the
#' other predictors at typical values. Predictors of the observation
#' and trend formulas both count, as do interactions of up to three
#' terms. Each effect gets one panel, drawn by
#' [marginaleffects::plot_predictions()].
#'
#' @param x A fitted `mvgam` object. The `plot()`, `print()` and
#'   `as.data.frame()` methods take the `mvgam_conditional_effects`
#'   object that `conditional_effects()` returns.
#' @param effects Optional character vector of effects to plot. If
#'   `NULL` (the default), all main effects and interactions in the
#'   formulas are detected automatically. A panel of the detection
#'   probability, the latent state or a `dpar` takes only the effects
#'   of that quantity's own formulas. The state's formulas include the
#'   trend formula.
#' @param type Scale of predictions. One of `"response"` (outcome
#'   scale with observation-process noise), `"link"` (link-scale
#'   linear predictor), `"expected"` (E\[Y\]; default), or one of
#'   the family-specific scales handled by [predict.mvgam()]:
#'   `"variance"`, `"latent_state"`, `"detection"`. For [occ()],
#'   [nmix()] and [distsamp()], `"latent_state"` plots the state apart
#'   from detection: the probability of occupancy `psi`, or the
#'   expected abundance `lambda`. `"detection"` plots the detection
#'   probability: `p`, or the probability of recording an individual
#'   in a [distsamp()] strip.
#' @param points Logical or numeric. If `TRUE` (or a non-zero alpha
#'   between 0 and 1), raw observations are overlaid on the plot.
#'   The overlay applies where the drawn quantity shares the
#'   observations' scale, which covers `type = "response"` and
#'   `type = "expected"`.
#' @param rug Logical. If `TRUE`, rug tick marks are drawn along the
#'   axes, on the same scales the points overlay applies to.
#' @param process_error Logical. Passed to `plot_predictions()` /
#'   `get_predict.mvgam`. With the default `FALSE` the trend
#'   contributes its covariate part. The panel then shows the
#'   covariate effect with the latent process held out. `TRUE` adds
#'   innovations drawn from the trend's long-run spread. The band then
#'   widens by that spread.
#' @param series Which series the panels show. `NULL` (the default)
#'   draws one panel per effect at the reference series, as brms does
#'   for a grouping factor. A factor model whose `trend_formula` uses
#'   [lv_axis()] gives each series its own effect. `NULL` then draws a
#'   panel per series. `"all"` draws a panel per series for any model.
#'   Names or integer positions choose the series to draw. One series
#'   fills the panel. Several take a panel each. `points` then shows
#'   the observations of the series drawn.
#' @param dpar Character naming a distributional parameter with a
#'   formula of its own, such as `sigma` in `bf(y ~ x, sigma ~ z)`. The
#'   panels then draw that parameter in place of the response, as
#'   [posterior_epred.mvgam()] returns it. `type = "expected"` (the
#'   default) and `"response"` draw it on its own scale, `"link"` on its
#'   link scale. The parameter is off the observations' scale. `points`
#'   and `rug` then draw nothing.
#' @param conditions Optional named list of values at which to hold
#'   other covariates, such as `list(area = 1)`. Each panel predicts at
#'   these values in place of the covariate's mean or most common
#'   level. A covariate given several values draws a line for each, as
#'   a second effect does. An offset held at 1 puts a density on a
#'   per-unit scale.
#' @inheritParams forecast.mvgam
#' @param ... For `conditional_effects()`, further arguments of
#'   [marginaleffects::plot_predictions()]. A name that function does
#'   not take is refused. The `plot()` and `print()` methods ignore
#'   them. `as.data.frame()` refuses them.
#'
#' @return An object of class `mvgam_conditional_effects`: a named
#'   list with one `ggplot` per effect, drawn by the `plot` and
#'   `print` methods.
#'
#' @seealso [marginaleffects::predictions()] returns the plotted
#'   values as a data frame. [marginaleffects::avg_slopes()] and
#'   [marginaleffects::avg_comparisons()] summarise effects as numbers.
#'   [posterior_epred.mvgam()] computes the expected values the panels
#'   draw. [pp_check.mvgam()] checks the fit against the data. The
#'   `r mvgam_article("mvgam_overview", "overview vignette")` interprets
#'   effects in both formulas.
#'
#' @references
#' Arel-Bundock, V., Greifer, N. and Heiss, A. (2024). How to
#' interpret statistical models using marginaleffects for R and
#' Python. \emph{Journal of Statistical Software}, 111(9):1-32.
#' \doi{10.18637/jss.v111.i09}
#'
#' @examples
#' \dontrun{
#' set.seed(13)
#' simdat <- sim_mvgam(family = poisson(), n_series = 1L,
#'                      n_timepoints = 120L, trend_model = AR())
#' mod <- mvgam(y ~ 1, trend_formula = ~ s(x, k = 5) + AR(p = 1),
#'               data    = simdat$data_train,
#'               family  = poisson(),
#'               chains  = 2, silent = 2)
#'
#' # The effect of x on the expected count, with the observations
#' conditional_effects(mod, points = TRUE)
#'
#' # The same effect on the log link scale
#' conditional_effects(mod, type = "link")
#'
#' # A covariate of the observation SD, drawn as the SD itself
#' gaus <- sim_mvgam(family = gaussian(), n_series = 1L,
#'                   n_timepoints = 120L, trend_model = AR())$data_train
#' gaus$weather <- rnorm(nrow(gaus))
#' mod_sigma <- mvgam(bf(y ~ 1, sigma ~ weather),
#'                    trend_formula = ~ s(x, k = 5) + AR(p = 1),
#'                    data = gaus, family = gaussian(),
#'                    chains = 2, silent = 2)
#' conditional_effects(mod_sigma, effects = "weather", dpar = "sigma")
#'
#' # The average slope of the expected count with respect to x
#' marginaleffects::avg_slopes(mod, variables = "x", type = "expected")
#'
#' # Next: marginaleffects::plot_predictions() draws custom effect
#' # displays, such as one covariate conditional on another
#' }
#'
#' @author Nicholas J Clark
#' @family predictions
#' @method conditional_effects mvgam
#' @export
#' @importFrom brms conditional_effects
conditional_effects.mvgam <- function(x,
                                      effects = NULL,
                                      type = "expected",
                                      points = FALSE,
                                      rug = FALSE,
                                      process_error = FALSE,
                                      series = NULL,
                                      resp = NULL,
                                      dpar = NULL,
                                      ...,
                                      conditions = NULL) {
  checkmate::assert_class(x, "mvgam")
  require_fitted_model(x, "conditional_effects")
  checkmate::assert_character(effects, null.ok = TRUE)
  checkmate::assert_list(conditions, names = "unique", min.len = 1L,
                         null.ok = TRUE)
  checkmate::assert_logical(process_error, len = 1L)
  # `resp` selects one response of a multivariate fit. Univariate fits
  # ignore it.
  checkmate::assert_string(resp, null.ok = TRUE)
  checkmate::assert_string(dpar, null.ok = TRUE)

  # `resp = NULL` on a multivariate fit returns a named list with one
  # `mvgam_conditional_effects` per response, as residuals.mvgam and
  # pp_check.mvgam do. The wrapper takes the same class. `plot()`,
  # `print()` and `as.data.frame()` then accept either shape.
  fan <- mv_resp_fan_out(x, resp, class = "mvgam_conditional_effects")
  if (!is.null(fan)) {
    # Each response draws the effects its own formula and the trend
    # formula hold. A response with no such effect is left out.
    kept <- lengths(fan) > 0L
    if (!any(kept) && !is.null(effects)) {
      stop(insight::format_error(c(
        "The named effects appear in none of the model's formulas.",
        x = paste0("Named: ", paste(effects, collapse = ", "), "."),
        i = "'conditional_effects(fit)' draws every effect of each response."
      )), call. = FALSE)
    }
    attrs <- attributes(fan)
    fan <- fan[kept]
    attributes(fan) <- c(attributes(fan),
                         attrs[setdiff(names(attrs), "names")])
    return(fan)
  }
  type <- match.arg(
    type,
    c("response", "link", "expected",
      "variance", "latent_state", "detection")
  )
  type <- dpar_prediction_type(type, dpar)
  # Family-specific types are valid only for the families that
  # register them on `attr(family, "mvgam_predict_types")`.
  # predict.mvgam lists a family's types when it refuses one. A family
  # without closure units is refused here, before marginaleffects
  # reports the failure in its own words.
  if (type %in% c("latent_state", "detection")) {
    require_closure_unit_predict_type(x$family, type)
  }
  # `series` takes NULL, "all", names or positions. One checkmate
  # assertion cannot validate all four. `resolve_series_arg()`
  # validates each form and raises a typed error.
  series_mode <- resolve_series_arg(series, x)

  # Observation rugs and overlaid points apply where the drawn
  # quantity shares the observations' scale. The fan-out above leaves
  # one response in scope on a multivariate fit, which supplies the
  # column the points come from.
  obs_scale <- on_observation_scale(type) && is.null(dpar)
  points_alpha <- 0
  if (obs_scale) {
    if (isTRUE(points)) {
      points_alpha <- 0.5
    } else if (is.numeric(points) && length(points) == 1L &&
               points > 0 && points <= 1) {
      points_alpha <- as.numeric(points)
    }
  }
  if (!obs_scale) rug <- FALSE

  # Each response of a multivariate fit offers the effects of its own
  # formula and of the shared trend formula
  detected <- detect_conditional_effects(x, resp = resp)
  cond_labs <- if (is.null(effects)) {
    drawn <- drawn_effects(x, detected, type, dpar, resp)
    # A response of a multivariate fit with no such effect returns an
    # empty result, which the fan-out above leaves out
    if (!length(drawn) && length(detected) &&
          !inherits(x$formula, "mvbrmsformula")) {
      stop(insight::format_error(c(
        "The quantity drawn is constant over the model's covariates.",
        x = paste0("The formulas of ",
                   paste0("'", attr(drawn, "dpars"), "'", collapse = ", "),
                   " hold an intercept alone."),
        i = "summary() reports its estimate."
      )), call. = FALSE)
    }
    drawn
  } else {
    lapply(as.character(effects), function(e) {
      with_series_grouping(strsplit(e, ":")[[1L]], detected,
                           axis_vars(x)$series_var)
    })
  }
  # One response of a multivariate fit draws the named effects its own
  # formula and the trend formula hold. An effect it lacks would draw
  # a flat line at the response's mean.
  if (!is.null(effects) && !is.null(resp)) {
    own_vars <- c(unlist(detected, use.names = FALSE),
                  axis_vars(x)$series_var)
    cond_labs <- cond_labs[vapply(cond_labs, function(g) {
      all(g %in% own_vars)
    }, logical(1L))]
  }

  if (any(lengths(cond_labs) > 3L)) {
    stop(insight::format_error(c(
      "Effects of more than three variables are not supported.",
      i = cli::format_inline(paste0(
        "Use {.fn marginaleffects::plot_predictions} directly to ",
        "build the higher-order plot."
      ))
    )), call. = FALSE)
  }

  if (length(cond_labs) == 0L) {
    out <- list()
    class(out) <- "mvgam_conditional_effects"
    return(out)
  }

  # marginaleffects caps `condition` at three variables. Faceting by
  # series adds a fourth to a three-variable effect.
  if ((identical(series_mode$kind, "all") ||
         length(series_mode$levels) > 1L) &&
        any(lengths(cond_labs) >= 3L)) {
    stop(insight::format_error(c(
      "Cannot facet by series when an effect already has three variables.",
      i = "Drop one effect or omit 'series'."
    )), call. = FALSE)
  }

  # Reject collisions between named arguments mvgam controls and any
  # the user passes through `...`. Without this, R's positional-merge
  # in do.call() silently drops the user's override. Only args that
  # mvgam injects into pp_args but does NOT take as formal parameters
  # are vulnerable here: `type`, `points`, `rug` and `process_error` are
  # already consumed by the signature and cannot reach `...`.
  reserved <- c("condition", "draw", "newdata")
  dot_names <- names(list(...))
  clash <- intersect(dot_names, reserved)
  if (length(clash) > 0L) {
    stop(insight::format_error(c(
      paste0("conditional_effects() sets ",
             paste0("'", clash, "'", collapse = ", "), " itself."),
      i = "Remove them from the call."
    )), call. = FALSE)
  }

  # The collision check above covers the names mvgam sets itself. The
  # rest of `...` goes to `marginaleffects::plot_predictions`, which
  # drops a name it does not use. A misspelt argument then drew the
  # panel on the default the caller meant to override.
  refuse_unread_dots(
    list(...),
    names(formals(marginaleffects::plot_predictions)),
    "conditional_effects"
  )

  # marginaleffects validates `type` against its shipped mvgam
  # `type_dictionary`, which names the latent state `latent_N`.
  # mvgam's user-facing token is `latent_state`; translate it to the
  # wire token so the upstream check passes. get_predict.mvgam maps
  # `latent_N` back to predict(type = "latent_state").
  wire_type <- if (identical(type, "latent_state")) "latent_N" else type
  # marginaleffects warns on each argument its per-class list omits.
  # The response, the trend setting and the distributional parameter
  # go to get_predict.mvgam on this copy of the model. The response
  # makes the multivariate draws a single matrix.
  model <- x
  attr(model, "mvgam_predict_args") <- list(
    resp = resp, process_error = process_error, dpar = dpar
  )
  # With `lv_axis()` in a factor model the loadings give each series
  # its own effect of every trend term. The panels facet by series
  # unless the caller chose otherwise, wherever the data names the
  # series and the effect leaves room for one more variable.
  series_var <- axis_vars(x)$series_var
  facet_by_default <- identical(series_mode$kind, "none") &&
    isTRUE(x$trend_metadata$has_by_lv) && series_var %in% names(x$data)
  # `jsdgam()` keeps the user's species column as a second name for
  # the series. An effect of either name already shows every series.
  series_names <- c(
    series_var, jsdgam_axis_names(x)$species
  )
  # The chosen series enter the prediction grid by value
  chosen <- series_grid_values(series_mode, x)
  if (length(chosen)) {
    clash <- intersect(names(conditions), c(names(chosen), series_names))
    if (length(clash)) {
      stop(insight::format_error(c(
        "'series' and 'conditions' each choose the series.",
        x = paste0("In 'conditions': ",
                   paste0("'", clash, "'", collapse = ", "), "."),
        i = "Remove it from 'conditions' or drop 'series'."
      )), call. = FALSE)
    }
  }
  out <- lapply(cond_labs, function(cond) {
    # An effect of the species column takes the chosen series there
    if (length(chosen) == 1L && any(series_names %in% cond)) {
      names(chosen) <- intersect(cond, series_names)[1L]
    }
    pp_args <- list(
      condition = cond,
      draw = TRUE,
      type = wire_type,
      points = points_alpha,
      rug = rug
    )
    if (identical(series_mode$kind, "all")) {
      # marginaleffects validates `condition` against the model's own
      # variables. A column added to the frame here never reaches it.
      # A fit deriving its series from `gr` and `subgr` has no such
      # variable. The refusal names that cause.
      if (!series_var %in% names(x$data)) {
        stop(insight::format_error(c(
          "Faceting by series needs a series column in the data.",
          x = "The fit derives its series from the trend grouping.",
          i = paste0(
            "Choose one series with 'series = <name>', or add a '",
            series_var, "' column to the data."
          )
        )), call. = FALSE)
      }
      pp_args$condition <- c(cond, series_var)
    } else if (facet_by_default && length(cond) < 3L &&
                 !any(series_names %in% c(cond, names(conditions)))) {
      pp_args$condition <- c(cond, series_var)
    } else if (length(series_mode$levels) > 1L &&
                 !any(series_names %in% cond)) {
      pp_args$condition <- c(cond, series_var)
    }
    shown <- pp_args$condition
    held <- intersect(names(conditions), shown)
    if (length(held)) {
      stop(insight::format_error(c(
        "A variable is both drawn and held in 'conditions'.",
        x = paste0("Both: ", paste0("'", held, "'", collapse = ", "), "."),
        i = "Remove it from 'conditions'."
      )), call. = FALSE)
    }
    # marginaleffects draws a variable given NULL over its range and
    # holds a variable given values at them. A variable held at several
    # values joins the drawn ones. One held at a single value comes last
    # and takes no aesthetic.
    conditions <- c(conditions, chosen[setdiff(names(chosen), shown)])
    several <- lengths(conditions) > 1L
    if (length(conditions) || length(chosen)) {
      drawn <- stats::setNames(vector("list", length(shown)), shown)
      drawn_chosen <- intersect(names(chosen), shown)
      drawn[drawn_chosen] <- chosen[drawn_chosen]
      pp_args$condition <- c(
        drawn, conditions[several], conditions[!several]
      )
    }
    p <- do.call(marginaleffects::plot_predictions,
                 c(list(model), pp_args, list(...)))
    p <- style_effect_panel(
      keep_drawn_points(p, pp_args$condition),
      c(shown, names(conditions)[several]), series_var,
      fixed = names(conditions)[!several]
    )
    # marginaleffects labels the y axis with the model's first
    # response. A closure-unit state or detection axis takes its own
    # name. On a multivariate fit the label names `resp`.
    if (type %in% c("latent_state", "detection")) {
      p <- p + ggplot2::labs(y = closure_unit_labels(x$family)[[
        if (type == "detection") "detection" else "label"
      ]])
    }
    if (!is.null(resp)) {
      p <- p + ggplot2::labs(y = resp)
      # The overlay inside `plot_predictions()` takes the
      # observation column from `insight::find_response()`, which
      # names every response on a wide fit. `resp` names the one
      # column the overlay needs. The layer is added here, on the
      # frame the panel was given.
      if (points_alpha > 0) {
        pts <- pp_args$newdata %||% x$data
        p <- p + ggplot2::geom_point(
          data = pts,
          mapping = ggplot2::aes(
            x = .data[[cond[1L]]],
            y = .data[[response_column(x, resp)]]
          ),
          alpha = points_alpha,
          inherit.aes = FALSE
        )
      }
    }
    # As in brms, the axis names the distributional parameter drawn
    if (!is.null(dpar)) {
      p <- p + ggplot2::labs(y = dpar)
    }
    p
  })
  # User-visible list names hide the internal `series` / `.trend`
  # rewrite tokens that `detect_and_rewrite_by_lv()` swaps in for the
  # original `by = lv_axis()` argument. The tokens stay in the
  # `condition` passed to marginaleffects above so per-series facets
  # still render. `mvgam_had_by_lv()` is the single accessor for the
  # display-only marker persisted on `trend_metadata`;
  # `strip_by_lv_rewrite_tokens()` does the strip with the
  # empty-grouping guard.
  display_labs <- strip_by_lv_rewrite_tokens(
    cond_labs, mvgam_had_by_lv(x), axis_vars(x)$series_var
  )
  names(out) <- vapply(display_labs, paste, FUN.VALUE = character(1L),
                       collapse = ":")
  class(out) <- "mvgam_conditional_effects"
  out
}


#' Plot or print a mvgam_conditional_effects object
#' @param plot Logical. If `TRUE` (default), draws each plot;
#'   otherwise returns the list invisibly so callers can post-process.
#' @param ask Logical. If `TRUE`, prompts before each new plot.
#' @return The `plot()` method returns, invisibly, a flat named list of
#'   ggplot objects, as
#'   `brms::conditional_effects()` plots return one. A multivariate
#'   fit's panels are named `<response>.<effect>`, response by
#'   response.
#' @rdname conditional_effects.mvgam
#' @export
plot.mvgam_conditional_effects <- function(x, plot = TRUE, ask = FALSE,
                                           ...) {
  plots <- conditional_effects_panels(x)
  if (isTRUE(plot) && length(plots) > 0L) {
    default_ask <- grDevices::devAskNewPage()
    on.exit(grDevices::devAskNewPage(default_ask))
    grDevices::devAskNewPage(ask = isTRUE(ask))
    for (p in plots) graphics::plot(p)
  }
  invisible(plots)
}


#' The panels of a conditional-effects object as one list
#'
#' A multivariate fit holds one set of panels per response. Each
#' panel's name takes its response as a prefix.
#'
#' @param x Object of class `mvgam_conditional_effects`
#' @return Flat named list of panels
#' @noRd
conditional_effects_panels <- function(x) {
  checkmate::assert_list(x)
  if (!isTRUE(attr(x, "mv_wrapper"))) {
    return(unclass(x))
  }
  panels <- lapply(names(x), function(r) {
    p <- conditional_effects_panels(x[[r]])
    stats::setNames(p, paste0(r, ".", names(p)))
  })
  do.call(c, panels)
}


#' @rdname conditional_effects.mvgam
#' @export
print.mvgam_conditional_effects <- function(x, ...) plot(x, ...)


#' @rdname conditional_effects.mvgam
#' @inheritParams as.data.frame.mvgam
#' @description
#' `as.data.frame()` returns the numbers the panels plot, one row per
#' grid point of each effect. Use it to build a custom plot, overlay
#' several fits or compare with a known truth. The columns are:
#' \itemize{
#'   \item `resp`, the response, for a multivariate fit alone.
#'   \item `effect`, the predictor the panel varies.
#'   \item `estimate__`, `lower__` and `upper__`, the prediction and its
#'     interval, named as in brms and [conditional_smooths.mvgam()].
#'   \item The other grid columns that marginaleffects filled.
#' }
#' @export
#' @method as.data.frame mvgam_conditional_effects
as.data.frame.mvgam_conditional_effects <- function(x,
                                                    row.names = NULL,
                                                    optional = FALSE,
                                                    ...) {
  rlang::check_dots_empty()
  if (length(x) == 0L) return(data.frame())
  # For each entry, build a per-piece DF tagged with a label
  # column, then rbind under a shared column union. mv wrapper and
  # univariate shape only differ in what label they contribute
  # (`resp` vs `effect`) and how they resolve the entry's raw DF.
  is_mv <- isTRUE(attr(x, "mv_wrapper"))
  label_col <- if (is_mv) "resp" else "effect"
  labels <- names(x) %||% as.character(seq_along(x))
  entry_df <- function(entry) {
    if (is_mv) {
      as.data.frame.mvgam_conditional_effects(entry)
    } else {
      d <- entry$data
      if (NROW(d) == 0L) return(data.frame())
      d$rowid <- NULL
      # brms names the estimate and its interval with a trailing
      # double underscore, as `conditional_smooths.mvgam()` does. The
      # ggplot keeps marginaleffects' own names, which its layers map
      # to aesthetics.
      spellings <- c(estimate = "estimate__", conf.low = "lower__",
                     conf.high = "upper__")
      hit <- intersect(names(spellings), names(d))
      names(d)[match(hit, names(d))] <- spellings[hit]
      d
    }
  }
  dfs <- Map(function(entry, lab) {
    d <- entry_df(entry)
    if (nrow(d) == 0L) return(d)
    cbind(setNames(list(lab), label_col), d)
  }, x, labels)
  dfs <- Filter(function(d) nrow(d) > 0L, dfs)
  if (length(dfs) == 0L) return(data.frame())
  # Union column sets so effects / responses with heterogeneous
  # grid columns still rbind cleanly.
  all_cols <- unique(unlist(lapply(dfs, colnames)))
  dfs <- lapply(dfs, function(d) {
    for (m in setdiff(all_cols, colnames(d))) d[[m]] <- NA
    d[, all_cols, drop = FALSE]
  })
  out <- do.call(rbind, dfs)
  rownames(out) <- NULL
  out
}


#' The default effects that move the drawn quantity
#'
#' A detection probability, a latent state or a distributional
#' parameter takes the covariates of its own formulas. A covariate of
#' another formula would draw a flat line. Those effects are dropped.
#' Other types draw the response, which every formula moves.
#'
#' @param x A fitted `mvgam` object
#' @param detected The groupings `detect_conditional_effects()` returns
#' @param type The prediction type
#' @param dpar The distributional parameter drawn, or `NULL`
#' @param resp One response of a multivariate fit, or `NULL`
#' @return The groupings of `detected` that reach the drawn quantity.
#'   Its `dpars` attribute names the parameters drawn.
#' @noRd
drawn_effects <- function(x, detected, type, dpar, resp) {
  dpars <- if (!is.null(dpar)) {
    dpar
  } else if (identical(type, "detection")) {
    detection_dpars(x$family)
  } else if (identical(type, "latent_state")) {
    "mu"
  }
  if (is.null(dpars)) {
    return(detected)
  }
  used <- dpar_covariates(x, dpars, resp)
  # A derived trait column is drawn through the columns it comes from
  used <- c(used, unlist(derived_column_sources(x$trait_columns)[used]))
  series_var <- axis_vars(x)$series_var
  out <- Filter(function(g) {
    vars <- setdiff(g, series_var)
    any((if (length(vars)) vars else g) %in% used)
  }, detected)
  structure(out, dpars = dpars)
}


# The variable groupings `conditional_effects()` draws, one panel
# each, from the observation formula and the trend formula. `resp`
# limits the observation terms to one response of a multivariate fit.
#
# `stats::terms()` records an offset under the "offset" attribute,
# outside "term.labels". The offset reaches no grouping, as in brms.
# Its value still enters the prediction, held at the reference the
# conditioning grid gives it.
detect_conditional_effects <- function(x, resp = NULL) {
  mvgam_term_list(x, resp = resp)$groupings
}


#' A named effect, paired with the series where the model pairs it
#'
#' An effect that varies by series, such as `x:lv_axis()`, groups with
#' the series in the model's own term list. Naming the effect alone
#' drew it at the reference series. The grouping the model detects
#' takes its place. The panels then facet by series, as the default
#' call draws them.
#'
#' @param cond Character vector of the variables the caller named
#' @param detected The groupings `detect_conditional_effects()` returns
#' @param series_var The name of the series variable
#' @return `cond`, or the detected grouping that adds the series to it
#' @noRd
with_series_grouping <- function(cond, detected, series_var) {
  checkmate::assert_character(cond, min.len = 1L)
  if (series_var %in% cond) {
    return(cond)
  }
  for (grouping in detected) {
    if (series_var %in% grouping &&
        setequal(setdiff(grouping, series_var), cond)) {
      return(grouping)
    }
  }
  cond
}


# Split a single formula term label into a list of variable
# groupings suitable for plot_predictions(condition = ...). Handles
# `:` / `*` interactions, smooth wrappers (`s`, `te`, `t2`, `ti`,
# `gp`), the special terms `mo()`, `me()` and `mi()` and bare terms.
# For three-variable smooths returns the three pairwise marginal
# groupings.
split_term_labels <- function(lab) {
  # A label `terms()` wrote always parses.
  expr <- rlang::parse_expr(lab)
  parts <- interaction_parts(expr)
  if (length(parts) > 1L) {
    return(list(unlist(lapply(parts, function(part) {
      split_term_labels(deparse1(part))[[1L]]
    }))))
  }
  # A special term's first argument is its covariate
  if (is.call(expr) && call_head_name(expr) %in% c("mo", "mi")) {
    return(list(all.vars(expr[[2L]])))
  }
  if (is.call(expr) && identical(call_head_name(expr), "me")) {
    return(list(all.vars(str2lang(me_call_spec(expr)$var))))
  }
  # `terms()` expands a formula's `a * b` into its main effects and
  # `a:b` before the label arrives here. A `*` that remains belongs to
  # an expression such as `exp(b2 * x)`, which names one covariate.
  # Splitting that label on the text gave `exp(b2 ` and ` x)`, neither
  # of them a column. The term was dropped and the model offered no
  # effects at all. Other calls go to `all.vars()` below, which
  # returns `x` from the call.
  if (is.call(expr) && identical(expr[[1L]], as.name("*"))) {
    return(list(vapply(as.list(expr)[-1L], deparse, character(1L))))
  }
  if (!is.call(expr) || !is.name(expr[[1L]]) ||
        !as.character(expr[[1L]]) %in% MVGAM_SMOOTH_CALLS) {
    return(list(all.vars(expr)))
  }
  # A smooth names its covariates as unnamed arguments and its
  # grouping as `by`; every other argument is a setting. The function
  # takes both from the unevaluated call. Evaluating the call needed
  # every setting to resolve: `k = kk` failed and reported `kk` as a
  # covariate. Evaluation also returned `by` as deparsed text.
  # `by = interaction(a, b)` then offered a column named after the
  # call.
  args <- as.list(expr)[-1L]
  arg_names <- names(args) %||% character(length(args))
  by_vars <- if ("by" %in% arg_names) all.vars(args[["by"]]) else NULL
  term_vars <- lapply(args[!nzchar(arg_names)], all.vars)
  if (length(term_vars) <= 2L) {
    return(list(c(unlist(term_vars), by_vars)))
  }
  lapply(list(1:2, c(1L, 3L), 2:3), function(pair) {
    c(unlist(term_vars[pair]), by_vars)
  })
}


# The `series` argument as a mode the dispatch loop branches on. The
# list holds `kind`, one of "none", "all" or "some". Its `levels` name
# the chosen series. `resolve_series()` checks names and positions.
resolve_series_arg <- function(series, x) {
  if (is.null(series)) {
    return(list(kind = "none", levels = character(0L)))
  }
  # The axis record names the series. A fit whose series comes from
  # `gr` and `subgr` has no series column. The record holds its
  # series all the same.
  series_levels <- mvgam_axes(x)$series$levels
  if (!length(series_levels)) {
    stop(insight::format_error(c(
      "'series' selects among the series a model records.",
      x = "The fit records an empty series axis.",
      i = "Drop the 'series' argument for a fit with one time series."
    )), call. = FALSE)
  }
  if (!length(series)) {
    stop(insight::format_error(
      "'series' must be NULL, 'all', series names or 1-based positions."
    ), call. = FALSE)
  }
  if (identical(series, "all")) {
    return(list(kind = "all", levels = character(0L)))
  }
  list(kind = "some",
       levels = unique(series_levels[resolve_series(series, series_levels)]))
}


#' The grid columns that place a prediction on the chosen series
#'
#' A fit deriving its series from `gr` and `subgr` has no series column.
#' The grouping values of the one chosen series place it.
#'
#' @param mode The list `resolve_series_arg()` returns
#' @param x A fitted `mvgam` object
#' @return Named list of values, one entry per column. Empty when no
#'   series was chosen.
#' @noRd
series_grid_values <- function(mode, x) {
  if (!identical(mode$kind, "some")) {
    return(list())
  }
  axes <- axis_vars(x)
  if (axes$series_var %in% names(x$data)) {
    return(stats::setNames(list(mode$levels), axes$series_var))
  }
  if (length(mode$levels) > 1L) {
    stop(insight::format_error(c(
      "Several series need a series column in the data.",
      x = "The fit derives its series from the trend grouping.",
      i = paste0("Choose one series, or add a '", axes$series_var,
                 "' column to the data.")
    )), call. = FALSE)
  }
  row <- match(mode$levels, as.character(axis_row_series(x, x$data)))
  lapply(x$data[row, c(axes$gr_var, axes$subgr_var), drop = FALSE],
         as.character)
}


#' Keep the overlaid observations of the groups a panel draws
#'
#' marginaleffects overlays every observation of the data. A panel that
#' holds a grouping variable at chosen levels keeps the rows of those
#' levels.
#'
#' @param p The `plot_predictions()` panel
#' @param condition The `condition` the panel was drawn with
#' @return The panel, its point layers filtered
#' @noRd
keep_drawn_points <- function(p, condition) {
  if (!is.list(condition)) {
    return(p)
  }
  # Layers are environments, changed in place
  for (layer in p$layers) {
    if (!inherits(layer$geom, "GeomPoint") || !is.data.frame(layer$data)) {
      next
    }
    for (v in intersect(names(condition), names(layer$data))) {
      column <- layer$data[[v]]
      if (is.null(condition[[v]]) || is.numeric(column)) next
      keep <- as.character(column) %in% as.character(condition[[v]])
      layer$data <- droplevels(layer$data[keep, , drop = FALSE])
    }
  }
  p
}


#' Draw a `plot_predictions()` panel as the other mvgam effect plots
#' are drawn
#'
#' marginaleffects colours a second conditioning variable's levels on
#' one panel and facets by a third. Where the second is the series, each
#' series is a panel of its own with its own y scale, since series
#' counts can differ by an order of magnitude. A third variable then
#' takes the colours. Any other second variable keeps its colours,
#' taken from the active scheme.
#'
#' @param p The `plot_predictions()` panel
#' @param condition The conditioning variables, in order
#' @param series_var The series column
#' @param fixed Variables held at one value, which take no colour, fill
#'   or facet
#' @return The styled panel
#' @noRd
style_effect_panel <- function(p, condition, series_var, fixed = NULL) {
  set_color_scheme_local()
  p <- drop_fixed_aesthetics(p, fixed)
  group_var <- if (length(condition) >= 2L) condition[[2L]] else NULL
  by_series <- identical(group_var, series_var)
  colour_var <- if (by_series && length(condition) >= 3L) {
    condition[[3L]]
  } else if (!by_series) {
    group_var
  }
  for (layer in p$layers) {
    if (by_series) {
      # Each aesthetic marginaleffects mapped to the series moves to the
      # third variable. A ribbon keeps its fill alone.
      mapped <- intersect(c("colour", "fill"), names(layer$mapping))
      layer$mapping[c("colour", "fill")] <- NULL
      if (!is.null(colour_var) && length(mapped)) {
        layer$mapping[mapped] <- ggplot2::aes(
          colour = factor(.data[[colour_var]]),
          fill = factor(.data[[colour_var]])
        )[mapped]
      }
    }
    # An occasion with a missing response has no point to draw.
    if (inherits(layer$geom, "GeomPoint")) {
      layer$geom_params$na.rm <- TRUE
    }
    if (any(c("colour", "fill") %in% names(layer$mapping))) {
      next
    }
    if (inherits(layer$geom, "GeomRibbon")) {
      layer$aes_params$fill <- mvgam_colour("mid")
      layer$aes_params$alpha <- 0.5
    } else if (inherits(layer$geom, "GeomPoint") &&
                 !inherits(layer$geom, "GeomPointrange")) {
      layer$aes_params$colour <- "black"
    } else {
      layer$aes_params$colour <- mvgam_colour("dark")
    }
  }
  if (by_series) {
    # marginaleffects labels the colour and fill it mapped. The facet
    # strips name the series instead. A label without a mapping draws
    # a notice. The series facets replace marginaleffects' facets.
    p$labels[c("colour", "fill")] <- NULL
    p <- p + mvgam_facet_series(var = series_var)
  }
  if (!is.null(colour_var)) {
    p <- p + mvgam_model_colour_scale(
      length(unique(p$data[[colour_var]])), name = colour_var,
      aesthetics = c("colour", "fill"), labels = round_legend_labels
    )
  }
  p + mvgam_theme()
}


#' Remove the aesthetics and facets marginaleffects gave held variables
#'
#' @param p A `plot_predictions()` panel
#' @param fixed Names of the variables held at one value
#' @return `p` without a colour, fill or facet on those variables
#' @noRd
drop_fixed_aesthetics <- function(p, fixed) {
  if (!length(fixed)) {
    return(p)
  }
  # marginaleffects maps through the `.data[["x"]]` pronoun, which
  # `as_label()` names `x`
  on_fixed <- function(m) {
    !is.null(m) && any(c(rlang::as_label(m),
                         all.vars(rlang::quo_get_expr(m))) %in% fixed)
  }
  dropped <- FALSE
  # Layers are environments, changed in place. The plot is a value.
  for (layer in p$layers) {
    for (aes in c("colour", "fill")) {
      if (on_fixed(layer$mapping[[aes]])) {
        layer$mapping[[aes]] <- NULL
        dropped <- TRUE
      }
    }
  }
  for (aes in c("colour", "fill")) {
    if (on_fixed(p$mapping[[aes]])) {
      p$mapping[[aes]] <- NULL
      dropped <- TRUE
    }
  }
  if (dropped) {
    p$labels[intersect(c("colour", "fill"), names(p$labels))] <- NULL
  }
  facet_vars <- names(c(p$facet$params$facets, p$facet$params$rows,
                        p$facet$params$cols))
  if (length(facet_vars) && all(facet_vars %in% fixed)) {
    p <- p + ggplot2::facet_null()
  }
  p
}


# Legend labels for a numeric grouping. Integers print as they are.
# Other values round to the fewest decimals, at most four, that tell
# the labels apart. Floating-point noise then stays out of the legend.
round_legend_labels <- function(x) {
  numeric_x <- utils::type.convert(as.character(x), as.is = TRUE)
  if (!is.numeric(numeric_x)) {
    return(x)
  }
  decimals <- vapply(numeric_x, function(v) {
    if (is.na(v) ||
        abs(v - round(v)) <= .Machine$double.eps^0.5) {
      return(0L)
    }
    parts <- strsplit(sub("0+$", "", format(v, scientific = FALSE)),
                      ".", fixed = TRUE)[[1L]]
    if (length(parts) < 2L) 0L else nchar(parts[2L])
  }, integer(1L))
  n_dec <- min(max(decimals, na.rm = TRUE), 4L)
  if (n_dec == 0L) {
    return(format(numeric_x, scientific = FALSE))
  }
  sprintf(paste0("%.", n_dec, "f"), numeric_x)
}
