#' Plot latent dynamic factors from an LV \pkg{mvgam} model
#'
#' Posterior summary plot of the latent dynamic factors `lv_trend`
#' for a fitted `mvgam` object that used latent variables (e.g.
#' `trend_formula = ~ AR(n_lv = 2)`). One panel per factor with a
#' multi-band ribbon and a median line, drawn via the shared
#' `mvgam` plotting palette.
#'
#' @param object A fitted `mvgam` object that included latent
#'   dynamic factors via the `n_lv` argument of an
#'   [AR()]/[VAR()]/[RW()]/[LLT()]/[ZMVN()] trend constructor.
#' @param probs Numeric vector of credible interval widths used
#'   for the ribbon. Defaults to four nested bands at 20 / 40 /
#'   60 / 90% credible intervals.
#' @param ... Unused. Anything passed here is refused.
#'
#' @return A `ggplot` object.
#'
#' @details The factor paths plotted are the identified ones. A
#'   model identified by rotation stores them as
#'   `lv_trend_tilde[t, k]`. Every other factor model stores them as
#'   `lv_trend[t, k]`. See the Identification section of the trend
#'   constructors. Time runs along the training grid. The plot shows
#'   in-sample factor draws only. [active_factors()] reports the
#'   variance each factor dimension carries.
#'
#' @seealso [active_factors()], [residual_cor()], [ordinate()]
#'
#' @author Nicholas J Clark
#' @noRd
plot_factors <- function(
  object,
  probs = c(0.2, 0.4, 0.6, 0.9),
  ...
) {
  checkmate::assert_class(object, "mvgam")
  checkmate::assert_numeric(
    probs,
    lower = 0, upper = 1, min.len = 1L, any.missing = FALSE
  )
  rlang::check_dots_empty()

  n_lv <- require_factor_n_lv(object, 'plot(type = "factors")')

  per_lv <- extract_lv_trend_matrices(object, n_lv)
  n_time <- ncol(per_lv[[1L]])
  times <- as.numeric(factor_time_values(object, n_time))

  set_color_scheme_local()
  layers <- list()
  for (k in seq_len(n_lv)) {
    label <- paste0("Factor ", k)
    layers <- c(
      layers,
      mvgam_band_layer(
        per_lv[[k]], times, probs = probs, group = label
      ),
      list(mvgam_median_layer(per_lv[[k]], times, group = label))
    )
  }
  ggplot2::ggplot() +
    layers +
    ggplot2::labs(x = "Time", y = "Posterior factor") +
    mvgam_facet_series(scales = "fixed") +
    mvgam_theme()
}


#' Posterior latent state of a closure-unit fit by series and time
#'
#' Serves `plot.mvgam(type = "latent_state")`. The state is drawn from
#' the covariates and the fitted trend, unconditioned on the visits:
#' abundance `N` for `nmix()`, the probability of occupancy `psi` for
#' `occ()`. `hindcast(type = "latent_state")` conditions each unit on
#' its visits as well. A multi-season fit holds one unit per
#' site in each season. The plot draws the mean over those sites in each
#' draw, as a ribbon and median line in one facet per series.
#'
#' @param object Fitted `mvgam` object with a closure-unit family
#' @param probs Numeric vector of credible interval widths for the
#'   ribbon
#' @param ndraws Integer number of draws, or `NULL` for every draw
#' @param ... Unused. Anything passed here is refused.
#' @return A `ggplot` object
#' @noRd
plot_latent_state <- function(object, probs = c(0.5, 0.8, 0.95),
                                ndraws = NULL, ...) {
  checkmate::assert_class(object, "mvgam")
  checkmate::assert_numeric(probs, lower = 0, upper = 1, min.len = 1L,
                            any.missing = FALSE)
  checkmate::assert_count(ndraws, positive = TRUE, null.ok = TRUE)
  rlang::check_dots_empty()
  # Some closure-unit families have no latent state, such as `mvn()`,
  # `mvt()`, `diri()`, `multi()` and `categ()`. The family registry
  # records which families expose one.
  require_closure_unit_predict_type(object$family, "latent_state")
  # The state unconditioned on the detections, as flocker's
  # `get_Z(history_condition = FALSE)` is, with the fitted trend
  state <- posterior_latent_N(
    object, draw_ids = resolve_draw_ids(object, ndraws, NULL),
    conditional = FALSE, incl_autocor = TRUE
  )
  pooled <- pool_units_by_occasion(
    state, closure_unit_meta(object, closure_unit_arrays_for(object))
  )
  occasions <- pooled$occasions

  set_color_scheme_local()
  series_levels <- levels(occasions$series)
  layers <- list()
  for (sp in series_levels) {
    cols <- which(occasions$series == sp)
    if (!length(cols)) next
    panel <- factor(sp, levels = series_levels)
    draws <- pooled$draws[, cols, drop = FALSE]
    layers <- c(
      layers,
      mvgam_band_layer(draws, occasions$time[cols], probs = probs,
                       group = panel),
      list(mvgam_median_layer(draws, occasions$time[cols], group = panel))
    )
  }
  ggplot2::ggplot() +
    layers +
    ggplot2::labs(x = "Time",
                  y = closure_unit_labels(object$family)$label) +
    mvgam_facet_series(scales = "fixed") +
    mvgam_theme()
}


#' The time values of a factor path's rows
#'
#' The recorded time values, which the other mvgam panels show under
#' the same label. A fit without recorded times, or whose factor grid
#' has another length, takes the positions 1 to `n_time`.
#'
#' @param object Fitted `mvgam` factor model
#' @param n_time Integer number of rows of the factor path
#' @return Vector of length `n_time`
#' @noRd
factor_time_values <- function(object, n_time) {
  recorded <- mvgam_axes(object)$time$values
  if (length(recorded) == n_time) recorded else seq_len(n_time)
}


#' The draw column names of each latent factor path
#'
#' `factor_state_param_pattern()` selects `lv_trend_tilde` or
#' `lv_trend`, keeping the states aligned with the loadings.
#'
#' @param par_names Character vector of draw column names
#' @param n_lv Integer number of latent factors
#' @return List holding the resolved `param_name` and `cols_by_tk`, a
#'   character matrix of column names with dimensions `[n_time, n_lv]`
#' @noRd
collect_lv_trend_column_names <- function(par_names, n_lv) {
  checkmate::assert_character(par_names)
  checkmate::assert_int(n_lv, lower = 1L)
  pattern <- factor_state_param_pattern(par_names)
  param_name <- if (pattern == "^lv_trend_tilde\\[") {
    "lv_trend_tilde"
  } else {
    "lv_trend"
  }
  lv_cols <- grep(pattern, par_names, value = TRUE)
  if (length(lv_cols) == 0L) {
    stop_missing_draws(param_name, paste0(param_name, "[t, k]"))
  }
  parts <- regmatches(
    lv_cols, regexec("\\[(\\d+),(\\d+)\\]", lv_cols)
  )
  idx <- do.call(rbind, lapply(parts, function(p) {
    as.integer(p[2:3])
  }))
  t_pos <- idx[, 1L]
  k_pos <- idx[, 2L]
  if (max(k_pos) != n_lv) {
    stop_shape_fault(paste0("The '", param_name, "' factor count"),
                     max(k_pos), n_lv)
  }
  cols_by_tk <- matrix(NA_character_, nrow = max(t_pos), ncol = n_lv)
  for (k in seq_len(n_lv)) {
    keep <- k_pos == k
    cols_by_tk[, k] <- lv_cols[keep][order(t_pos[keep])]
  }
  list(cols_by_tk = cols_by_tk, param_name = param_name)
}


#' The posterior draws of each latent factor path
#'
#' A `by = lv_axis()` term moves each factor before the loadings apply.
#' A factor's path is then its state plus its predictor, the sum the
#' program projects through `Z`.
#'
#' @param object Fitted `mvgam` factor model
#' @param n_lv Integer number of latent factors
#' @return List of `n_lv` draws matrices with dimensions
#'   `[ndraws, n_time]`, named `"Factor 1"` onward
#' @noRd
extract_lv_trend_matrices <- function(object, n_lv) {
  checkmate::assert_class(object, "mvgam")
  checkmate::assert_int(n_lv, lower = 1L)
  meta <- collect_lv_trend_column_names(fit_variables(object$fit), n_lv)
  by_lv <- isTRUE(object$trend_metadata$has_by_lv)
  draws_mat <- fit_draws(
    object$fit,
    c(meta$param_name, if (by_lv) c("b_trend_tilde", "mu_trend"))
  )
  # The predictor joins the states in their own basis
  mu <- if (by_lv) {
    by_lv_factor_predictor(object, draws_mat,
                           rotated = meta$param_name == "lv_trend_tilde")
  }
  setNames(
    lapply(seq_len(n_lv), function(k) {
      path <- draws_mat[, meta$cols_by_tk[, k], drop = FALSE]
      if (is.null(mu)) path else {
        path + mu[, object$standata$times_trend[, k], drop = FALSE]
      }
    }),
    paste0("Factor ", seq_len(n_lv))
  )
}


#' Each factor's predictor in a `by = lv_axis()` fit, per draw
#'
#' A rotated fit gives the predictor through its identified slopes
#' `b_trend_tilde`, in the basis of `Z_tilde`. Every other fit stores
#' it as `mu_trend`.
#'
#' @param object Fitted `mvgam` factor model whose trend has
#'   `by = lv_axis()`
#' @param draws_mat Draws holding `b_trend_tilde` or `mu_trend`
#' @param rotated Whether the fit stores QR-rotated factor states
#' @return Matrix `[ndraws, N_trend]`, one column per row of the trend
#'   design, which `times_trend` indexes by time and factor
#' @noRd
by_lv_factor_predictor <- function(object, draws_mat, rotated) {
  checkmate::assert_flag(rotated)
  X <- object$standata$X_trend
  par <- if (rotated) "b_trend_tilde" else "mu_trend"
  n <- if (rotated) NCOL(X) else object$standata$N_trend
  cols <- paste0(par, "[", seq_len(n), "]")
  if (!all(cols %in% colnames(draws_mat))) {
    stop_missing_draws(par, cols)
  }
  out <- unclass(draws_mat[, cols, drop = FALSE])
  if (rotated) out %*% t(X) else out
}
