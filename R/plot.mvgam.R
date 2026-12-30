#' Default plots for \pkg{mvgam} models
#'
#' Draws one of the standard views of a fitted model, chosen by `type`.
#'
#' @param x A fitted `mvgam` object.
#' @param type The plot to draw:
#'   \describe{
#'     \item{`"residuals"` (default)}{Randomised quantile (Dunn-Smyth)
#'       residuals of one series, defined in [residuals.mvgam()]. The
#'       grid plots them against the fitted values, with their Q-Q
#'       plot, ACF and partial ACF, as [pp_check.mvgam()] draws them.
#'       For a model that fits, they look like independent standard
#'       normal draws. A series
#'       observed at unevenly spaced times shows a semivariogram in
#'       place of the ACF and partial ACF. An [occ()], [nmix()] or
#'       [distsamp()] fit has one residual per closure unit and draws
#'       the Q-Q plot alone.}
#'     \item{`"smooths"`}{The posterior of each smooth, from
#'       [conditional_smooths.mvgam()], with several smooths combined
#'       into one figure.}
#'     \item{`"trend"`}{The latent trend over the training times, from
#'       [hindcast.mvgam()], or the state component `component` names.
#'       A fit whose time column keys sites refuses it, as a
#'       single-season detection model or a [jsdgam()] fit does.}
#'     \item{`"factors"`}{The path of each latent factor. A fit whose
#'       time column keys sites refuses it. [ordinate()] draws its
#'       sites' scores. [active_factors()] reports the variance each
#'       factor carries.}
#'     \item{`"data"`}{The observed data the fit carries. An [occ()],
#'       [nmix()] or [distsamp()] fit draws each closure unit's total.
#'       A fit whose `time` keys sites, as a single-season detection
#'       model or a [jsdgam()] fit does, draws each series' proportion
#'       of sites above zero and its mean over sites. [mvgam_data()]
#'       plots data before a fit. `"series"` draws the same plot.}
#'     \item{`"latent_state"`}{The latent state of an [occ()],
#'       [nmix()] or [distsamp()] fit drawn from the covariates and the
#'       fitted trend,
#'       unconditioned on the visits: occupancy `psi` or abundance `N`,
#'       by series and time. A multi-season fit draws the mean over the
#'       sites of each season. A fit whose `time` keys sites draws an
#'       interval per site. `hindcast(type = "latent_state")`
#'       conditions each unit on its visits as well.}
#'   }
#' @param series A series index or name. `"trend"` and `"data"` also
#'   take `"all"`, their default. `"residuals"` draws one series, the
#'   first by default. `"latent_state"` draws the series it names, all
#'   by default. `"smooths"` and `"factors"` ignore it.
#' @inheritParams forecast.mvgam
#' @param ndraws The number of posterior draws, or `NULL` for every
#'   draw. `"residuals"` takes 100 by default. `"factors"` and
#'   `"data"` ignore it.
#' @param ... Further arguments to the function that draws the plot,
#'   such as `smooths` for [conditional_smooths.mvgam()].
#'
#' @return A `ggplot` object, or a `patchwork` of several.
#'
#' @seealso [forecast.mvgam()] and its `plot()` method draw forecasts.
#'   [conditional_effects.mvgam()] draws covariate effects.
#'   [mcmc_plot.mvgam()] draws posterior diagnostics.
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
#' # Residual diagnostics, the default
#' plot(mod)
#'
#' # The observed data
#' plot(mod, type = "data")
#'
#' # The smooth of x and the latent AR(1) trend
#' plot(mod, type = "smooths")
#' plot(mod, type = "trend")
#'
#' # The slope of a local linear trend
#' mod_llt <- update(mod, trend_formula = ~ LLT())
#' plot(mod_llt, type = "trend", component = "slope")
#'
#' # Next, plot(forecast(mod, newdata = simdat$data_test)) carries the
#' # trend forward
#' }
#'
#' @author Nicholas J Clark
#' @family model checking
#' @method plot mvgam
#' @export
plot.mvgam <- function(
  x,
  type = c("residuals", "smooths", "trend", "factors", "data",
            "latent_state", "series"),
  series = NULL,
  resp = NULL,
  ndraws = NULL,
  component = NULL,
  ...
) {
  checkmate::assert_class(x, "mvgam")
  require_fitted_model(x, "plot")
  type <- match.arg(type)
  if (type == "series") type <- "data"
  checkmate::assert_string(resp, null.ok = TRUE)
  component <- resolve_trend_component(x, component, type)

  switch(
    type,
    residuals = mvgam_resid_panel(
      x, series = series, ndraws = ndraws %||% 100L, resp = resp, ...
    ),
    smooths = {
      panels <- plot(
        conditional_smooths(x, ndraws = ndraws, resp = resp, ...),
        plot = FALSE
      )
      if (length(panels) == 1L) panels[[1L]] else
        patchwork::wrap_plots(panels)
    },
    trend = plot(
      hindcast(x, type = "trend", component = component, ndraws = ndraws,
               resp = resp),
      series = series,
      ...
    ),
    factors = plot_factors(x, ...),
    data = plot_mvgam_series(object = x, series = series, resp = resp, ...),
    latent_state = plot_latent_state(x, series = series, ndraws = ndraws,
                                     ...)
  )
}
