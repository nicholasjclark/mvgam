#' `mvgam_residcor` object description
#'
#' A \code{mvgam_residcor} object returned by function [residual_cor()].
#' Run `methods(class = "mvgam_residcor")` to see the available
#' methods.
#'
#' @return Objects of this class are structured as a `list` with the
#'   following components:
#'
#'  \item{cor, cor_se, cor_lower, cor_upper}{Posterior summaries of
#'  the \eqn{p \times p} correlation matrix: the posterior mean (the
#'  median under `robust = TRUE`), the posterior SD (the MAD under
#'  `robust = TRUE`) and the limits of the credible interval at the
#'  `probs` levels.}
#'  \item{cor_ess}{\eqn{p \times p} matrix of per-entry effective
#'  sample sizes of the correlation draws, computed on the Fisher-z
#'  scale with [posterior::ess_basic()]. The diagonal is `NA`, being
#'  fixed at 1. A low value marks a correlation the chains sampled
#'  poorly, however narrow its interval.}
#'  \item{prob_positive, prob_negative, prob_nonzero}{\eqn{p \times p}
#'  matrices of `Pr(r > 0)`, `Pr(r < 0)` and the larger of the two for
#'  every off-diagonal entry. Each measures how well the data
#'  determine the sign of a correlation.}
#'  \item{sig_cor}{The correlation matrix with every entry set to zero
#'  where `prob_nonzero` is at most `prob_threshold`.
#'  [plot.mvgam_residcor()] draws `cor`. A hard cut would draw a
#'  correlation the data leave uncertain the same as one estimated at
#'  zero.}
#'  \item{cov, cov_se, cov_lower, cov_upper, cov_ess}{Posterior
#'  summaries of the residual covariance matrix, with per-entry ESS.}
#'  \item{mean_abs_offdiag}{A `list` of `point`, `lower` and `upper`
#'  summarising the mean absolute off-diagonal correlation. The mean is
#'  taken within each draw and then summarised across draws. The
#'  interval then describes the overall strength of correlation.}
#'  \item{n_series, series_names}{Dimensions of the matrix and the
#'  series labels.}
#'  \item{pattern, hierarchical, group_label}{The residual structure
#'  that was summarised.}
#'  \item{covariance}{`"stationary"` for the covariance of the latent
#'  states, or `"innovation"` for that of one step's shocks, as
#'  `residual_cor()` was asked.}
#'  \item{probs, prob_threshold}{The credible interval levels and the
#'  `prob_nonzero` threshold of `sig_cor`.}
#'
#' Passing `partial = TRUE` to `residual_cor()` adds the partial
#' correlations, with one field for each correlation field: `prec`,
#' `prec_se`, `prec_lower`, `prec_upper`, `prec_ess`,
#' `prec_prob_positive`, `prec_prob_negative`, `prec_prob_nonzero`
#' and the thresholded `sig_prec`. Partial correlations are bounded
#' like correlations. They are summarised on the same Fisher-z scale.
#' [plot.mvgam_residcor()] with `type = "precision"` requires them.
#'
#' @details
#' In a latent factor model the residual covariance between series is
#' \eqn{\Sigma = Z \Omega Z'}, where \eqn{Z} holds the factor
#' loadings and \eqn{\Omega} is the covariance of the latent states.
#' A strong residual correlation between two species can reflect a
#' species interaction (facilitation or competition), a missing
#' covariate, or any other association the predictors in `formula`
#' leave unexplained (Hui 2016).
#'
#' The partial correlation between two series conditions on every
#' other series (Ovaskainen et al. 2016). It is computed from the
#' inverse of the correlation matrix, with the diagonal set to 1. Two
#' species with a partial correlation near zero can still be
#' correlated. They are then conditionally independent given the other
#' species. Their association runs *through* those species. A larger
#' partial correlation suggests a more direct association.
#'
#' @references
#' Gruvaeus G and Wainer H (1972). Two additions to hierarchical
#' cluster analysis. British Journal of Mathematical and Statistical
#' Psychology, 25, 200-206.
#' \cr
#' \cr
#' Francis KC Hui (2016). BORAL - Bayesian ordination and regression
#' analysis of multivariate abundance data in R. Methods in Ecology and
#' Evolution. 7, 744-750.
#' \cr
#' \cr
#' Otso Ovaskainen et al. (2016). Using latent variable models to
#' identify large networks of species-to-species associations at
#' different spatial scales. Methods in Ecology and Evolution, 7,
#' 549-555.
#' @section Methods:
#' `print()` gives the source and kind of covariance, the mean absolute
#' correlation and the number of pairs whose `prob_nonzero` exceeds
#' `prob_threshold`. `summary()` returns a tibble with one row per pair
#' of series, sorted by `prob_nonzero`: `series_1`, `series_2`,
#' `Estimate`, `Est.Error`, `Q_lower`, `Q_upper`, `ESS`, the three sign
#' probabilities and `sig`. A low `ESS` marks a pair the chains sampled
#' poorly, however tight its interval.
#'
#' `plot()` draws the lower triangle of the correlation matrix as a
#' heatmap of the point estimates. A black outline marks each pair
#' whose `prob_nonzero` exceeds `prob_threshold`, the pairs `sig_cor`
#' keeps. The `mvgam_residcor_list` of `residual_cor(by_group = TRUE)`
#' plots one facet per group, on shared colour limits.
#'
#' @seealso `jsdgam()`, [residual_cor()]
#' @author Nicholas J Clark
#' @name mvgam_residcor-class
NULL

#' @param x A summarised `mvgam_residcor` object, or for `plot()` an
#'   `mvgam_residcor_list`.
#' @param type Character. Which matrix to plot. `"correlation"` (the
#'   default) draws `x$cor`. `"precision"` draws `x$prec`, the partial
#'   correlations, which `residual_cor()` computes under
#'   `partial = TRUE`.
#' @param cluster Logical. `TRUE` reorders the matrix by an approximate
#'   Robinson ordering (Gruvaeus and Wainer 1972; average linkage on
#'   the `1 - cormat` distance). Clusters of positive and negative
#'   correlations then lie adjacent. Defaults to `FALSE`.
#' @param rescale Logical. By default colour spans `[-1, 1]`, the full
#'   range of a correlation, which keeps panels from different fits
#'   comparable. `TRUE` scales colour to the entries present, for a fit
#'   whose correlations are all small. Defaults to `FALSE`.
#' @param supported_only Logical. `TRUE` leaves blank every pair whose
#'   `prob_nonzero` is at most `prob_threshold`. Defaults to `FALSE`.
#' @param series Names or positions of the series, or species, to
#'   report. `NULL` (the default) takes them all. `plot()` draws one
#'   series' correlation with each other series as an estimate and
#'   interval. It draws the heatmap among several. `summary()` keeps the
#'   pairs that include a chosen series.
#' @param ... Unused. Anything passed here is refused.
#' @rdname mvgam_residcor-class
#' @method plot mvgam_residcor
#' @export
plot.mvgam_residcor <- function(
  x,
  type = c("correlation", "precision"),
  cluster = FALSE,
  rescale = FALSE,
  supported_only = FALSE,
  series = NULL,
  ...
) {
  type <- match.arg(type)
  checkmate::assert_flag(cluster)
  checkmate::assert_flag(rescale)
  checkmate::assert_flag(supported_only)
  rlang::check_dots_empty()
  set_color_scheme_local()

  if (!is.null(series)) {
    assert_residcor_summarised(x)
    series <- unique(resolve_series(series, x[["series_names"]]))
  }
  if (length(series) == 1L) {
    return(residcor_intervals(x, type, series, supported_only))
  }
  scale_name <- if (type == "correlation") {
    "Posterior\ncorrelation"
  } else {
    "Posterior\npartial\ncorrelation"
  }
  residcor_heatmap(residcor_panel(x, type, cluster, supported_only, series),
                   scale_name, rescale)
}


#' One series' correlation with every other, with its interval
#'
#' @param x A summarised `mvgam_residcor`
#' @param type `"correlation"` or `"precision"`
#' @param series Position of the series
#' @param supported_only Keep the pairs `sig_cor` keeps
#' @return A `ggplot` object
#' @noRd
residcor_intervals <- function(x, type, series, supported_only) {
  field <- if (type == "correlation") "cor" else "prec"
  estimate <- residcor_estimate(x, field)
  prob <- x[[if (field == "cor") "prob_nonzero" else "prec_prob_nonzero"]]
  rows <- data.frame(
    row = x[["series_names"]],
    Estimate = estimate[, series],
    Q_lower = x[[paste0(field, "_lower")]][, series],
    Q_upper = x[[paste0(field, "_upper")]][, series],
    sig = prob[, series] > x[["prob_threshold"]]
  )[-series, , drop = FALSE]
  if (supported_only) rows <- rows[rows$sig, , drop = FALSE]
  effect_intervals(
    rows, rows_lab = NULL,
    x_lab = paste(if (field == "cor") "Correlation" else "Partial correlation",
                  "with", x[["series_names"]][series])
  )
}


#' The correlation or partial correlation estimates of an object
#'
#' @param x A summarised `mvgam_residcor`
#' @param field `"cor"` or `"prec"`
#' @return Numeric matrix, or an error when `field` was not computed
#' @noRd
residcor_estimate <- function(x, field) {
  x[[field]] %||% stop(insight::format_error(c(
    "The 'mvgam_residcor' object holds no partial correlations.",
    i = "Pass 'partial = TRUE' to 'residual_cor()' to compute them."
  )), call. = FALSE)
}


#' The lower triangle of a summarised residual correlation, with the
#' supported pairs marked
#'
#' A pair is supported when its `prob_nonzero` exceeds the object's
#' `prob_threshold`, the rule of `sig_cor`.
#'
#' @param x A summarised `mvgam_residcor`
#' @param type `"correlation"` or `"precision"`
#' @param cluster Reorder by `cluster_cormat()`
#' @param supported_only Blank every pair that is not supported
#' @param series Positions of the series to draw, or `NULL` for all
#' @return Frame from `support_panel()`
#' @noRd
residcor_panel <- function(x, type = "correlation", cluster = FALSE,
                           supported_only = FALSE, series = NULL) {
  assert_residcor_summarised(x)
  field <- if (type == "correlation") "cor" else "prec"
  estimate <- residcor_estimate(x, field)
  prob <- x[[if (field == "cor") "prob_nonzero" else "prec_prob_nonzero"]]
  # The cluster order comes from every estimate, blanked or not
  idx <- if (cluster) cluster_cormat(estimate) else seq_len(nrow(estimate))
  if (!is.null(series)) idx <- idx[idx %in% series]
  support_panel(estimate, prob, x[["prob_threshold"]], supported_only,
                rows = idx, cols = idx, lower_only = TRUE)
}


#' Heatmap of one or more residual correlation panels
#'
#' @param panel Frame from `residcor_panel()`, optionally with `group`
#' @param scale_name Legend title
#' @param rescale Scale colour to the entries present
#' @param ncol Facet columns when `panel` has a `group` column
#' @return A `ggplot` object
#' @noRd
residcor_heatmap <- function(panel, scale_name, rescale, ncol = NULL) {
  lim <- if (rescale) symmetric_limit(panel$value) else 1
  matrix_heatmap(
    panel,
    mvgam_diverging_scale(name = scale_name, limits = c(-lim, lim)),
    layout = "triangle", ncol = ncol
  )
}


#' @param include_global Logical, for an `mvgam_residcor_list`. `TRUE`
#'   (the default) adds the `_global` correlation as one panel.
#' @param ncol Optional number of facet columns. Defaults to
#'   `ceiling(sqrt(n_panels))`.
#' @rdname mvgam_residcor-class
#' @method plot mvgam_residcor_list
#' @export
plot.mvgam_residcor_list <- function(x, include_global = TRUE,
                                      ncol = NULL, rescale = FALSE,
                                      supported_only = FALSE, ...) {
  checkmate::assert_flag(include_global)
  checkmate::assert_flag(rescale)
  checkmate::assert_flag(supported_only)
  rlang::check_dots_empty()
  set_color_scheme_local()
  keep <- if (isTRUE(include_global)) names(x) else
    setdiff(names(x), "_global")
  panel <- do.call(rbind, lapply(keep, function(g) {
    df <- residcor_panel(x[[g]], supported_only = supported_only)
    df$group <- g
    df
  }))
  residcor_heatmap(panel, "Posterior\ncorrelation", rescale, ncol)
}
