# The tests of test-plot-mvgam-series.R that assemble a model or run for
# 0.2 s or more. CRAN skips this file. CI and local runs take it.
skip_on_cran()
# Unit tests for the internal `plot_mvgam_series` helpers.
# Exercises validation, the long-format extractor, and each
# small panel builder without requiring a Stan fit.

.make_stub_fit <- function(
  n_series = 1L,
  n_time = 30L,
  with_test = FALSE,
  seed = 1L
) {
  set.seed(seed)
  series_levels <- paste0("s", seq_len(n_series))
  d <- data.frame(
    y = rnorm(n_time * n_series),
    time = rep(seq_len(n_time), n_series),
    series = factor(
      rep(series_levels, each = n_time),
      levels = series_levels
    )
  )
  test_d <- if (with_test) {
    data.frame(
      y = rnorm(5L * n_series),
      time = rep(n_time + seq_len(5L), n_series),
      series = factor(
        rep(series_levels, each = 5L), levels = series_levels
      )
    )
  } else {
    NULL
  }
  obj <- list(
    data = d,
    test_data = test_d,
    formula = stats::as.formula("y ~ 1"),
    family = stats::gaussian(),
    trend_metadata = mock_axis_record(d)
  )
  class(obj) <- c("mvgam", "brmsfit")
  obj
}

test_that("plot_mvgam_series takes one series in time order", {
  fit <- .make_stub_fit()
  # The ACF follows time order on a frame holding its rows out of
  # order.
  shuffled <- fit
  shuffled$data <- fit$data[sample(nrow(fit$data)), ]
  acf_panel <- mvgam:::plot_mvgam_series(shuffled, series = 1L)[[3L]]
  expect_equal(
    acf_panel$data$acf[acf_panel$data$lag == 1],
    stats::acf(fit$data$y, plot = FALSE)$acf[2L]
  )
})

test_that("plot_mvgam_series multi-series default is faceted ggplot", {
  fit <- .make_stub_fit(n_series = 3L)
  p <- mvgam:::plot_mvgam_series(fit)
  expect_true(inherits(p$facet, "FacetWrap"))
  # Units sharing an occasion each take a point. 'lines = TRUE' adds
  # the line through their observed means.
  shared <- data.frame(time = c(1, 1, 2, 2), y = c(0, 2, 4, 6),
                       series = "a", data = "train")
  shared <- rbind(shared, transform(shared, series = "b", y = y + 1))
  geoms <- function(p) {
    unname(vapply(p$layers, function(l) class(l$geom)[1L], ""))
  }
  expect_identical(geoms(mvgam:::series_obs_plot(shared, "y", c("a", "b"))),
                   "GeomPoint")
  with_mean <- mvgam:::series_obs_plot(shared, "y", c("a", "b"),
                                       lines = TRUE)
  expect_equal(with_mean$layers[[2L]]$data$y, c(1, 2, 5, 6))
  # Sites without an order give each series its proportion above zero
  by_site <- mvgam:::series_obs_plot(shared, "y", c("a", "b"),
                                     time_axis = FALSE)
  expect_equal(by_site[[1L]]$data$above, c(0.75, 1))
})

test_that("plot_mvgam_series auto-fetches object$test_data", {
  fit <- .make_stub_fit(with_test = TRUE)
  p <- mvgam:::plot_mvgam_series(fit, series = 1L)
  # Cut line should appear because newdata was attached. Walk
  # the patchwork's first panel (TS) layers for a GeomVline.
  ts_panel <- p[[1L]]
  geoms <- vapply(
    ts_panel$layers,
    function(l) class(l$geom)[1L], character(1L)
  )
  expect_true("GeomVline" %in% geoms)
})
