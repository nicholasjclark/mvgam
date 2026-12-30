# plot.mvgam dispatch tests — mock each downstream target so we
# don't need a Stan fit, then confirm the right one was called
# with the right args.

.make_stub_mvgam <- function() {
  obj <- list(
    formula = stats::as.formula("y ~ 1"),
    family = stats::gaussian(),
    data = data.frame(y = rnorm(20L)),
    fit = list()
  )
  class(obj) <- c("mvgam", "brmsfit")
  obj
}

# Internal helper: install a sentinel mock for `fn_name` in
# mvgam's namespace, returning a flag list mutated when called.
.install_route_mock <- function(fn_name, value = "called") {
  flag <- new.env(parent = emptyenv())
  flag$called <- FALSE
  flag$args <- NULL
  stub <- function(...) {
    flag$called <- TRUE
    flag$args <- list(...)
    value
  }
  bindings <- list(stub)
  names(bindings) <- fn_name
  do.call(
    testthat::local_mocked_bindings,
    c(bindings, list(.env = parent.frame()))
  )
  flag
}

test_that("default type is 'residuals' and routes to mvgam_resid_panel", {
  f <- .install_route_mock("mvgam_resid_panel", value = "panel")
  out <- plot(.make_stub_mvgam(), series = 2L)
  expect_equal(out, "panel")
  expect_identical(f$args$series, 2L)
})

test_that("type = 'smooths' routes to conditional_smooths", {
  # A minimal mvgam_conditional_smooths in place of a fit. Its own
  # plot method builds the panel, which plot() returns as a ggplot.
  dummy_df <- data.frame(
    env = seq(-1, 1, length.out = 5L),
    estimate__ = c(-0.4, 0.1, 0.5, 0.1, -0.4),
    lower__    = c(-0.9, -0.4, 0.0, -0.4, -0.9),
    upper__    = c( 0.1,  0.6, 1.0,  0.6,  0.1)
  )
  attr(dummy_df, "effects")   <- "env"
  attr(dummy_df, "surface")   <- FALSE
  attr(dummy_df, "response")  <- "s(env)"
  attr(dummy_df, "spaghetti") <- NULL
  attr(dummy_df, "points")    <- NULL
  cs_mock <- structure(
    list(`s(env)` = dummy_df),
    class = c("mvgam_conditional_smooths", "list")
  )
  f <- .install_route_mock("conditional_smooths", value = cs_mock)
  out <- plot(.make_stub_mvgam(), type = "smooths")
  expect_s3_class(out, "ggplot")
})

test_that("type = 'factors' routes to plot_factors", {
  f <- .install_route_mock("plot_factors", value = "fac")
  expect_equal(plot(.make_stub_mvgam(), type = "factors"), "fac")
})

test_that("types 'data' and 'series' draw the observed data", {
  f <- .install_route_mock("plot_mvgam_series", value = "ts")
  expect_equal(plot(.make_stub_mvgam(), type = "data"), "ts")
  expect_equal(plot(.make_stub_mvgam(), type = "series"), "ts")
})

test_that("type = 'trend' calls hindcast then plot.mvgam_forecast", {
  fc_stub <- structure(list(), class = "mvgam_forecast")
  f_hc <- .install_route_mock("hindcast", value = fc_stub)
  f_plot <- .install_route_mock("plot.mvgam_forecast", value = "tr_plot")
  with_trend <- .make_stub_mvgam()
  with_trend$mv_spec <- list(trend_specs = list(trend = "AR"))
  expect_equal(plot(with_trend, type = "trend"), "tr_plot")
  expect_true(f_hc$called)
})

