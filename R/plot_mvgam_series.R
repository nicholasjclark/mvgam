# Exploratory plots of the observed time series held on a fitted
# `mvgam` object, drawn by `plot.mvgam(x, type = "series")`. Plots of
# data before a fit go through `mvgam_data(plot = TRUE)`.

#' Observed time series exploratory plot
#'
#' Single-series: a 4-panel patchwork of the time series, its ACF,
#' its empirical CDF and its histogram. Multi-series: one faceted
#' time series plot. When `newdata` is supplied (or carried on the
#' fit as `object$test_data`), the test observations are overlaid in
#' black with a dashed line at the boundary.
#'
#' @param object A fitted `mvgam` object.
#' @param newdata Optional data frame / list of future
#'   observations with the same `time` and `series` columns as
#'   the training data. When omitted the function uses
#'   `object$test_data`.
#' @param series `NULL` (default), `"all"`, or a positive
#'   integer indexing the series levels. `NULL` resolves to
#'   `"all"` for multi-series fits and `1` for single-series.
#' @param resp Optional response of a multivariate fit. Where the
#'   responses are the series it narrows the plot to that response's
#'   series. Otherwise it names the response every series is drawn for,
#'   and `NULL` stacks one plot per response.
#' @param lines Logical, or `NULL` (the default). `TRUE` joins the
#'   occasions with a line, through their mean where several units
#'   share an occasion. `FALSE` draws points alone. `NULL` draws a line
#'   where each occasion holds one value and points otherwise.
#' @param n_bins Optional histogram bin count. Defaults to the
#'   number returned by `hist(..., plot = FALSE)$breaks` (at
#'   least 20).
#' @param log_scale Logical. Plot the response as
#'   `log(y + 1)` (multi-series view, where different scales
#'   are common).
#'
#' @return A `ggplot` (multi-series) or `patchwork`
#'   (single-series 4-panel) object. A long-frame multivariate fit
#'   without `resp` gives one `patchwork` stacking each response's plot.
#'
#' @noRd
plot_mvgam_series <- function(
  object,
  newdata = NULL,
  series = NULL,
  resp = NULL,
  lines = NULL,
  n_bins = NULL,
  log_scale = FALSE
) {
  checkmate::assert_class(object, "mvgam")
  # Where the responses are the series, one plot draws them all. On a
  # long frame each response gets its own plot, stacked in one figure.
  keyed <- is_response_keyed(object)
  if (!keyed) {
    fan <- mv_resp_fan_out(object, resp, combine = stack_response_plots)
    if (!is.null(fan)) return(fan)
  }
  resolve_resp(object, resp)
  time_var <- axis_vars(object)$time_var
  series_levels <- fitted_series_levels(object)
  test <- jsdgam_prediction_columns(object, newdata %||% object$test_data)
  if (!is.null(test) && !is.null(object$trend_metadata)) {
    validate_prediction_factor_levels(
      test, object$trend_metadata,
      series_label = series_column_label(object)
    )
  }

  # Where the responses are the series, a row is one occasion carrying
  # every response. Each series is then its own response's column. The
  # frame is stacked one response at a time. Everywhere else a row
  # names its series the way the fit identified it. Every series is
  # drawn for the one response in scope. A derived series axis has no
  # raw column to take the labels from.
  if (keyed && !is.null(resp)) {
    series_levels <- resp
  }
  labels <- if (keyed) {
    vapply(stats::setNames(series_levels, series_levels),
           function(key) response_column(object, key), character(1L))
  } else {
    response_column(object, resp)
  }
  long_of <- function(df, label) {
    if (is.null(df)) {
      return(NULL)
    }
    if (keyed) {
      return(do.call(rbind, lapply(series_levels, function(key) {
        series_long_df(df, labels[[key]], key, time_var, label)
      })))
    }
    series_long_df(df, labels, axis_row_series(object, df, required = TRUE),
                   time_var, label)
  }

  # A detection model's rows are visits and bands. Its series plot
  # draws each closure unit's total, the grain its checks use.
  closure <- is_closure_unit_family(object$family)
  if (closure) labels <- paste0(labels, " summed per unit")
  dat <- if (closure) {
    rbind(closure_unit_long_df(object, NULL, "train"),
          if (!is.null(test)) closure_unit_long_df(object, test, "validate"))
  } else {
    rbind(long_of(object$data, "train"), long_of(test, "validate"))
  }
  series_obs_plot(
    dat           = dat,
    labels        = labels,
    time_axis     = time_is_axis(object),
    series_levels = series_levels,
    series        = series,
    lines         = lines,
    n_bins        = n_bins,
    log_scale     = log_scale
  )
}


#' A plot of observed series from their long data frame
#'
#' Draws a faceted plot of every series when `series` resolves to
#' `"all"`. One series gets a four-panel grid of the time series,
#' histogram, ACF and empirical CDF. `plot_mvgam_series()` and
#' `mvgam_data()` both pass the frame `series_long_df()` builds.
#'
#' @param dat Data frame from `series_long_df()` holding `time`, `y`,
#'   `series` and `data`
#' @param labels Character response names for the y axis. A single name
#'   covers every series. A named vector gives one per series when each
#'   series is a different response. A facet over several responses
#'   takes a generic label.
#' @param series_levels Character vector of series levels
#' @param series Series to plot, as `NULL`, `"all"`, a name or an index
#' @param lines Logical flag, or `NULL`, as `plot_mvgam_series()` takes
#'   it
#' @param n_bins Integer histogram bin count, or `NULL`
#' @param log_scale Logical flag to plot `log(y + 1)`
#' @param time_axis Logical flag. `FALSE` when `time` keys sites, which
#'   are then drawn as one strip of points per series.
#' @return A `ggplot` for several series, or a `patchwork` grid for one
#' @noRd
series_obs_plot <- function(dat, labels, series_levels, series = NULL,
                             lines = NULL, n_bins = NULL,
                             log_scale = FALSE, time_axis = TRUE) {
  checkmate::assert_data_frame(dat)
  checkmate::assert_character(labels, min.len = 1L)
  checkmate::assert_character(series_levels, min.len = 1L)
  checkmate::assert_flag(lines, null.ok = TRUE)
  checkmate::assert_flag(log_scale)
  checkmate::assert_flag(time_axis)
  checkmate::assert_integerish(n_bins, lower = 1L, len = 1L,
                                null.ok = TRUE)
  set_color_scheme_local()

  series_idx <- resolve_series_index(series, series_levels)
  dat$series <- factor(dat$series, levels = series_levels)
  s_name <- if (identical(series_idx, "all")) NULL else {
    series_levels[series_idx]
  }
  response <- if (!is.null(s_name) && length(labels) > 1L) {
    labels[[s_name]]
  } else if (length(unique(labels)) == 1L) {
    labels[[1L]]
  } else {
    "Observed value"
  }

  # An ordinal response arrives as an ordered factor, which none of the
  # four panels can take. The rest of the package predicts on its level
  # index. The panels draw that index. The axis label lists the levels
  # in order.
  ordinal_levels <- NULL
  if (is.factor(dat$y)) {
    if (!is.ordered(dat$y)) {
      stop(insight::format_error(c(
        paste0("Response '", response, "' is an unordered factor."),
        i = "The series plots need an ordered response."
      )), call. = FALSE)
    }
    ordinal_levels <- levels(dat$y)
    dat$y <- as.integer(dat$y)
  }

  ylab <- if (log_scale) paste0("log(", response, " + 1)") else response
  if (!is.null(ordinal_levels)) {
    ylab <- paste0(ylab, " (", paste(ordinal_levels, collapse = " < "), ")")
  }
  if (log_scale) dat$y <- log(dat$y + 1)

  # Sites have no order. One series takes the panels of its values'
  # distribution alone.
  if (!time_axis) {
    if (is.null(s_name)) {
      return(series_site_plot(dat, ylab))
    }
    y_s <- dat$y[as.character(dat$series) == s_name]
    return(patchwork::wrap_plots(series_hist_panel(y_s, ylab, n_bins),
                                 series_ecdf_panel(y_s, ylab), ncol = 2L))
  }
  if (is.null(s_name)) {
    return(series_time_plot(dat, ylab, lines))
  }
  dat_s <- dat[as.character(dat$series) == s_name, , drop = FALSE]
  if (nrow(dat_s) == 0L) {
    stop(insight::format_error(c(
      "No observations found for the requested series.",
      x = paste0("Series: '", s_name, "'.")
    )), call. = FALSE)
  }
  # The ACF panel takes its values in time order, one per occasion. Sites
  # sharing an occasion enter as their mean.
  dat_s <- dat_s[order(dat_s$time), , drop = FALSE]
  patchwork::wrap_plots(
    series_time_plot(dat_s, ylab, lines, facet = FALSE),
    series_hist_panel(dat_s$y, ylab, n_bins),
    series_acf_panel(as.vector(tapply(dat_s$y, dat_s$time, mean))),
    series_ecdf_panel(dat_s$y, ylab),
    ncol = 2L, nrow = 2L, byrow = TRUE
  )
}


#' Each closure unit's observed total, in the long form of a series plot
#'
#' @param object A fitted `mvgam` object with a closure-unit family
#' @param newdata The test frame, or `NULL` for the training data
#' @param label Character tag for the `data` column
#' @return Data frame holding `time`, `y`, `series` and `data`, one row
#'   per closure unit
#' @noRd
closure_unit_long_df <- function(object, newdata, label) {
  checkmate::assert_data_frame(newdata, null.ok = TRUE)
  checkmate::assert_string(label)
  arrays <- closure_unit_arrays_for(object, newdata)
  units <- closure_unit_meta(object, arrays)
  frame <- prediction_frame(object, newdata)
  y <- as.numeric(frame[[response_column(object)]])
  data.frame(
    time = units$time,
    y = sum_within_closure_units(arrays, y),
    series = as.character(units$series),
    data = label,
    stringsAsFactors = FALSE
  )
}


#' Observed values of sites, summarised per series
#'
#' The sites of a fit whose time column keys them have no order. Each
#' series takes the mean of its sites' values, with a bar over the
#' middle 80% of sites. A response that is never negative adds the
#' proportion of sites above zero, which for a detection model is the
#' proportion where the species was seen. The series run in order of
#' that proportion, then of their mean. Training and test sites are
#' pooled.
#'
#' @param dat Data frame from `series_long_df()` or
#'   `closure_unit_long_df()`
#' @param ylab Character axis label of the values
#' @return A `ggplot` object, or a `patchwork` of two
#' @noRd
series_site_plot <- function(dat, ylab) {
  checkmate::assert_data_frame(dat)
  checkmate::assert_string(ylab)
  dat <- dat[!is.na(dat$y), , drop = FALSE]
  by_series <- split(dat$y, droplevels(dat$series))
  stats <- data.frame(
    series = names(by_series),
    above = vapply(by_series, function(y) mean(y > 0), numeric(1L)),
    mean = vapply(by_series, mean, numeric(1L)),
    lower = vapply(by_series, stats::quantile, numeric(1L), probs = 0.1,
                   names = FALSE),
    upper = vapply(by_series, stats::quantile, numeric(1L), probs = 0.9,
                   names = FALSE)
  )
  with_above <- all(dat$y >= 0) && any(dat$y == 0)
  rank <- if (with_above) order(stats$above, stats$mean) else
    order(stats$mean)
  stats$series <- factor(stats$series, levels = stats$series[rank])

  means <- ggplot2::ggplot(stats, ggplot2::aes(y = .data$series)) +
    ggplot2::geom_linerange(
      ggplot2::aes(xmin = .data$lower, xmax = .data$upper),
      colour = mvgam_colour("light_highlight"), linewidth = 1.2
    ) +
    mvgam_outlined_points(mapping = ggplot2::aes(x = .data$mean),
                          fill = mvgam_colour("dark_highlight"),
                          size = 2.6, alpha = 1) +
    ggplot2::labs(x = ylab, y = NULL) +
    mvgam_theme()
  if (!with_above) {
    return(means)
  }
  above <- ggplot2::ggplot(stats, ggplot2::aes(x = .data$above,
                                               y = .data$series)) +
    ggplot2::geom_col(fill = mvgam_colour("mid"), width = 0.7) +
    ggplot2::scale_x_continuous(limits = c(0, 1),
                                expand = ggplot2::expansion(c(0, 0.02))) +
    ggplot2::labs(x = "Proportion of units above zero", y = NULL) +
    mvgam_theme()
  patchwork::wrap_plots(
    above,
    means + ggplot2::theme(axis.text.y = ggplot2::element_blank()),
    ncol = 2L
  )
}


#' The series a series plot draws
#'
#' `NULL` selects every series of a multi-series fit and the single series
#' of a one-series fit. Names and indices go through `resolve_series()`,
#' the parser every series-aware function uses.
#'
#' @param series Series to plot, as `NULL`, `"all"`, a name or an index
#' @param series_levels Character vector of series levels
#' @return `"all"`, or the integer index of one series
#' @noRd
resolve_series_index <- function(series, series_levels) {
  checkmate::assert_character(series_levels, min.len = 1L)
  n_series <- length(series_levels)
  if (is.null(series)) {
    return(if (n_series > 1L) "all" else 1L)
  }
  idx <- resolve_series(series, series_levels)
  if (length(idx) == n_series && n_series > 1L) {
    return("all")
  }
  if (length(idx) != 1L) {
    stop(insight::format_error(c(
      "'series' selects one series on this plot.",
      x = paste0("Got ", length(idx), " of ", n_series, " series."),
      i = "Use 'all' to draw every series."
    )), call. = FALSE)
  }
  idx
}


#' A training or test frame in the long form the series plots take
#'
#' The caller names the response column and the series of each row.
#' Both depend on the model, which the frame alone cannot supply.
#'
#' @param df Data frame of training or test data, or `NULL`
#' @param response Character name of the response column
#' @param series Vector of series labels, one per row or a single label
#' @param time_var Character name of the time column
#' @param label Character tag for the `data` column, `"train"` or
#'   `"validate"`
#' @return Data frame holding `time`, `y`, `series` and `data`, or
#'   `NULL` when `df` is `NULL`. `rbind()` drops a `NULL` block.
#' @noRd
series_long_df <- function(df, response, series, time_var, label) {
  checkmate::assert(
    checkmate::check_data_frame(df),
    checkmate::check_list(df),
    checkmate::check_null(df)
  )
  checkmate::assert_string(response)
  checkmate::assert_string(time_var)
  checkmate::assert_string(label)
  if (is.null(df)) {
    return(NULL)
  }
  if (!response %in% names(df)) {
    stop(insight::format_error(c(
      "Response variable not found in data.",
      x = paste0("Expected: '", response, "'."),
      i = paste0("Got columns: ",
                 paste0("'", names(df), "'", collapse = ", "), ".")
    )), call. = FALSE)
  }
  data.frame(
    time = df[[time_var]],
    y = df[[response]],
    series = as.character(series),
    data = label,
    stringsAsFactors = FALSE
  )
}


#' The total of each closure unit in a long series frame
#'
#' A unit is a series at a time, within any further key columns such as
#' a multi-season `site`.
#'
#' @param long Data frame from `series_long_df()`
#' @param keys Data frame of the further key columns, one row per row
#'   of `long`. It may have no columns.
#' @return `long` with one row per unit, its `y` the unit's total
#' @noRd
closure_unit_totals <- function(long, keys) {
  checkmate::assert_data_frame(long)
  checkmate::assert_data_frame(keys, nrows = nrow(long))
  unit <- interaction(c(long[c("series", "time")], keys), drop = TRUE,
                      lex.order = TRUE)
  first <- !duplicated(unit)
  out <- long[first, , drop = FALSE]
  out$y <- as.vector(rowsum(long$y, unit, reorder = FALSE))
  rownames(out) <- NULL
  out
}


#' Observed series plotted over time
#'
#' Training observations take the active palette. Test observations
#' are drawn in black after a dashed line at the boundary. A missing `y`
#' breaks the line at an unobserved occasion. Missing values are dropped
#' without the ggplot2 removal notice, which would repeat on every
#' render for a gap at the end of a series.
#'
#' @param dat Data frame from `series_long_df()`
#' @param ylab Character y-axis label
#' @param lines Logical flag, or `NULL`, as `plot_mvgam_series()` takes
#'   it
#' @param facet Logical flag to draw one panel per series. The
#'   single-series grid sets it to `FALSE`.
#' @return A `ggplot` object
#' @noRd
series_time_plot <- function(dat, ylab, lines, facet = TRUE) {
  checkmate::assert_data_frame(dat)
  checkmate::assert_string(ylab)
  checkmate::assert_flag(lines, null.ok = TRUE)
  checkmate::assert_flag(facet)
  cut_t <- if (any(dat$data == "validate")) {
    min(dat$time[dat$data == "validate"], na.rm = TRUE)
  } else {
    NA_real_
  }
  # Several sites at one occasion, as in a multi-season detection model,
  # each take a point. A line through them joins the occasions' means.
  shared <- anyDuplicated(dat[c("series", "time", "data")]) > 0L
  lines <- lines %||% !shared
  geom_line <- if (lines && shared) {
    ggplot2::geom_line(
      data = stats::aggregate(y ~ series + time + data, dat, mean),
      linewidth = 0.9
    )
  } else if (lines) {
    ggplot2::geom_line(linewidth = 0.75, na.rm = TRUE)
  }
  geom_points <- if (shared || !lines) {
    mvgam_outlined_points(
      mapping = ggplot2::aes(fill = data),
      position = if (shared) {
        ggplot2::position_jitter(width = 0.12, height = 0, seed = 1L)
      } else {
        "identity"
      }
    )
  }
  whole <- all(dat$time == round(dat$time), na.rm = TRUE)
  obs_colours <- c(train = mvgam_colour("dark"), validate = "black")
  p <- ggplot2::ggplot(
    dat, ggplot2::aes(x = time, y = y, colour = data)
  ) +
    geom_points +
    geom_line +
    scale_x_steps("Time", whole = whole) +
    ggplot2::scale_colour_manual(values = obs_colours, guide = "none") +
    ggplot2::scale_fill_manual(values = obs_colours, guide = "none") +
    mvgam_cut_layer(cut_t) +
    ggplot2::labs(title = if (!facet) "Time series", y = ylab) +
    mvgam_theme()
  if (facet) p + mvgam_facet_series() else p
}


#' Histogram panel of one observed series
#'
#' A missing `y` is dropped without the ggplot2 removal notice, as in
#' `series_time_plot()`.
#'
#' @param y Numeric response values
#' @param ylab Character x-axis label
#' @param n_bins Integer bin count, or `NULL` for at least 20 bins
#' @return A `ggplot` object
#' @noRd
series_hist_panel <- function(y, ylab, n_bins = NULL) {
  checkmate::assert_numeric(y)
  checkmate::assert_string(ylab)
  if (is.null(n_bins)) {
    n_bins <- max(
      length(graphics::hist(y, plot = FALSE)$breaks), 20L
    )
  }
  ggplot2::ggplot(data.frame(y = y), ggplot2::aes(x = y)) +
    ggplot2::geom_histogram(
      bins = n_bins, fill = mvgam_colour("dark"), colour = "white",
      na.rm = TRUE
    ) +
    # Counts take whole-number ticks
    ggplot2::scale_y_continuous(breaks = function(limits) {
      breaks <- pretty(limits)
      breaks[breaks == round(breaks)]
    }) +
    ggplot2::labs(title = "Histogram", x = ylab, y = "Count") +
    mvgam_theme()
}


#' Autocorrelation panel of one observed series
#'
#' @param y Numeric response values in time order. A missing value is
#'   passed to `stats::acf()`, which skips the pairs it enters.
#' @return A `ggplot` object with 95% bounds for white noise
#' @noRd
series_acf_panel <- function(y) {
  checkmate::assert_numeric(y)
  acf_y <- stats::acf(y, plot = FALSE, na.action = stats::na.pass)
  df <- data.frame(
    lag = as.numeric(acf_y$lag[, 1, 1]),
    acf = as.numeric(acf_y$acf[, , 1])
  )
  ci <- stats::qnorm(0.975) / sqrt(acf_y$n.used)
  ggplot2::ggplot(df, ggplot2::aes(x = lag, y = 0, yend = acf)) +
    acf_reference_layers(ci) +
    ggplot2::geom_segment(
      colour = mvgam_colour("dark"), linewidth = 1
    ) +
    ggplot2::labs(title = "ACF", x = "Lag", y = "Autocorrelation") +
    mvgam_theme()
}


#' Empirical CDF panel of one observed series
#'
#' @param y Numeric response values. Missing values are dropped.
#' @param ylab Character x-axis label
#' @return A `ggplot` object
#' @noRd
series_ecdf_panel <- function(y, ylab) {
  checkmate::assert_numeric(y)
  checkmate::assert_string(ylab)
  y_clean <- y[!is.na(y)]
  rng <- range(y_clean)
  df <- data.frame(x = seq(rng[1L], rng[2L], length.out = 100L))
  df$y <- stats::ecdf(y_clean)(df$x)
  ggplot2::ggplot(df, ggplot2::aes(x = x, y = y)) +
    ggplot2::geom_line(
      colour = mvgam_colour("dark"), linewidth = 0.75
    ) +
    ggplot2::scale_y_continuous(limits = c(0, 1)) +
    ggplot2::labs(title = "CDF", x = ylab, y = "Empirical CDF") +
    mvgam_theme()
}
