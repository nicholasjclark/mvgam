# Hierarchical distance sampling: the `distsamp()` family.
#
# A closure unit holds the surveys of one site in one season. Its rows
# are distance bands, one per band and visit, each counting the
# individuals detected in the band on that visit. The unit's abundance
# `M ~ Poisson(mu)` is marginalised. An individual present is available
# on a visit with probability `phi`. When available, it is detected in
# a band with the probability `pi` that the detection function and the
# survey geometry give.


#' The detection functions `distsamp()` offers
#'
#' One entry per key. `g` is the detection function, the probability of
#' detecting an individual at distance `x`. `bin` gives the probability
#' that an individual placed uniformly in the strip is detected in the
#' band `[lo, hi)`. The placement density is `1 / w` along a line
#' transect and `2 x / w^2` around a point. `stan` holds the log of
#' the same band probability as Stan expressions for the two transects.
#' A closed form differences its terms with `log_diff_exp()`. A `sigma`
#' far below the band's edges then gives a large finite penalty, with a
#' gradient back toward the data. `shape` marks
#' a key with a shape parameter. `label` names the key and `tex` writes
#' `g` in LaTeX, from the symbols of its scale and shape, for
#' `methods_md()`.
#'
#' Each key states its R and Stan forms in one entry. A key added here
#' reaches both sides. A test compares the two. The half-normal line
#' form takes upper-tail normal probabilities, which keep their
#' precision far out in the strip where `Phi(b) - Phi(a)` cancels to
#' zero. `hazard` has no closed form. `hazard_bin_prob()` integrates it
#' in R. The Stan function `hazard_bin()` repeats that quadrature at the
#' same nodes.
#'
#' @return A named list of keys
#' @noRd
distsamp_key_table <- function() {
  list(
    halfnormal = list(
      shape = FALSE,
      label = "half-normal",
      tex = function(sigma, shape) {
        paste0("\\exp\\left(-x^2 / 2 ", sigma, "^2\\right)")
      },
      g = function(x, sigma, shape) exp(-x^2 / (2 * sigma^2)),
      bin = function(lo, hi, w, sigma, shape, transect) {
        if (transect == "line") {
          sigma * sqrt(2 * pi) / w *
            (stats::pnorm(lo / sigma, lower.tail = FALSE) -
               stats::pnorm(hi / sigma, lower.tail = FALSE))
        } else {
          2 * sigma^2 / w^2 *
            (exp(-lo^2 / (2 * sigma^2)) - exp(-hi^2 / (2 * sigma^2)))
        }
      },
      stan = c(
        line = paste0("log(sigma * sqrt(pi() / 2) / w) + log_diff_exp(",
                      "distsamp_log_erfc(lo / (sigma * sqrt2())), ",
                      "distsamp_log_erfc(hi / (sigma * sqrt2())))"),
        point = paste0("log(2 * square(sigma / w)) + log_diff_exp(",
                       "-square(lo) / (2 * square(sigma)), ",
                       "-square(hi) / (2 * square(sigma)))")
      )
    ),
    negexp = list(
      shape = FALSE,
      label = "negative exponential",
      tex = function(sigma, shape) paste0("\\exp(-x / ", sigma, ")"),
      g = function(x, sigma, shape) exp(-x / sigma),
      bin = function(lo, hi, w, sigma, shape, transect) {
        if (transect == "line") {
          sigma / w * (exp(-lo / sigma) - exp(-hi / sigma))
        } else {
          2 * sigma / w^2 * ((lo + sigma) * exp(-lo / sigma) -
                               (hi + sigma) * exp(-hi / sigma))
        }
      },
      stan = c(
        line = "log(sigma / w) + log_diff_exp(-lo / sigma, -hi / sigma)",
        point = paste0("log(2 * sigma / square(w)) + log_diff_exp(",
                       "log(lo + sigma) - lo / sigma, ",
                       "log(hi + sigma) - hi / sigma)")
      )
    ),
    hazard = list(
      shape = TRUE,
      label = "hazard-rate",
      tex = function(sigma, shape) {
        paste0("1 - \\exp\\left(-(x / ", sigma, ")^{-", shape, "}\\right)")
      },
      g = hazard_rate,
      bin = function(lo, hi, w, sigma, shape, transect) {
        hazard_bin_prob(lo, hi, w, sigma, shape, transect, gauss_legendre())
      },
      stan = c(
        line = "log(hazard_bin(lo, hi, w, sigma, shape, gl_x, gl_w, 0))",
        point = "log(hazard_bin(lo, hi, w, sigma, shape, gl_x, gl_w, 1))"
      )
    )
  )
}


#' The hazard-rate detection function
#'
#' @param x Distance
#' @param sigma,shape Scale and shape
#' @return `1 - exp(-(x / sigma)^-shape)`, shaped as the arguments
#' @noRd
hazard_rate <- function(x, sigma, shape) -expm1(-(x / sigma)^(-shape))


#' The hazard-rate band probability, by quadrature
#'
#' The hazard rate `g(x) = 1 - exp(-(x / sigma)^-b)` falls from 1 to 0
#' around `x = sigma`, over a range of `log(x)` about `1 / b` wide. Its
#' fall is steep for a large shape `b`. A Gauss-Legendre rule over a
#' whole band misses it. The band is cut at `sigma * exp(-3 / b)`,
#' `sigma` and `sigma * exp(3 / b)`, each clamped into the band. The
#' piece below the first cut is integrated over `x`, where `g` is near
#' 1. Each piece above it is integrated over `log(x)`, where the power
#' law tail of `g` becomes an exponential. With 8 nodes per piece the
#' relative error stays below 1e-7 against `stats::integrate()`, for a
#' shape of 1 to 6 and a scale of 0.05 to 3 strip widths. Twelve nodes
#' reach 1e-11 at half again the cost of each gradient.
#'
#' A clamped cut outside the band gives a piece of zero width, which
#' adds nothing. The pieces then need no branch. The arguments can then
#' be matrices of draws. The Stan function skips those pieces.
#'
#' @inheritParams distsamp_bin_prob
#' @param transect `"line"` or `"point"`
#' @param nodes The list `gauss_legendre()` returns
#' @return The band probabilities, shaped as `sigma`
#' @noRd
hazard_bin_prob <- function(lo, hi, w, sigma, shape, transect, nodes) {
  clamp <- function(x) pmin(pmax(x, lo), hi)
  edges <- list(lo, clamp(sigma * exp(-3 / shape)), clamp(sigma),
                clamp(sigma * exp(3 / shape)), hi)
  total <- 0
  for (j in 1:4) {
    on_log <- j > 1L
    a <- if (on_log) log(edges[[j]]) else edges[[j]]
    z <- if (on_log) log(edges[[j + 1L]]) else edges[[j + 1L]]
    half <- (z - a) / 2
    for (k in seq_along(nodes$x)) {
      u <- (a + z) / 2 + half * nodes$x[k]
      x <- if (on_log) exp(u) else u
      f <- if (transect == "line") 1 / w else 2 * x / w^2
      jac <- if (on_log) x else 1
      total <- total + half * nodes$w[k] * hazard_rate(x, sigma, shape) *
        f * jac
    }
  }
  total
}


#' Gauss-Legendre nodes and weights on `[-1, 1]`
#'
#' The eigenvalues of the Jacobi matrix are the nodes. The squared
#' first components of its eigenvectors, times two, are the weights
#' (Golub and Welsch 1969).
#'
#' @param n Number of nodes
#' @return A list of `x` and `w`, each of length `n`, `x` increasing
#' @noRd
gauss_legendre <- function(n = 8L) {
  checkmate::assert_int(n, lower = 2L)
  k <- seq_len(n - 1L)
  beta <- k / sqrt(4 * k^2 - 1)
  jacobi <- matrix(0, n, n)
  jacobi[cbind(k, k + 1L)] <- beta
  jacobi[cbind(k + 1L, k)] <- beta
  eig <- eigen(jacobi, symmetric = TRUE)
  ord <- order(eig$values)
  list(x = eig$values[ord], w = 2 * eig$vectors[1L, ord]^2)
}


#' The probability that an individual in the strip is detected in a
#' band
#'
#' Arguments recycle elementwise. A matrix of draws of `sigma` then
#' pairs with matrices of the edges.
#'
#' @param lo,hi Band edges
#' @param w Strip width
#' @param sigma Scale of the detection function
#' @param shape Shape of the hazard-rate key, `NULL` for the others
#' @param design The list `distsamp_design()` returns
#' @return The band probabilities, shaped as `sigma`
#' @noRd
distsamp_bin_prob <- function(lo, hi, w, sigma, shape = NULL, design) {
  checkmate::assert_list(design)
  distsamp_key_table()[[design$key]]$bin(lo, hi, w, sigma, shape,
                                           design$transect)
}


#' Distance sampling family for counts by distance band
#'
#' For surveys that record how far each detected individual was from a
#' line or a point, binned into distance bands. Detection falls with
#' distance. The band counts then estimate both the detection function
#' and the abundance (Buckland et al. 2001). The data hold one row per
#' band and visit. The rows sharing a `series` and a `time` belong to
#' one closure unit, whose abundance `M` is Poisson with mean `mu`.
#' The likelihood marginalises each unit's abundance (Royle, Dawson and
#' Bates 2004). The abundance can follow an mvgam trend through
#' `trend_formula`.
#'
#' `bf(y ~ habitat, sigma ~ observer)` models abundance and the scale
#' of the detection function, each with its own formula. `mu` takes the
#' log link. `offset(log(area))` in the abundance formula turns it into
#' a density. [predict()] with `type = "latent_state"` gives each
#' unit's abundance given its counts. `type = "detection"` gives the
#' probability that an individual in the strip is recorded on a visit.
#'
#' @param transect `"line"` (the default) or `"point"`, the survey
#'   geometry. An individual within the strip is placed uniformly along
#'   a line, or uniformly over the disc around a point.
#' @param key The detection function: `"halfnormal"` (the default)
#'   \eqn{g(x) = \exp(-x^2 / 2\sigma^2)}, `"negexp"`
#'   \eqn{g(x) = \exp(-x / \sigma)}, or `"hazard"`
#'   \eqn{g(x) = 1 - \exp(-(x / \sigma)^{-b})} with a shape `b`
#'   estimated as the parameter `shape`.
#' @param availability Logical. `TRUE` estimates `phi`, the probability
#'   that an individual present is available for detection on a visit.
#'   Animals that dive, call intermittently or leave the plot between
#'   visits are available on only some of them (Chandler, Royle and
#'   King 2011). It needs repeated visits.
#' @inheritParams nmix
#'
#' @section Data layout:
#' Each row holds the count `y` of individuals detected in one distance
#' band on one visit. Two columns give the band: `dist_lo` and
#' `dist_hi`, in the same units. Every band of a unit appears on every
#' visit, with a zero where nothing was seen. The largest `dist_hi` of
#' a unit is its strip width `w`. Detections beyond it are truncated. A
#' unit surveyed more than once needs a `visit` column numbering its
#' visits.
#'
#' The abundance covers the whole strip, from the line or point out to
#' `w`. A unit whose nearest band starts above 0 recorded no individual
#' closer than that band. The likelihood then counts those individuals
#' as undetected.
#'
#' @section Visits and availability:
#' A unit surveyed once takes the closed form. Each band count is
#' Poisson with mean `mu * phi * pi`, where `pi` is the band's
#' detection probability. Several visits to a unit share its
#' abundance. The likelihood then sums over the abundance up to the
#' cap, as [nmix()] does. Each visit's counts are multinomial given the
#' abundance. A `cap` column sets the cap. Without one the cap is a
#' unit's largest visit total plus 100. [latent_N_saturation()] reports
#' a cap that binds. With `availability = FALSE`, `phi` is 1 and every
#' individual present is available on every visit.
#'
#' @section Priors:
#' `sigma` is on the scale of the distances, with a log link. Its
#' default prior centres it on half the widest strip `w`:
#' `lognormal(log(w / 2), 1)` as a scalar, or `normal(log(w / 2), 1)`
#' on its intercept with a formula. `phi` takes the priors of the
#' detection probability of [nmix()]. The hazard-rate `shape` takes
#' `lognormal(log(2), 0.5)`. [get_prior()] lists the defaults for the
#' data.
#'
#' @section Identification:
#' The distances identify the detection function. The detection
#' probability follows from it. One survey per unit then separates
#' abundance from detection. Only repeated visits identify `phi`.
#' `availability = TRUE` is refused when no unit has more than one
#' visit.
#'
#' @inheritSection nmix Threading
#'
#' @return A family object to pass to [mvgam()].
#'
#' @references
#' Buckland, S. T., Anderson, D. R., Burnham, K. P., Laake, J. L.,
#'   Borchers, D. L. and Thomas, L. (2001). *Introduction to Distance
#'   Sampling*. Oxford University Press.
#'
#' Royle, J. A., Dawson, D. K. and Bates, S. (2004). Modeling abundance
#'   effects in distance sampling. *Ecology*, 85, 1591-1597.
#'   \doi{10.1890/03-3127}
#'
#' Chandler, R. B., Royle, J. A. and King, D. I. (2011). Inference about
#'   density and temporary emigration in unmarked populations.
#'   *Ecology*, 92, 1429-1435. \doi{10.1890/10-2433.1}
#'
#' @examples
#' # Counts in four distance bands from 60 line transects, each walked
#' # once. The state `mu` is the expected number of individuals in the
#' # strip and `sigma` the scale of the detection function.
#' simdat <- sim_closure_unit_data(
#'   family = distsamp(), n_species = 1L, n_sites = 60L, n_visits = 1L,
#'   dist_breaks = c(0, 10, 25, 45, 70), seed = 3L
#' )
#' head(simdat$data_train)
#'
#' \dontrun{
#' mod <- mvgam(
#'   bf(y ~ env, sigma ~ tod_c),
#'   data   = simdat$data_train,
#'   family = distsamp(),
#'   chains = 2,
#'   silent = 2
#' )
#' summary(mod)
#'
#' # The detection function, with the counts scaled to it
#' plot(detection_function(mod))
#'
#' # Abundance in the strip, given each transect's counts
#' head(predict(mod, type = "latent_state"))
#'
#' # A hazard-rate key integrates numerically. Compiling with the
#' # first stanc optimisation level shortens each gradient.
#' mod_hz <- mvgam(
#'   bf(y ~ env, sigma ~ tod_c),
#'   data   = simdat$data_train,
#'   family = distsamp(key = "hazard"),
#'   backend = "cmdstanr",
#'   stanc_options = list("O1"),
#'   chains = 2,
#'   silent = 2
#' )
#' loo_compare(loo(mod), loo(mod_hz))
#' }
#'
#' @seealso [nmix()] and [occ()] for the other detection families.
#'   [bin_distances()] bins a table of detection distances.
#'   [detection_function()] plots the fitted detection function. The
#'   `r mvgam_article("distance", "distance sampling article")` fits
#'   one species, a community and a multi-year survey.
#'
#' @family observation families
#' @export
distsamp <- function(transect = c("line", "point"),
                     key = c("halfnormal", "negexp", "hazard"),
                     availability = FALSE,
                     multi_season = FALSE) {
  transect <- match.arg(transect)
  key <- match.arg(key)
  checkmate::assert_flag(availability)
  shape <- distsamp_key_table()[[key]]$shape
  links <- c(mu = "log", sigma = "log",
             if (availability) c(phi = "logit"),
             if (shape) c(shape = "log"))
  ub <- c(mu = NA, sigma = NA,
          if (availability) c(phi = 1),
          if (shape) c(shape = NA))
  fam <- detection_family(
    "distsamp", links, ub = ub, vars = DISTSAMP_VARS,
    default_cap_buffer = 100L, multi_season = multi_season
  )
  attr(fam, "mvgam_distsamp") <- list(
    transect = transect, key = key, availability = availability
  )
  fam
}

# The Stan data the `distsamp()` density takes after `N_unit` and
# `n_rep`, in argument order. `CLOSURE_UNIT_ARG_TYPES` gives their types.
DISTSAMP_VARS <- c(
  "visit_idx", "K_max", "Y_max", "log_n_lookup", "n_visit",
  "visit_of_row", "band_of_row", "band_lo", "band_hi", "band_w", "gl_x",
  "gl_w"
)


# The columns giving each row's distance band
DISTSAMP_EDGES <- c("dist_lo", "dist_hi")


#' The bands and visits of each distance-sampling unit
#'
#' A unit's visits are numbered in order of first appearance. A frame
#' without a `visit` column holds one visit per unit. Two numberings are
#' kept. `row_visit` numbers every row of the frame, as the post-fit
#' paths take every row. `visit_of_row` renumbers the observed visits of
#' each unit from 1, as the Stan density sums over them. A visit whose
#' every response is missing leaves no gap in it.
#'
#' The band edges are kept for every row of the frame. The Stan data
#' takes the observed rows, which `make_distsamp_stanvars()` selects.
#' The strip width of a unit is the largest `dist_hi` of its observed
#' visits. A missed visit's bands were never surveyed.
#'
#' @param data The frame the arrays are built from
#' @param row_unit Each row's unit, as `build_closure_unit_arrays()`
#'   numbers them
#' @param rows_by_unit The observed rows of each unit
#' @return A list of `row_visit`, `visit_of_row`, `n_visit`, `dist_lo`,
#'   `dist_hi` and `strip_w`
#' @noRd
distsamp_unit_arrays <- function(data, row_unit, rows_by_unit) {
  checkmate::assert_data_frame(data)
  checkmate::assert_list(rows_by_unit)
  n_unit <- length(rows_by_unit)
  visit <- frame_visits(data)
  row_visit <- rep(NA_integer_, nrow(data))
  rows_of_unit <- closure_unit_row_split(
    list(row_unit = row_unit, N_unit = n_unit)
  )
  for (rows in rows_of_unit) {
    row_visit[rows] <- match(visit[rows], unique(visit[rows]))
  }
  observed <- rep(FALSE, nrow(data))
  observed[unlist(rows_by_unit)] <- TRUE
  refuse_bad_distance_bands(data, row_unit, observed)
  visit_of_row <- matrix(1L, n_unit, max(lengths(rows_by_unit), 1L))
  for (g in seq_len(n_unit)) {
    v <- row_visit[rows_by_unit[[g]]]
    visit_of_row[g, seq_along(v)] <- match(v, unique(v))
  }
  list(
    row_visit = row_visit,
    visit_of_row = visit_of_row,
    n_visit = unit_visit_counts(row_unit, row_visit, observed, n_unit),
    dist_lo = as.numeric(data$dist_lo),
    dist_hi = as.numeric(data$dist_hi),
    # The bands of the observed visits. A unit without one, as on a
    # forecast frame, takes the bands of all its rows.
    strip_w = vapply(seq_len(n_unit), function(g) {
      rows <- rows_by_unit[[g]]
      if (!length(rows)) rows <- rows_of_unit[[g]]
      max(data$dist_hi[rows])
    }, numeric(1L))
  )
}


#' Each row's survey visit
#'
#' @param data A frame of closure-unit rows
#' @return The `visit` column, or 1 for every row of a frame without one
#' @noRd
frame_visits <- function(data) {
  if ("visit" %in% names(data)) data$visit else rep(1L, nrow(data))
}


#' The number of observed visits to each closure unit
#'
#' A visit counts once whatever number of rows it holds, as a
#' distance-sampling visit holds one row per band.
#'
#' @param unit Each row's unit number, `NA` for a dropped unit
#' @param visit Each row's visit
#' @param observed Logical per row, `TRUE` where the response is recorded
#' @param n_unit The number of units
#' @return Integer vector of length `n_unit`
#' @noRd
unit_visit_counts <- function(unit, visit, observed, n_unit) {
  keep <- observed & !is.na(unit)
  pairs <- unique(data.frame(unit = unit[keep], visit = visit[keep]))
  tabulate(pairs$unit, nbins = n_unit)
}


#' The visits of a distance-sampling frame, as groups of rows
#'
#' @param arrays A list carrying `row_unit` and `row_visit`, as
#'   `distsamp_unit_arrays()` gives them
#' @return A list in the form `refuse_unit_varying()` takes. `row_unit`
#'   gives each row's visit, numbered over the frame. `N_unit` counts
#'   the visits.
#' @noRd
distsamp_visit_groups <- function(arrays) {
  key <- paste(arrays$row_unit, arrays$row_visit)
  key[is.na(arrays$row_unit)] <- NA
  levs <- unique(key[!is.na(key)])
  list(row_unit = match(key, levs), N_unit = length(levs))
}


#' Refuse distance bands the likelihood cannot take
#'
#' Each edge is a finite distance, with `dist_lo` below `dist_hi`. The
#' bands of one visit cannot overlap. An individual is then counted in
#' one band at most. A visit is recorded whole or not at all. Its
#' counts are multinomial over its bands. A band left out would move
#' its individuals into the cell of those not detected.
#'
#' `validate_closure_unit_data()` and `distsamp_unit_arrays()` both
#' run it. The first covers `mvgam_data()`. The second covers every
#' frame a post-fit method builds arrays from.
#'
#' @param data The frame
#' @param unit Each row's unit number, `NA` for a dropped unit
#' @param observed Logical per row, `TRUE` where the response is recorded
#' @return `NULL`, invisibly, or an error
#' @noRd
refuse_bad_distance_bands <- function(data, unit, observed) {
  refuse_bad_band_edges(data)
  lo <- data$dist_lo
  hi <- data$dist_hi
  visits <- distsamp_visit_groups(
    list(row_unit = unit, row_visit = frame_visits(data))
  )
  for (rows in closure_unit_row_split(visits)) {
    ord <- rows[order(lo[rows])]
    overlap <- which(utils::head(hi[ord], -1L) > lo[ord][-1L])
    if (length(overlap)) {
      stop(insight::format_error(c(
        "Two distance bands of one visit overlap.",
        x = paste0("Rows ", ord[overlap[1L]], " and ",
                   ord[overlap[1L] + 1L], "."),
        i = paste0("Give each site its own 'time', or number the ",
                   "repeat surveys of a unit in a 'visit' column.")
      )), call. = FALSE)
    }
    if (length(unique(observed[rows])) > 1L) {
      stop(insight::format_error(c(
        "A visit records some distance bands and leaves others missing.",
        x = paste0("Row ", rows[!observed[rows]][1L], " lacks a count."),
        i = "Record 0 for a band where the visit saw zero individuals."
      )), call. = FALSE)
    }
  }
  invisible(NULL)
}


#' Refuse band edges that are not distances
#'
#' Each edge is a finite number, with `0 <= dist_lo < dist_hi`.
#'
#' @param data The frame, holding `dist_lo` and `dist_hi`
#' @return `NULL`, invisibly, or an error
#' @noRd
refuse_bad_band_edges <- function(data) {
  assert_closure_unit_columns(data, DISTSAMP_EDGES)
  lo <- data$dist_lo
  hi <- data$dist_hi
  bad <- if (!is.numeric(lo) || !is.numeric(hi)) {
    1L
  } else {
    which(!is.finite(lo) | !is.finite(hi) | lo < 0 | hi <= lo)
  }
  if (length(bad)) {
    stop(insight::format_error(c(
      "Each distance band needs 0 <= 'dist_lo' < 'dist_hi'.",
      x = paste0("Row ", bad[1L], ": dist_lo = ", lo[bad[1L]],
                 ", dist_hi = ", hi[bad[1L]], ".")
    )), call. = FALSE)
  }
  invisible(NULL)
}


#' Default priors on `distsamp()`'s `sigma` and `shape`
#'
#' `sigma` is a distance, in the units of the data. Its laws centre it
#' on half the widest strip `w`: `lognormal(log(w / 2), 1)` as a scalar,
#' `normal(log(w / 2), 1)` on its intercept. Most of the mass then lies
#' between `w / 14` and `3.6 w`. The largest `dist_hi` needs no unit
#' grouping. `get_prior()` and the fit then compute it alike.
#'
#' The hazard-rate `shape` takes `lognormal(log(2), 0.5)`, most of its
#' mass between 0.75 and 5.3. A shape near 1 makes the detection
#' function fall from the line itself. Above 5 it holds a near-flat
#' shoulder. The log centres are rounded to three decimals, which
#' brms prints as numbers.
#'
#' @param data The data the model is fitted to
#' @return A list of the `scalar` and `intercept` laws, named by
#'   parameter
#' @noRd
distsamp_prior_laws <- function(data) {
  # `get_prior()` reaches here without building the unit arrays, which
  # check the bands for a fit
  refuse_bad_band_edges(data)
  centre <- round(log(max(data$dist_hi) / 2), 3)
  list(
    sigma = c(scalar = paste0("lognormal(", centre, ", 1)"),
              intercept = paste0("normal(", centre, ", 1)")),
    shape = c(scalar = "lognormal(0.693, 0.5)",
              intercept = "normal(0.693, 0.5)")
  )
}


#' The survey design of a `distsamp()` family
#'
#' @param family A family object
#' @return The list of `transect`, `key` and `availability`, or `NULL`
#'   for any other family
#' @noRd
distsamp_design <- function(family) {
  if (is.null(family)) return(NULL)
  attr(family, "mvgam_distsamp", exact = TRUE)
}


#' Stan functions of a `distsamp()` density
#'
#' `distsamp_bin_prob()` writes the key's band probability from
#' `distsamp_key_table()`. The partial sum takes each unit's log cell
#' probabilities, `log(phi * pi)` for every band and visit.
#'
#' A unit surveyed once adds independent Poisson counts with means
#' `mu * phi * pi`. A unit surveyed several times adds the first term
#' of the sum over its abundance, at the largest visit total `K_min`.
#' That term holds the Poisson prior and one multinomial per visit.
#' `closure_count_tail()` adds the rest of the sum. Its records are the
#' visits. A visit contributes its total `n_t`. It also contributes
#' `q_t`, its probability of recording an individual anywhere in the
#' strip.
#'
#' Where `q_t` reaches 1 the visit records every individual present.
#' The abundance can then equal `n_t` alone. The term
#' `(K_min - n_t) * log1m(q_t)` is added only where `K_min > n_t`.
#' Otherwise it would be `0 * -inf`. Rounding can carry a sum of
#' probabilities just past 1, so `q_t` is capped at 1.
#'
#' A row's band indexes the distinct triples of edges and strip width,
#' `band_lo`, `band_hi` and `band_w`. Units of one design share them.
#' With `shared_bands`, no formula moves `sigma` or `shape` between
#' rows. The wrapper then computes `log(pi)` once per band, from the
#' first element of each. The partial sum indexes it. Otherwise
#' each slice computes `log(pi)` for its own rows, on its own thread.
#'
#' @param family A `distsamp()` family
#' @param shared_bands Logical. `TRUE` when `sigma` and `shape` take one
#'   value over the rows.
#' @return Character scalar of Stan function code
#' @noRd
distsamp_stan_funs <- function(family, shared_bands) {
  checkmate::assert_flag(shared_bands)
  design <- distsamp_design(family)
  spec <- distsamp_key_table()[[design$key]]
  det_dpars <- detection_dpars(family)
  args <- closure_unit_density_args(family)
  # The partial sum takes the density's arguments without `N_unit`, with
  # `mu` on the log scale. One list gives its signature and its call.
  ps_args <- args[names(args) != "N_unit"]
  names(ps_args)[names(ps_args) == "mu"] <- "log_mu"
  shape_arg <- if (spec$shape) ", real shape" else ""
  phi_term <- if (design$availability) " + log(phi[i])" else ""
  bin_call <- function(b, i) {
    paste0("distsamp_log_bin_prob(band_lo[", b, "], band_hi[", b,
           "], band_w[", b, "], sigma[", i, "]",
           if (spec$shape) paste0(", shape[", i, "]"), ", gl_x, gl_w)")
  }
  if (shared_bands) {
    # The slices index the band probabilities the wrapper computes
    ps_args <- c(
      ps_args[!names(ps_args) %in% c("sigma", "shape", "band_lo", "band_hi",
                                     "band_w", "gl_x", "gl_w")],
      log_pi_band = "vector"
    )
    log_pi <- "log_pi_band[band_of_row[i]]"
    hoist <- c(
      "    // sigma and shape take one value over the rows. Each band's",
      "    // log probability is computed once.",
      "    vector[rows(band_lo)] log_pi_band;",
      "    for (b in 1 : rows(band_lo)) {",
      paste0("      log_pi_band[b] = ", bin_call("b", "1"), ";"),
      "    }"
    )
  } else {
    log_pi <- bin_call("band_of_row[i]", "i")
    hoist <- character(0L)
  }
  log_erfc <- if (design$key == "halfnormal" && design$transect == "line") {
    c(
      "  // log(erfc(x)) for x >= 0. erfc() underflows past x = 26.5, where",
      "  // three terms of the asymptotic series hold it to 1e-10.",
      "  real distsamp_log_erfc(real x) {",
      "    if (x < 25) return log(erfc(x));",
      "    real r = inv_square(x);",
      "    return -square(x) - log(x) - 0.5 * log(pi())",
      "           + log1p(r * (-0.5 + r * (0.75 - 1.875 * r)));",
      "  }",
      ""
    )
  }
  hazard <- if (spec$shape) {
    c(
      "  // The pieces and scales of hazard_bin_prob() in R",
      "  real hazard_bin(real lo, real hi, real w, real sigma, real shape,",
      "                  vector gl_x, vector gl_w, int point) {",
      "    array[5] real edges = {lo,",
      "      fmin(fmax(sigma * exp(-3 / shape), lo), hi),",
      "      fmin(fmax(sigma, lo), hi),",
      "      fmin(fmax(sigma * exp(3 / shape), lo), hi), hi};",
      "    int n = rows(gl_x);",
      "    real log_sigma = log(sigma);",
      "    // The placement density is c * x^point: 1 / w on a line and",
      "    // 2 x / w^2 around a point",
      "    real c = point ? 2 / square(w) : 1 / w;",
      "    real total = 0;",
      "    for (j in 1 : 4) {",
      "      // A cut clamped outside the band leaves a piece of zero width",
      "      if (edges[j + 1] > edges[j]) {",
      "        int on_log = j > 1;",
      "        real a = on_log ? log(edges[j]) : edges[j];",
      "        real z = on_log ? log(edges[j + 1]) : edges[j + 1];",
      "        real half = (z - a) / 2;",
      "        vector[n] u = (a + z) / 2 + half * gl_x;",
      "        // A vector ternary fails in C++ when its branches mix data",
      "        // and parameters. The log piece holds log(x) already.",
      "        vector[n] log_x = u;",
      "        if (!on_log) log_x = log(u);",
      "        // g(x) = 1 - exp(-(x / sigma)^-shape), on the log scale",
      "        vector[n] h = -expm1(-exp(-shape * (log_x - log_sigma)));",
      "        // The density's power of x, plus one for dx = x du",
      "        int k = point + on_log;",
      "        if (k > 0) h = h .* exp(k * log_x);",
      "        total += half * dot_product(gl_w, h);",
      "      }",
      "    }",
      "    return c * total;",
      "  }",
      ""
    )
  }
  paste(c(
    closure_count_tail_stan(),
    "",
    hazard,
    log_erfc,
    paste0("  real distsamp_log_bin_prob(real lo, real hi, real w, real sigma",
           shape_arg, ", vector gl_x, vector gl_w) {"),
    paste0("    return ", spec$stan[[design$transect]], ";"),
    "  }",
    "",
    partial_sum_header(
      "distsamp", if (shared_bands) "log_mu and log_pi_band" else "log_mu"
    ),
    stan_density_header(
      "partial_sum_distsamp", "lpmf",
      c(g_slice = "array[] int", start = "int", end = "int", ps_args)
    ),
    "    real lp = 0;",
    "    for (g in start : end) {",
    "      int R = n_rep[g];",
    "      int n_v = n_visit[g];",
    "      array[R] int idx = visit_idx[g, 1 : R];",
    "      array[R] int counts = y[idx];",
    "      real log_lam = log_mu[idx[1]];",
    "      // The log cell probability of each band and visit",
    "      vector[R] log_cell;",
    "      for (r in 1 : R) {",
    "        int i = idx[r];",
    paste0("        log_cell[r] = ", log_pi, phi_term, ";"),
    "      }",
    "      if (n_v == 1) {",
    "        // Poisson thinning: the counts are independent",
    "        lp += poisson_log_lpmf(counts | log_lam + log_cell);",
    "      } else {",
    "        array[n_v] int n_t = rep_array(0, n_v);",
    "        vector[n_v] q_t = rep_vector(0, n_v);",
    "        real cells = 0;",
    "        for (r in 1 : R) {",
    "          int t = visit_of_row[g, r];",
    "          n_t[t] += counts[r];",
    "          q_t[t] += exp(log_cell[r]);",
    "          // A zero count skips the product, which is 0 * -inf in a",
    "          // band whose probability underflows to 0",
    "          if (counts[r] > 0) {",
    "            cells += counts[r] * log_cell[r] - lgamma(counts[r] + 1);",
    "          }",
    "        }",
    "        int K_min = Y_max[g];",
    "        vector[n_v] log1m_q;",
    "        // The first term of the sum over the abundance, at K_min",
    "        lp += poisson_log_lpmf(K_min | log_lam) + cells;",
    "        for (t in 1 : n_v) {",
    "          log1m_q[t] = log1m(fmin(q_t[t], 1));",
    "          lp += lgamma(K_min + 1) - lgamma(K_min - n_t[t] + 1);",
    "          if (K_min > n_t[t]) {",
    "            lp += (K_min - n_t[t]) * log1m_q[t];",
    "          }",
    "        }",
    "        lp += closure_count_tail(log_lam + sum(log1m_q), K_min,",
    "                                 K_max[g], n_t, log_n_lookup);",
    "      }",
    "    }",
    "    return lp;",
    "  }",
    "",
    stan_density_header("distsamp", "lpmf", args),
    "    vector[num_elements(mu)] log_mu = log(mu);",
    hoist,
    closure_unit_reduce_sum_lines(
      "partial_sum_distsamp_lpmf",
      paste0("      ", paste(names(ps_args), collapse = ", "))
    ),
    "  }",
    broadcast_overloads("distsamp", "lpmf", args, det_dpars)
  ), collapse = "\n")
}


#' Stan code and data of a `distsamp()` fit
#'
#' @inheritParams distsamp_stan_funs
#' @param arrays The list `build_closure_unit_arrays()` returns
#' @return A `brmsstanvars` object
#' @noRd
make_distsamp_stanvars <- function(arrays, family, shared_bands) {
  nodes <- gauss_legendre()
  # brms keeps the rows with a response, in frame order
  kept <- sort(arrays$visit_row[!is.na(arrays$visit_row)])
  bands <- distsamp_bands(arrays, kept)
  band <- paste0("vector<lower=0>[", length(bands$first), "]")
  combine_stanvars(
    make_closure_unit_arrays_stanvars(
      arrays,
      family_funs_name = "distsamp_funs",
      family_funs = distsamp_stan_funs(family, shared_bands),
      log_n_lookup = TRUE
    ),
    data_stanvar(as.integer(arrays$n_visit), "n_visit",
                 "array[N_unit] int<lower=1>"),
    data_stanvar(arrays$visit_of_row, "visit_of_row",
                 paste0("array[N_unit, ", arrays$max_rep,
                        "] int<lower=1>")),
    data_stanvar(bands$of_row, "band_of_row", "array[N] int<lower=1>"),
    data_stanvar(arrays$dist_lo[kept][bands$first], "band_lo", band),
    data_stanvar(arrays$dist_hi[kept][bands$first], "band_hi", band),
    data_stanvar(arrays$strip_w[arrays$row_unit[kept]][bands$first],
                 "band_w", band),
    data_stanvar(nodes$x, "gl_x", paste0("vector[", length(nodes$x), "]")),
    data_stanvar(nodes$w, "gl_w", paste0("vector[", length(nodes$w), "]"))
  )
}


#' Each row's cell probability under a `distsamp()` fit
#'
#' The probability that an individual present in the unit is available
#' on the row's visit and detected in the row's band, `phi * pi`. `pi`
#' takes the row's band and its unit's strip width. Where `sigma` and
#' `shape` hold one value per draw over the rows, `pi` is computed once
#' per distinct band, as the Stan program computes it.
#'
#' @param family The `distsamp()` family
#' @param detection The list `closure_unit_detection_pars()` returns
#' @param arrays The list `build_closure_unit_arrays()` returns
#' @return `[S x N_row]` matrix
#' @noRd
distsamp_cell_probs <- function(family, detection, arrays) {
  sigma <- detection$sigma
  shape <- detection$shape
  S <- nrow(sigma)
  constant <- function(m) is.null(m) || all(m == m[, 1L])
  bands <- distsamp_bands(arrays, seq_len(ncol(sigma)))
  shared <- constant(sigma) && constant(shape)
  cols <- if (shared) bands$first else seq_len(ncol(sigma))
  by_draw <- function(x) matrix(x[cols], S, length(cols), byrow = TRUE)
  pi <- distsamp_bin_prob(
    by_draw(arrays$dist_lo), by_draw(arrays$dist_hi),
    by_draw(arrays$strip_w[arrays$row_unit]), sigma[, cols, drop = FALSE],
    shape[, cols, drop = FALSE], distsamp_design(family)
  )
  if (shared) pi <- pi[, bands$of_row, drop = FALSE]
  if (is.null(detection$phi)) pi else detection$phi * pi
}


#' The distinct bands of a distance-sampling frame
#'
#' A band is a triple of edges and strip width. Units surveyed with one
#' design share their bands.
#'
#' @param arrays The list `build_closure_unit_arrays()` returns
#' @param rows The frame rows to index
#' @return A list. `first` holds the position in `rows` of each band's
#'   first row. `of_row` gives each row's band.
#' @noRd
distsamp_bands <- function(arrays, rows) {
  key <- paste(arrays$dist_lo[rows], arrays$dist_hi[rows],
               arrays$strip_w[arrays$row_unit[rows]])
  first <- which(!duplicated(key))
  list(first = first, of_row = match(key, key[first]))
}


#' The log likelihood of a distance-sampling unit's visits given `M`
#'
#' The form `closure_unit_visit_loglik()` takes. Visit `t` records
#' `n_t` individuals of the `M` present, multinomially over its bands
#' with cells `c_b` and the cell `1 - Q_t` of those not recorded, where
#' `Q_t` sums the visit's cells:
#' \deqn{\log M! - \log (M - n_t)! + \sum_b (y_b \log c_b - \log y_b!)
#'   + (M - n_t) \log(1 - Q_t).}
#' The last term is dropped where `M = n_t`, which keeps a visit with
#' `Q_t = 1` finite. The Stan density adds the same terms.
#'
#' @inheritParams closure_unit_visit_loglik
#' @return As `closure_unit_visit_loglik()`
#' @noRd
distsamp_visit_loglik <- function(family, y, detection, arrays) {
  cells <- distsamp_cell_probs(family, detection, arrays)
  function(rows) {
    visit <- arrays$row_visit[rows]
    y_g <- y[rows]
    cells_g <- cells[, rows, drop = FALSE]
    seen <- y_g > 0L
    fixed <- drop(log(cells_g[, seen, drop = FALSE]) %*% y_g[seen]) -
      sum(lgamma(y_g + 1))
    # One column per visit, in the order `rowsum()` sorts the visits
    n_t <- as.vector(rowsum(y_g, visit))
    log_missed <- log1p(-pmin(t(rowsum(t(cells_g), visit)), 1))
    function(n) {
      left <- n - n_t
      some <- left > 0L
      fixed + sum(lgamma(n + 1) - lgamma(left + 1)) +
        drop(log_missed[, some, drop = FALSE] %*% left[some])
    }
  }
}


#' Each visit's probability of recording an individual in the strip
#'
#' `Q_t = phi_t * P_t`, the sum of the visit's cells, repeated on each
#' of its band rows. `predict(type = "detection")` returns it.
#'
#' @inheritParams distsamp_cell_probs
#' @return `[S x N_row]` matrix
#' @noRd
distsamp_visit_detection <- function(family, detection, arrays) {
  visit <- distsamp_visit_groups(arrays)$row_unit
  per_visit <- t(rowsum(t(distsamp_cell_probs(family, detection, arrays)),
                        visit))
  unname(per_visit[, visit, drop = FALSE])
}


#' Draws of a distance-sampling frame's band counts
#'
#' Each draw takes a unit's abundance `M ~ Poisson(lambda)`. Each visit
#' then spreads the `M` individuals over its bands and the cell of those
#' not recorded, multinomially. The draw runs one band at a time, as a
#' binomial of those not yet placed. The random draws run in one order:
#' a unit's abundance, then its visits, then their bands in frame order.
#'
#' @param comp What `extract_closure_unit_components()` returns
#' @param family The `distsamp()` family
#' @return `[S x N_row]` integer matrix
#' @noRd
distsamp_predict_draws <- function(comp, family) {
  n <- comp$ndraws
  cells <- distsamp_cell_probs(family, comp$detection, comp$arrays)
  visit_rows <- split(seq_len(comp$n_visit),
                      distsamp_visit_groups(comp$arrays)$row_unit)
  unit_of_visit <- comp$arrays$row_unit[vapply(visit_rows, `[`, 1L, 1L)]
  visits_by_unit <- split(visit_rows, factor(unit_of_visit,
                                             seq_len(comp$arrays$N_unit)))
  out <- matrix(0L, nrow = n, ncol = comp$n_visit)
  for (g in seq_len(comp$arrays$N_unit)) {
    M <- stats::rpois(n, comp$state[, g])
    for (rows in visits_by_unit[[g]]) {
      unplaced <- M
      mass_left <- rep(1, n)
      for (j in rows) {
        share <- ifelse(mass_left > 0, pmin(cells[, j] / mass_left, 1), 0)
        out[, j] <- stats::rbinom(n, unplaced, share)
        unplaced <- unplaced - out[, j]
        mass_left <- mass_left - cells[, j]
      }
    }
  }
  out
}


#' Posterior detection function of a distance-sampling fit
#'
#' The detection function \eqn{g(x)} of a [distsamp()] fit gives the
#' probability of detecting an individual at distance \eqn{x} from the
#' line or point. `detection_function()` returns its posterior median
#' and interval over a grid of distances.
#'
#' Without `newdata` the function averages \eqn{g(x)} over the fitted
#' visits in each draw. A `sigma` or `shape` formula gives each visit
#' its own curve. The average is then the detection function of the
#' surveys as a whole. `plot()` adds the observed counts as a
#' histogram: the bar of a band is its count divided by the proportion of
#' the strip it covers, scaled to the average detection probability. Bars that
#' follow the curve support the key (Buckland et al. 2001).
#'
#' With `newdata` each row gives one curve, from the covariates of
#' `sigma` and `shape` in that row.
#'
#' @param object A fitted `mvgam` with a [distsamp()] family
#' @param newdata Optional `data.frame` holding the covariates of the
#'   `sigma` and `shape` formulas, one curve per row. `NULL` (the
#'   default) averages over the fitted visits.
#' @param distance Optional numeric distances at which to evaluate the
#'   curve. Defaults to 101 points from 0 to the widest strip.
#' @param probs Interval probabilities. Defaults to `c(0.025, 0.975)`.
#' @inheritParams latent_N_saturation
#'
#' @return A `data.frame` of class `mvgam_detection_function` with one
#'   row per curve and distance: `curve`, `distance`, the posterior
#'   median `Q50` and the interval bounds, as `Q2.5` and `Q97.5` for the
#'   default `probs`. With `newdata`, `curve` labels each row by its
#'   `sigma` and `shape` covariates. Without `newdata`, the attribute
#'   `bands` holds the histogram that `plot()` draws.
#'
#' @references
#' Buckland, S. T., Anderson, D. R., Burnham, K. P., Laake, J. L.,
#'   Borchers, D. L. and Thomas, L. (2001). *Introduction to Distance
#'   Sampling*. Oxford University Press.
#'
#' @examples
#' \dontrun{
#' simdat <- sim_closure_unit_data(family = distsamp(), n_sites = 60L,
#'                                 n_visits = 1L, seed = 3L)
#' mod <- mvgam(bf(y ~ env, sigma ~ tod_c), data = simdat$data_train,
#'              family = distsamp(), chains = 2, silent = 2)
#' # The detection function averaged over the surveys, with the counts
#' plot(detection_function(mod))
#'
#' # Early and late in the day
#' plot(detection_function(mod, newdata = data.frame(tod_c = c(-4, 4))))
#' }
#'
#' @seealso [distsamp()]. The
#'   `r mvgam_article("distance", "distance sampling article")` checks
#'   a fitted detection function against band counts.
#' @author Nicholas J Clark
#' @export
detection_function <- function(object, newdata = NULL, distance = NULL,
                               probs = c(0.025, 0.975), ndraws = NULL,
                               draw_ids = NULL) {
  checkmate::assert_class(object, "mvgam")
  design <- distsamp_design(object$family)
  if (is.null(design)) {
    stop(insight::format_error(c(
      "detection_function() requires a distsamp() fit.",
      x = paste0("The fit's family is '",
                 resolve_family_name(object$family), "'.")
    )), call. = FALSE)
  }
  checkmate::assert_data_frame(newdata, min.rows = 1L, null.ok = TRUE)
  checkmate::assert_numeric(distance, lower = 0, finite = TRUE,
                            any.missing = FALSE, min.len = 1L,
                            null.ok = TRUE)
  checkmate::assert_numeric(probs, lower = 0, upper = 1, len = 2L,
                            any.missing = FALSE, unique = TRUE)
  validate_draw_selectors(ndraws, draw_ids)
  draw_ids <- resolve_draw_ids(object, ndraws, draw_ids)
  fitted_frame <- prediction_frame(object)
  distance <- distance %||%
    seq(0, max(fitted_frame$dist_hi), length.out = 101L)
  frame <- if (is.null(newdata)) {
    fitted_frame
  } else {
    detection_curve_frame(object, newdata, fitted_frame)
  }
  S <- length(draw_ids %||% seq_len(posterior::ndraws(object)))
  pars <- closure_unit_detection_pars(object, frame, draw_ids,
                                      nrow(frame), S)
  pars$phi <- NULL

  # Each curve averages columns of the parameter draws: one band row of
  # each fitted visit, or one row of `newdata`.
  arrays <- NULL
  if (is.null(newdata)) {
    arrays <- closure_unit_arrays_for(object)
    visit <- distsamp_visit_groups(arrays)$row_unit
    cols <- list(which(!duplicated(visit) & !is.na(visit)))
    labels <- "fitted visits"
  } else {
    cols <- as.list(seq_len(nrow(newdata)))
    labels <- detection_curve_labels(newdata, detection_covariates(object))
  }
  g <- distsamp_key_table()[[design$key]]$g
  summaries <- lapply(cols, function(j) {
    sigma <- pars$sigma[, j, drop = FALSE]
    shape <- pars$shape[, j, drop = FALSE]
    draws <- vapply(distance, function(x) {
      rowMeans(g(x, sigma, shape))
    }, numeric(S))
    median_interval_cols(matrix(draws, nrow = S), probs, "")
  })
  curve <- rep(seq_along(cols), each = length(distance))
  out <- data.frame(curve = factor(labels[curve], levels = labels))
  if (!is.null(newdata)) {
    out <- cbind(out, newdata[curve, , drop = FALSE])
  }
  out$distance <- distance
  out <- cbind(out, do.call(rbind, summaries))
  rownames(out) <- NULL
  if (is.null(newdata)) {
    y <- fitted_frame[[response_column(object)]]
    attr(out, "bands") <- distsamp_band_histogram(object$family, y, pars,
                                                  arrays)
  }
  class(out) <- c("mvgam_detection_function", "data.frame")
  out
}


#' The covariates of a distance-sampling fit's detection function
#'
#' @param object The `distsamp()` fit
#' @return Character names of the columns the `sigma` and `shape`
#'   formulas use, empty when neither has a formula
#' @noRd
detection_covariates <- function(object) {
  dpar_covariates(object, c("sigma", "shape"))
}


#' The rows of `newdata` completed with the fit's other columns
#'
#' A curve takes its `sigma` and `shape` from the detection covariates
#' of its row, which `newdata` must hold. Every other column of the
#' fitted frame takes the value of its first row. The model's checks of
#' its columns then pass. Those columns leave `sigma` and `shape`
#' unchanged.
#'
#' @param object The `distsamp()` fit
#' @param newdata The rows, one curve each
#' @param fitted_frame The frame the model was fitted to
#' @return `newdata` with the fitted frame's other columns added
#' @noRd
detection_curve_frame <- function(object, newdata, fitted_frame) {
  checkmate::assert_names(names(newdata),
                          must.include = detection_covariates(object),
                          .var.name = "newdata")
  other <- setdiff(names(fitted_frame), names(newdata))
  newdata[other] <- fitted_frame[rep(1L, nrow(newdata)), other,
                                 drop = FALSE]
  newdata
}


#' A label for each row of `newdata` from its detection covariates
#'
#' @param newdata The rows, one curve each
#' @param vars The detection covariates
#' @return Unique character labels, the row numbers when the detection
#'   function takes no covariate
#' @noRd
detection_curve_labels <- function(newdata, vars) {
  if (!length(vars)) return(as.character(seq_len(nrow(newdata))))
  make.unique(do.call(paste, c(lapply(vars, function(v) {
    paste(v, "=", format(newdata[[v]], digits = 3L, trim = TRUE))
  }), sep = ", ")))
}


#' The observed band counts on the scale of the detection function
#'
#' A band's expected count is the abundance times `phi` times its
#' probability `pi = int g(x) f(x) dx`. The average of `g` over the band,
#' weighted by the placement density `f`, is `pi / F` with
#' `F = int f(x) dx` over the band. The bar of a band is its count over
#' its summed `F`. One constant scales every bar: the summed posterior
#' mean `pi` of the observed rows over their summed counts. Abundance
#' and availability cancel in it.
#'
#' @param family The fit's `distsamp()` family
#' @param y The fitted frame's response
#' @param pars The fit's detection parameters over the fitted frame,
#'   without `phi`
#' @param arrays The fitted frame's closure-unit arrays
#' @return A `data.frame` with one row per distinct band: `dist_lo`,
#'   `dist_hi` and `height`
#' @noRd
distsamp_band_histogram <- function(family, y, pars, arrays) {
  seen <- which(!is.na(y) & !is.na(arrays$row_unit))
  pi <- colMeans(distsamp_cell_probs(family, pars, arrays))[seen]
  lo <- arrays$dist_lo[seen]
  hi <- arrays$dist_hi[seen]
  w <- arrays$strip_w[arrays$row_unit[seen]]
  share <- if (distsamp_design(family)$transect == "line") {
    (hi - lo) / w
  } else {
    (hi^2 - lo^2) / w^2
  }
  band <- paste(lo, hi)
  bands <- data.frame(dist_lo = lo, dist_hi = hi)[!duplicated(band), ]
  key <- paste(bands$dist_lo, bands$dist_hi)
  count <- rowsum(y[seen], band)[key, 1L]
  bands$height <- count / rowsum(share, band)[key, 1L] *
    sum(pi) / sum(y[seen])
  bands <- bands[order(bands$dist_lo), , drop = FALSE]
  rownames(bands) <- NULL
  bands
}


#' @param x An `mvgam_detection_function` object
#' @param ... Unused
#' @rdname detection_function
#' @method plot mvgam_detection_function
#' @export
plot.mvgam_detection_function <- function(x, ...) {
  checkmate::assert_class(x, "mvgam_detection_function")
  rlang::check_dots_empty()
  set_color_scheme_local()
  lims <- setdiff(grep("^Q", names(x), value = TRUE), "Q50")
  p <- ggplot2::ggplot(x, ggplot2::aes(x = .data$distance))
  bands <- attr(x, "bands")
  if (!is.null(bands)) {
    p <- p + ggplot2::geom_rect(
      data = bands,
      ggplot2::aes(xmin = .data$dist_lo, xmax = .data$dist_hi,
                   ymin = 0, ymax = .data$height),
      inherit.aes = FALSE, fill = mvgam_neutral("paper"),
      colour = mvgam_neutral("border")
    )
  }
  p <- p + mvgam_quantile_ribbons(list(lims), "Q50")
  if (nlevels(x$curve) > 1L) {
    p <- p + mvgam_facet_series(scales = "fixed", var = "curve")
  }
  p +
    ggplot2::labs(x = "Distance", y = "Detection probability") +
    mvgam_theme()
}
