# Helpers shared by test-closure-unit-families.R and test-extra-closure-unit-families.R.

# ------------------------------------------------------------
# diri(): family registration, attribute tagging,
# closure-unit grouping, and Stan emission round-trip
# ------------------------------------------------------------

make_dirichlet_long_data <- function(n_sites = 6L, n_species = 4L,
                                     seed = 11L) {
  set.seed(seed)
  species_levels <- paste0("y", seq_len(n_species))
  alpha <- exp(matrix(rnorm(n_sites * n_species, sd = 0.3),
                      n_sites, n_species))
  Y <- t(apply(alpha, 1L, function(a) {
    d <- rgamma(n_species, shape = a, rate = 1)
    d / sum(d)
  }))
  Y <- pmax(Y, 1e-4); Y <- Y / rowSums(Y)
  data.frame(
    series = factor(rep(species_levels, times = n_sites),
                    levels = species_levels),
    time   = rep(seq_len(n_sites), each = n_species),
    y      = as.vector(t(Y)),
    env    = rep(rnorm(n_sites), each = n_species)
  )
}

# ------------------------------------------------------------
# multi(): family registration + Stan emission for multinomial
# ------------------------------------------------------------

make_multi_long_data <- function(n_sites = 6L, n_species = 4L,
                                  seed = 21L) {
  set.seed(seed)
  species_levels <- paste0("y", seq_len(n_species))
  rows <- list()
  for (s in seq_len(n_sites)) {
    p <- exp(rnorm(n_species, sd = 0.4))
    p <- p / sum(p)
    N_s <- sample(30:80, 1L)
    y_s <- as.vector(rmultinom(1L, N_s, p))
    env_s <- rnorm(1L)
    for (k in seq_len(n_species)) {
      rows[[length(rows) + 1L]] <- data.frame(
        series = factor(species_levels[k], levels = species_levels),
        time   = s,
        y      = y_s[k],
        env    = env_s
      )
    }
  }
  do.call(rbind, rows)
}

# ------------------------------------------------------------
# categ(): family registration + Stan emission for categorical
# ------------------------------------------------------------

make_categ_long_data <- function(n_sites = 8L, n_categories = 4L,
                                  seed = 31L) {
  set.seed(seed)
  species_levels <- paste0("c", seq_len(n_categories))
  rows <- list()
  for (s in seq_len(n_sites)) {
    p <- exp(rnorm(n_categories, sd = 0.5))
    p <- p / sum(p)
    cat_obs <- sample.int(n_categories, 1L, prob = p)
    env_s <- rnorm(1L)
    for (k in seq_len(n_categories)) {
      rows[[length(rows) + 1L]] <- data.frame(
        series = factor(species_levels[k], levels = species_levels),
        time   = s,
        y      = as.integer(k == cat_obs),
        env    = env_s
      )
    }
  }
  do.call(rbind, rows)
}

# ------------------------------------------------------------
# mvn(): family registration + Stan emission for the
# multivariate normal closure-unit family.
# ------------------------------------------------------------

make_mvn_long_data <- function(n_sites = 6L, n_species = 4L,
                                seed = 41L) {
  set.seed(seed)
  species_levels <- paste0("y", seq_len(n_species))
  rows <- list()
  for (s in seq_len(n_sites)) {
    env_s <- rnorm(1L)
    eps <- rnorm(n_species)
    for (k in seq_len(n_species)) {
      rows[[length(rows) + 1L]] <- data.frame(
        series = factor(species_levels[k], levels = species_levels),
        time   = s,
        y      = eps[k] + 0.4 * env_s,
        env    = env_s
      )
    }
  }
  do.call(rbind, rows)
}

# The five multi-response families, the frame each is fitted to, and
# what separates them: the response type, whether the likelihood is
# shift-invariant (a simplex) and the Stan data each family declares.
multi_response_cases <- function() {
  unit_vars <- c("N_unit", "n_rep", "visit_idx")
  list(
    diri = list(fam = diri(), type = "real", simplex = TRUE,
                dpars = c("mu", "phi"), vars = unit_vars,
                data = make_dirichlet_long_data(5L, 4L)),
    multi = list(fam = multi(), type = "int", simplex = TRUE,
                 dpars = "mu", vars = unit_vars,
                 data = make_multi_long_data(5L, 4L)),
    categ = list(fam = categ(), type = "int", simplex = TRUE,
                 dpars = "mu", vars = unit_vars,
                 data = make_categ_long_data(5L, 4L)),
    # A normal or Student-t likelihood moves with a shift of mu, which
    # rules out the simplex identification. Both families index their
    # scale by the component of each row.
    mvn = list(fam = mvn(), type = "real", simplex = FALSE,
               dpars = "mu", vars = c(unit_vars, "visit_component", "Psi"),
               data = make_mvn_long_data(5L, 4L)),
    mvt = list(fam = mvt(), type = "real", simplex = FALSE,
               dpars = "mu",
               vars = c(unit_vars, "visit_component", "Psi", "nu"),
               data = make_mvn_long_data(5L, 4L))
  )
}

# ------------------------------------------------------------
# build_closure_unit_arrays()
# ------------------------------------------------------------

# Helper used across tests in this file.
make_nmix_data <- function(n_unit = 4, n_visit = 3, seed = 1) {
  set.seed(seed)
  n_total <- n_unit * n_visit
  data.frame(
    series = factor(rep(seq_len(n_unit), each = n_visit)),
    time   = rep(1L, n_total),
    visit  = rep(seq_len(n_visit), n_unit),
    y      = pmin(rpois(n_total, 5), 20L),
    cap    = rep(20L, n_total),
    elev   = rep(rnorm(n_unit), each = n_visit),
    tod    = stats::runif(n_total)
  )
}

# Distance-sampling bands: one row per band and visit of each unit.
# `elev` is constant within a unit and `wind` within a visit.
make_distsamp_data <- function(n_unit = 4, n_visit = 3,
                               breaks = c(0, 25, 50, 100), seed = 1) {
  set.seed(seed)
  n_band <- length(breaks) - 1L
  d <- expand.grid(band = seq_len(n_band), visit = seq_len(n_visit),
                   series = factor(seq_len(n_unit)))
  d$time <- 1L
  d$dist_lo <- breaks[d$band]
  d$dist_hi <- breaks[d$band + 1L]
  d$y <- rpois(nrow(d), 3)
  d$elev <- rnorm(n_unit)[d$series]
  d$wind <- stats::ave(rnorm(nrow(d)), d$series, d$visit,
                       FUN = function(x) x[1L])
  d$band <- NULL
  d
}

# ------------------------------------------------------------
# Stan emission contract tests via brms make_stancode round-trip
# ------------------------------------------------------------
#
# These tests exercise the data-prep hook in
# `generate_stan_components_mvgam_formula()` to confirm that
# closure-unit arrays land in standata and the nmix lpdf
# function block lands in stancode with the expected signature.

# The detection families: the data each is fitted to, the Stan name of
# its likelihood, its likelihood call and the data it declares. A
# binary response bounds Y_max at one. The Poisson-binomial,
# Poisson-Poisson and distance bodies take log(k) from a lookup table.
# A distance unit holds a row per band and visit, 9 in all.
detection_cases <- list(
  occ = list(
    family = occ, binary = TRUE, name = "occ", k_max = FALSE,
    log_n_lookup = FALSE,
    call = "occ_lpmf(Y | mu, p, N_unit, n_rep, Y_max, visit_idx)"
  ),
  nmix = list(
    family = nmix, binary = FALSE, name = "nmix", k_max = TRUE,
    log_n_lookup = TRUE,
    call = paste0("nmix_lpmf(Y | mu, p, N_unit, n_rep, K_max, Y_max, ",
                  "visit_idx, log_n_lookup)")
  ),
  royle_nichols = list(
    family = function() nmix("royle_nichols"), binary = TRUE,
    name = "nmix_royle_nichols", k_max = TRUE, log_n_lookup = FALSE,
    call = paste0("nmix_royle_nichols_lpmf(Y | mu, p, N_unit, n_rep, ",
                  "K_max, Y_max, visit_idx)")
  ),
  poisson_poisson = list(
    family = function() nmix("poisson_poisson"), binary = FALSE,
    name = "nmix_poisson_poisson", k_max = TRUE, log_n_lookup = TRUE,
    call = paste0("nmix_poisson_poisson_lpmf(Y | mu, p, N_unit, n_rep, ",
                  "K_max, Y_max, visit_idx, log_n_lookup, k_start_ppm)")
  ),
  distsamp = list(
    family = distsamp, binary = FALSE, name = "distsamp", k_max = TRUE,
    log_n_lookup = TRUE, max_rep = 9L,
    call = paste0("distsamp_lpmf(Y | mu, sigma, N_unit, n_rep, visit_idx, ",
                  "K_max, Y_max, log_n_lookup, n_visit, visit_of_row, ",
                  "band_of_row, band_lo, band_hi, band_w, gl_x, gl_w)")
  ),
  # Every optional parameter: availability `phi` and the hazard `shape`
  distsamp_full = list(
    family = function() distsamp("point", "hazard", availability = TRUE),
    binary = FALSE, name = "distsamp", k_max = TRUE, log_n_lookup = TRUE,
    max_rep = 9L,
    call = paste0("distsamp_lpmf(Y | mu, sigma, phi, shape, N_unit, n_rep, ",
                  "visit_idx, K_max, Y_max, log_n_lookup, n_visit, ",
                  "visit_of_row, band_of_row, band_lo, band_hi, band_w, ",
                  "gl_x, gl_w)")
  )
)

# The first request for a family generates its program and the cache
# returns it to every later test in the file
detection_stancode_cache <- new.env(parent = emptyenv())
detection_stancode <- function(key) {
  if (is.null(detection_stancode_cache[[key]])) {
    case <- detection_cases[[key]]
    d <- if (identical(case$name, "distsamp")) {
      make_distsamp_data(n_unit = 4, n_visit = 3)
    } else {
      make_nmix_data(n_unit = 4, n_visit = 3)
    }
    if (case$binary) d$y <- as.integer(d$y > 0L)
    detection_stancode_cache[[key]] <- as.character(stancode(
      mvgam_formula(y ~ elev), data = d, family = case$family(),
      validate = FALSE
    ))
  }
  detection_stancode_cache[[key]]
}
