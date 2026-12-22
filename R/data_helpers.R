# Data shape helpers for users arriving from other multi-species
# packages. mvgam's closure-unit and JSDM pipelines all consume a
# long-format `data.frame` keyed by `(series, time, ...)`. Other
# packages ship multi-dimensional arrays:
#
#   unmarked / ubms (single-season):
#     y = matrix[J sites, K max visits]                (Occu / PCount)
#     y = list of matrix[J, K], one per species         (OccuMulti)
#     siteCovs = data.frame[J, p]
#     obsCovs  = list of matrix[J, K] (one per visit-varying covariate)
#                OR data.frame[J * K, p] long-format
#
#   unmarked (multi-season, colext / unmarkedMultFrame):
#     y = matrix[J, T*K] (year-major blocks of K visits)
#     yearlySiteCovs = data.frame[J*T, p] or list of matrix[J, T]
#
#   spOccupancy (single-season multi-species):
#     y        = array[N species, J sites, K max visits]
#     occ.covs = data.frame[J, p_occ]
#     det.covs = list of matrix[J, K]
#
#   spOccupancy (multi-season multi-species, tMsPGOcc):
#     y        = array[N, J, T, K]
#     occ.covs = named list of [J] or [J, T] entries
#     det.covs = named list of [J], [J, T], or [J, T, K] entries
#
#   flocker:
#     "single":    obs = [J, K]                 unit_covs df[J]
#     "multi":     obs = [J, K, T_seasons]      unit_covs list of K df[J]
#     "augmented": obs = [L, K, N_species]      unit_covs df[L]
#
#   unmarked / spAbundance (distance sampling):
#     y = matrix[J sites, B bands]                      (distsamp / DS)
#     y = array[N species, J sites, B bands]            (msDS)
#
#   Hmsc (multi-species single-visit JSDM):
#     Y       = matrix[J sites, N species]
#     XData   = data.frame[J, p]
#     TrData  = data.frame[N, q]   (per-species traits)
#     phyloTree = phylo object
#
# These helpers pivot all these layouts into the long-format
# `data.frame` mvgam expects, broadcasting site / season / species
# covariates across the (species, site, season, visit) grid.

#' Convert a detection array to the long format of mvgam
#'
#' @description
#' Occupancy and N-mixture packages such as \pkg{unmarked},
#' \pkg{ubms}, \pkg{flocker} and \pkg{spOccupancy} store detection
#' histories as matrices or arrays, with one dimension for sites and
#' one for visits. [mvgam()] and [jsdgam()] with [occ()], [nmix()] or
#' [distsamp()]
#' take a long data frame instead, with one row per species, site,
#' season and visit. This function converts the one to the other and
#' copies the covariates onto the matching rows. With `dist_breaks`,
#' counts by distance band convert to the layout of [distsamp()].
#'
#' Data from one season give `time = site`. Each site is then one
#' closure unit. Data from several seasons take one of two layouts,
#' chosen by `multi_season`:
#' \itemize{
#'   \item `"fused"` (the default) gives each site in each season its
#'     own closure unit, with `time = (site - 1) * T + season` for
#'     \eqn{T} seasons. Use it when the seasons are independent given
#'     the covariates.
#'   \item `"hierarchical"` keeps `time = season`. Fit it with
#'     `occ(multi_season = TRUE)` or `nmix(multi_season = TRUE)`. Name
#'     `site` in the observation formula, as in
#'     `s(site, bs = "re")`. The latent trend then runs over seasons.
#'     The model has no explicit colonisation or extinction rates.
#' }
#'
#' @param y One of four layouts:
#'   \itemize{
#'     \item **Single-species, single-season**: a `[J_sites,
#'       K_max_visits]` matrix of detections (0 / 1 for `occ()`,
#'       non-negative counts for `nmix()`). The
#'       `unmarked::unmarkedFrameOccu` / `unmarkedFramePCount` `y`
#'       slot and the `flocker::flock` `obs` argument with
#'       `type = "single"`.
#'     \item **Multi-species, single-season (array)**: a
#'       `[N_species, J_sites, K_max_visits]` array. The
#'       `spOccupancy::lfMsPGOcc` / `msPGOcc` `y` slot.
#'     \item **Multi-species, single-season (list)**: a named list
#'       of `[J_sites, K_max_visits]` matrices, one per species.
#'       The `unmarked::unmarkedFrameOccuMulti` `y` slot; list
#'       names become species labels.
#'     \item **Multi-species, multi-season**: a `[N_species, J_sites,
#'       T_seasons, K_max_visits]` 4D array. The
#'       `spOccupancy::tMsPGOcc` / `svcTMsPGOcc` `y` slot. For
#'       single-species multi-season data, wrap in a length-1 list
#'       (`list(only_species = matrix_or_3d_array)`) or pass as a
#'       `[1, J, T, K]` array.
#'   }
#'   `NA` entries mark missing visits / seasons and are dropped
#'   from the output. With `dist_breaks`, the last dimension of `y`
#'   holds the distance bands. The layouts are then a `[J_sites, B]`
#'   matrix (the `unmarked::unmarkedFrameDS` and `spAbundance` `DS`
#'   `y` slot), a `[N_species, J_sites, B]` array (`spAbundance`
#'   `msDS`), a `[N_species, J_sites, K_max_visits, B]` array or a
#'   `[N_species, J_sites, T_seasons, K_max_visits, B]` array, the
#'   `y_array` of [sim_closure_unit_data()].
#' @param site_covs Optional `data.frame` of site-level covariates
#'   with `nrow == J_sites`. Broadcast across visits, seasons and
#'   species. The `unmarked::unmarkedFrameOccu` `siteCovs` slot,
#'   the spOccupancy `occ.covs` and the `flocker` `unit_covs` map
#'   here.
#' @param season_covs Optional `data.frame` of season-level
#'   covariates with `nrow == T_seasons`. Broadcast across sites,
#'   visits and species. Use for year-of-study effects,
#'   season-of-year covariates, or any covariate that varies across
#'   primary periods but is constant within a season.
#' @param site_season_covs Optional named list of
#'   `[J_sites, T_seasons]` matrices for covariates that vary
#'   across the `(site, season)` interaction (e.g., site-level
#'   habitat that changes between seasons).
#' @param obs_covs Optional visit-level covariates:
#'   \itemize{
#'     \item Single-season: named list of `[J_sites, K_max_visits]`
#'       matrices, OR a long-format `data.frame` with
#'       `J_sites * K_max_visits` rows in site-major / visit-fastest
#'       order (the `unmarked` `obsCovs` convention).
#'     \item Multi-season: named list of
#'       `[J_sites, T_seasons, K_max_visits]` arrays.
#'   }
#' @param species Optional character vector of species names with
#'   `length == N_species`. Only meaningful for multi-species `y`.
#'   When `y` is a named list, list names take precedence. Defaults
#'   to `sp1, sp2, ...`.
#' @param site_col Name of the site identifier in the output.
#'   Defaults to `"site"`.
#' @param season_col Name of the season identifier in the output.
#'   Defaults to `"season"`.
#' @param visit_col Name of the visit identifier. Defaults to
#'   `"visit"`.
#' @param time_col Name of the time column in the output. Defaults to
#'   `"time"`. The Description gives its values for each layout.
#' @param series_col Name of the species column. Defaults to
#'   `"series"`.
#' @param y_col Name of the detection / count column. Defaults to
#'   `"y"`. This and the other `*_col` arguments must each name a
#'   different output column.
#' @param dist_breaks Optional numeric, increasing edges of the
#'   distance bands for [distsamp()] data, one more than the bands.
#'   `NULL` (the default) takes `y` as detections by visit.
#' @param multi_season `"fused"` (the default) or `"hierarchical"`,
#'   the layout for data from several seasons. The Description explains
#'   both. Data from one season ignore it: a matrix, a
#'   `[N, J, K]` array or a four-dimensional array with \eqn{T = 1}.
#'
#' @return A long `data.frame` with the columns `series`, `site`,
#'   `season`, `visit`, `time` and `y`, followed by the covariates.
#'   Data from one species take the single level `sp1`, or the name
#'   in `species`. Data from one season have no `season` column. With
#'   `dist_breaks`, each visit holds one row per band, with its edges
#'   in `dist_lo` and `dist_hi`. Rows where `y` is `NA` are dropped.
#'   Units may then differ in their number of visits.
#'
#' @examples
#' # Detections of one species at four sites over three visits, laid out
#' # as the `y` slot of an unmarked frame. NA marks a missed visit
#' y <- matrix(c(0, 1, 1,
#'               0, 0, NA,
#'               1, 1, 0,
#'               0, 0, 0), nrow = 4, byrow = TRUE)
#' long <- pivot_detection_array(
#'   y,
#'   site_covs = data.frame(forest = c(0.2, 0.8, 0.5, 0.1)),
#'   obs_covs = list(wind = matrix(seq(0.1, 1.2, by = 0.1), nrow = 4))
#' )
#' # One row per observed visit. The missed visit is dropped
#' long
#'
#' # Three species in a [species, site, visit] array, as spOccupancy
#' # stores them. Each row names its species in 'series'
#' set.seed(1)
#' y3 <- array(rbinom(36, size = 1, prob = 0.4), dim = c(3, 4, 3))
#' head(pivot_detection_array(y3, species = c("owl", "hawk", "kite")))
#'
#' # Counts at five points in three distance bands, as the `y` slot of
#' # an unmarked distance-sampling frame
#' yd <- matrix(c(4, 2, 1, 3, 3, 0, 5, 1, 2, 2, 2, 1, 6, 0, 0),
#'              nrow = 5, byrow = TRUE)
#' head(pivot_detection_array(yd, dist_breaks = c(0, 25, 50, 100)))
#'
#' # Next, fit the long frame with mvgam(family = occ())
#'
#' @seealso [occ()], [nmix()] and [distsamp()] for the families that
#'   take this layout. [bin_distances()] builds the distance layout from
#'   one row per detection. [pivot_species_matrix()] converts a site-by-species
#'   matrix.
#' @author Nicholas J Clark
#' @family model fitting
#' @export
pivot_detection_array <- function(y,
                                    site_covs = NULL,
                                    season_covs = NULL,
                                    site_season_covs = NULL,
                                    obs_covs = NULL,
                                    species = NULL,
                                    site_col = "site",
                                    season_col = "season",
                                    visit_col = "visit",
                                    time_col = "time",
                                    series_col = "series",
                                    y_col = "y",
                                    dist_breaks = NULL,
                                    multi_season = c("fused",
                                                       "hierarchical")) {
  checkmate::assert_string(site_col)
  checkmate::assert_string(season_col)
  checkmate::assert_string(visit_col)
  checkmate::assert_string(time_col)
  checkmate::assert_string(series_col)
  checkmate::assert_string(y_col)
  multi_season <- match.arg(multi_season)
  checkmate::assert_numeric(dist_breaks, lower = 0, finite = TRUE,
                            any.missing = FALSE, min.len = 2L,
                            sorted = TRUE, unique = TRUE, null.ok = TRUE)

  # Each of these arguments names a separate output column. A name
  # used twice overwrites one column with another. The returned
  # frame then lacks the overwritten column.
  out_cols <- c(series = series_col, site = site_col,
                 season = season_col, visit = visit_col,
                 time = time_col, y = y_col)
  if (anyDuplicated(out_cols)) {
    dup <- unique(out_cols[duplicated(out_cols)])
    clash <- paste0("'", names(out_cols)[out_cols %in% dup], "_col'")
    stop(insight::format_error(c(
      "Output column names must be distinct.",
      x = paste0("Arguments sharing a name: ",
                 paste(clash, collapse = ", "), "."),
      i = "Give each of them a different column name."
    )), call. = FALSE)
  }

  # Coerce `y` to a canonical `[N, J, T, K, B]` array. Single-species,
  # single-season, single-visit and band-free cases slot in via
  # singleton axes that drop / reduce trivially in the output.
  resolved <- if (is.null(dist_breaks)) {
    resolve_y_layout(y, species)
  } else {
    resolve_band_layout(y, species, length(dist_breaks) - 1L)
  }
  y_arr <- resolved$y_arr
  if (length(dim(y_arr)) == 4L) {
    y_arr <- array(y_arr, c(dim(y_arr), 1L))
  }
  species <- resolved$species

  N <- dim(y_arr)[1L]
  J <- dim(y_arr)[2L]
  T_ <- dim(y_arr)[3L]
  K <- dim(y_arr)[4L]
  B <- dim(y_arr)[5L]
  # Local flag for the "is there >1 season in the data?" question.
  # Distinct from the user-facing `multi_season` mode arg.
  is_multi_season <- T_ > 1L

  reserved_cols <- c(series_col, site_col, season_col, visit_col,
                      time_col, y_col,
                      if (!is.null(dist_breaks)) DISTSAMP_EDGES)

  # Validate covariate layouts before constructing the long grid.
  if (!is.null(site_covs)) {
    checkmate::assert_data_frame(site_covs, nrows = J)
    assert_no_reserved_cols(colnames(site_covs), reserved_cols,
                              "site_covs")
  }
  if (!is.null(season_covs)) {
    checkmate::assert_data_frame(season_covs, nrows = T_)
    assert_no_reserved_cols(colnames(season_covs), reserved_cols,
                              "season_covs")
  }
  if (!is.null(site_season_covs)) {
    checkmate::assert_list(site_season_covs, names = "unique")
    for (nm in names(site_season_covs)) {
      checkmate::assert_matrix(
        site_season_covs[[nm]], nrows = J, ncols = T_
      )
    }
    assert_no_reserved_cols(names(site_season_covs), reserved_cols,
                              "site_season_covs")
  }
  if (!is.null(obs_covs)) {
    obs_covs <- normalise_obs_covs(obs_covs, J = J, T_ = T_, K = K,
                                     multi_season = is_multi_season)
    assert_no_reserved_cols(names(obs_covs), reserved_cols, "obs_covs")
  }

  # (species, site, season, visit, band) grid, site-major to match the
  # mvgam canonical `arrange(time, series)` layout.
  grid <- expand.grid(
    band    = seq_len(B),
    visit   = seq_len(K),
    series  = seq_len(N),
    season  = seq_len(T_),
    site    = seq_len(J),
    KEEP.OUT.ATTRS   = FALSE,
    stringsAsFactors = FALSE
  )
  grid <- grid[, c("series", "site", "season", "visit", "band"),
                drop = FALSE]

  out <- data.frame(matrix(NA, nrow = nrow(grid), ncol = 0L))
  out[[series_col]] <- factor(species[grid$series], levels = species)
  out[[site_col]]   <- grid$site
  out[[season_col]] <- grid$season
  out[[visit_col]]  <- grid$visit
  # Two branches. Hierarchical multi-season puts site on its own
  # axis with `time = season`. The 3-axis closure-unit grouping
  # `(series, site, time)` inside `occ(multi_season = TRUE)` /
  # `nmix(multi_season = TRUE)` then takes site from its own column
  # for the obs-formula. The other branch fuses (site, season) into
  # a single closure-unit time slot via `(site - 1) * T + season`.
  # Because season = 1 when T = 1, that slot reduces to
  # `time = site`, the single-season layout. Single-season and
  # fused multi-season inputs share one branch.
  out[[time_col]] <- if (is_multi_season &&
                          identical(multi_season, "hierarchical")) {
    grid$season
  } else {
    (grid$site - 1L) * T_ + grid$season
  }
  if (!is.null(dist_breaks)) {
    out$dist_lo <- dist_breaks[grid$band]
    out$dist_hi <- dist_breaks[grid$band + 1L]
  }
  out[[y_col]]      <- y_arr[cbind(grid$series, grid$site,
                                     grid$season, grid$visit, grid$band)]

  if (!is.null(site_covs)) {
    for (col in colnames(site_covs)) {
      out[[col]] <- site_covs[[col]][grid$site]
    }
  }
  if (!is.null(season_covs)) {
    for (col in colnames(season_covs)) {
      out[[col]] <- season_covs[[col]][grid$season]
    }
  }
  if (!is.null(site_season_covs)) {
    for (nm in names(site_season_covs)) {
      out[[nm]] <- site_season_covs[[nm]][cbind(grid$site, grid$season)]
    }
  }
  if (!is.null(obs_covs)) {
    for (nm in names(obs_covs)) {
      out[[nm]] <- obs_covs[[nm]][cbind(grid$site, grid$season,
                                          grid$visit)]
    }
  }

  out <- out[!is.na(out[[y_col]]), , drop = FALSE]
  rownames(out) <- NULL

  if (!is_multi_season) {
    out[[season_col]] <- NULL
  }
  out
}


# Resolve any of the four accepted `y` layouts to a canonical
# `[N, J, T, K]` 4D array. Returns the array and the resolved species
# vector.
#
# @noRd
resolve_y_layout <- function(y, species) {
  resolved_species <- species

  if (is.matrix(y)) {
    # Single-species single-season: [J, K] -> [1, J, 1, K].
    y_arr <- array(y, dim = c(1L, nrow(y), 1L, ncol(y)))
  } else if (is.array(y) && length(dim(y)) == 3L) {
    # Multi-species single-season: [N, J, K] -> [N, J, 1, K].
    d <- dim(y)
    y_arr <- array(y, dim = c(d[1L], d[2L], 1L, d[3L]))
    if (is.null(resolved_species) && !is.null(dimnames(y)[[1L]])) {
      resolved_species <- dimnames(y)[[1L]]
    }
  } else if (is.array(y) && length(dim(y)) == 4L) {
    # Multi-species multi-season: [N, J, T, K] direct.
    y_arr <- y
    if (is.null(resolved_species) && !is.null(dimnames(y)[[1L]])) {
      resolved_species <- dimnames(y)[[1L]]
    }
  } else if (is.list(y) && !is.data.frame(y) &&
              all(vapply(y, is.matrix, logical(1L)))) {
    # `unmarkedFrameOccuMulti`-style named list of `[J, K]` matrices.
    if (length(y) == 0L) {
      stop(insight::format_error(
        "'y' is an empty list of species matrices."
      ), call. = FALSE)
    }
    nm <- names(y)
    if (is.null(nm) || any(!nzchar(nm))) {
      stop(insight::format_error(c(
        "List 'y' must be fully named (one name per species).",
        i = paste0(
          "The `unmarked::unmarkedFrameOccuMulti` convention uses ",
          "list names as species labels."
        )
      )), call. = FALSE)
    }
    J_first <- nrow(y[[1L]])
    K_first <- ncol(y[[1L]])
    for (i in seq_along(y)) {
      checkmate::assert_matrix(
        y[[i]], nrows = J_first, ncols = K_first
      )
    }
    y_arr <- array(NA, dim = c(length(y), J_first, 1L, K_first))
    for (i in seq_along(y)) {
      y_arr[i, , 1L, ] <- y[[i]]
    }
    if (is.null(resolved_species)) {
      resolved_species <- nm
    }
  } else {
    stop(insight::format_error(c(
      "'y' has an unsupported layout.",
      x = paste0("Got class ", paste(class(y), collapse = "/"),
                  if (is.array(y)) paste0(" with dim ",
                    paste(dim(y), collapse = " x ")) else ""),
      i = paste0(
        "Accepted: '[J, K]' matrix, '[N, J, K]' array, ",
        "'[N, J, T, K]' array or named list of '[J, K]' matrices."
      )
    )), call. = FALSE)
  }

  N <- dim(y_arr)[1L]
  if (is.null(resolved_species)) {
    resolved_species <- paste0("sp", seq_len(N))
  }
  checkmate::assert_character(
    resolved_species, len = N, any.missing = FALSE, unique = TRUE
  )
  list(y_arr = y_arr, species = resolved_species)
}


# Resolve a `y` whose last axis holds `n_band` distance bands to a
# canonical `[N, J, T, K, B]` array: `[J, B]`, `[N, J, B]`,
# `[N, J, K, B]` or `[N, J, T, K, B]`.
#
# @noRd
resolve_band_layout <- function(y, species, n_band) {
  d <- dim(y)
  if (!is.array(y) || !length(d) %in% 2:5 || d[length(d)] != n_band) {
    stop(insight::format_error(c(
      "'y' must hold the distance bands on its last dimension.",
      x = paste0("Got dim ", paste(d %||% length(y), collapse = " x "),
                 " for ", n_band, " bands."),
      i = paste0("Accepted: '[J, B]', '[N, J, B]', '[N, J, K, B]' or ",
                 "'[N, J, T, K, B]', with B one fewer than ",
                 "'dist_breaks'.")
    )), call. = FALSE)
  }
  shape <- switch(
    length(d) - 1L,
    c(1L, d[1L], 1L, 1L, d[2L]),
    c(d[1L], d[2L], 1L, 1L, d[3L]),
    c(d[1L], d[2L], 1L, d[3L], d[4L]),
    d
  )
  N <- shape[1L]
  species <- species %||%
    (if (length(d) > 2L) dimnames(y)[[1L]]) %||%
    paste0("sp", seq_len(N))
  checkmate::assert_character(species, len = N, any.missing = FALSE,
                              unique = TRUE)
  list(y_arr = array(y, shape), species = species)
}


# Coerce `obs_covs` (a named list of `[J, K]` matrices, named list
# of `[J, T, K]` arrays, or long-format data.frame with `J*K` rows
# in site-major / visit-fastest order) into a uniform named list of
# `[J, T, K]` arrays so the downstream `cbind()` index lookup is
# layout-agnostic.
#
# @noRd
normalise_obs_covs <- function(obs_covs, J, T_, K, multi_season) {
  if (is.data.frame(obs_covs)) {
    if (multi_season) {
      stop(insight::format_error(c(
        "A data.frame 'obs_covs' supports single-season data only.",
        i = paste0(
          "Multi-season data must pass 'obs_covs' as a named list ",
          "of '[J, T, K]' arrays."
        )
      )), call. = FALSE)
    }
    expected_rows <- J * K
    checkmate::assert_data_frame(obs_covs, nrows = expected_rows)
    # unmarked stores `obsCovs` site-major + visit-fastest, i.e.
    # `as.vector(t(matrix_M_by_J))`. Reverse: each column becomes a
    # `[J, K]` matrix filled BY ROW. The transposed form has K rows
    # times J cols, then we `t()` to get J rows by K cols.
    out <- list()
    for (col in colnames(obs_covs)) {
      vals <- obs_covs[[col]]
      mat <- matrix(vals, nrow = J, ncol = K, byrow = TRUE)
      arr <- array(NA, dim = c(J, T_, K))
      arr[, 1L, ] <- mat
      out[[col]] <- arr
    }
    return(out)
  }
  checkmate::assert_list(obs_covs, names = "unique")
  out <- list()
  for (nm in names(obs_covs)) {
    x <- obs_covs[[nm]]
    if (multi_season) {
      checkmate::assert_array(x, d = 3L)
      checkmate::assert(
        identical(dim(x), c(J, T_, K)),
        .var.name = paste0("dim(obs_covs[['", nm, "']])")
      )
      out[[nm]] <- x
    } else {
      checkmate::assert_matrix(x, nrows = J, ncols = K)
      arr <- array(NA, dim = c(J, T_, K))
      arr[, 1L, ] <- x
      out[[nm]] <- arr
    }
  }
  out
}


#' Refuse covariate names that match a reserved output column
#'
#' @param nms Character vector of covariate names, or `NULL`
#' @param reserved Character vector of reserved output column names
#' @param arg_name Character name of the user-facing argument, for the
#'   message
#' @return `TRUE`, invisibly, or an error
#' @noRd
assert_no_reserved_cols <- function(nms, reserved, arg_name) {
  checkmate::assert_character(nms, null.ok = TRUE)
  checkmate::assert_character(reserved)
  checkmate::assert_string(arg_name)
  hits <- intersect(nms, reserved)
  if (length(hits)) {
    stop(insight::format_error(c(
      paste0("'", arg_name,
              "' must not contain the reserved output columns."),
      x = paste0("Overlapping: ",
                  paste(sprintf("'%s'", hits), collapse = ", "),
                  "."),
      i = paste0(
        "Rename or pass non-default '*_col' arguments to ",
        "`pivot_detection_array()`."
      )
    )), call. = FALSE)
  }
  invisible(TRUE)
}


#' Count detections by distance band for distance sampling
#'
#' @description
#' Field data for distance sampling usually hold one row per detection,
#' with its distance from the line or point. [distsamp()] takes counts
#' by distance band instead, with one row per species, survey and band.
#' This function counts the detections in each band. Every survey keeps
#' all of its bands: a band without a detection takes a count of zero.
#'
#' @param detections A `data.frame` with one row per detection. It holds
#'   the distance, the columns that identify the survey and, for
#'   several species, the species.
#' @param surveys A `data.frame` with one row per survey, including the
#'   surveys without a detection. Its other columns are copied to the
#'   survey's rows, as covariates.
#' @param dist_breaks Numeric, increasing edges of the distance bands.
#'   Each band includes its lower edge. The last band also includes its
#'   upper edge. A detection outside the first and last edges is dropped,
#'   which truncates the data at those distances.
#' @param by Character, the columns that identify a survey in both data
#'   frames, such as `c("site", "visit")`. Defaults to the columns the
#'   two frames share, other than the distance, species and count
#'   columns.
#' @param distance_col Name of the distance column in `detections`.
#'   Defaults to `"distance"`.
#' @param series_col Name of the species column. Defaults to
#'   `"series"`. When `detections` has no such column, every detection
#'   belongs to one species, labelled `sp1`.
#' @param count_col Optional name of a column of `detections` holding
#'   the number of individuals in each detection, such as a group size.
#'   `NULL` (the default) counts each row as one individual.
#' @param y_col Name of the count column in the output. Defaults to
#'   `"y"`.
#'
#' @return A long `data.frame` with one row per survey, species and
#'   band: the species in `series`, the survey columns, the band edges
#'   in `dist_lo` and `dist_hi`, the count in `y`, then the other
#'   columns of `surveys`. A factor species column keeps its level
#'   order.
#'
#' @examples
#' # Five detections at three points. Point 3 has none
#' detections <- data.frame(
#'   site = c(1, 1, 1, 2, 2),
#'   distance = c(12, 30, 61, 8, 140)
#' )
#' surveys <- data.frame(site = 1:3, forest = c(0.2, 0.7, 0.4))
#' # The 140 m detection is beyond the last edge and is dropped
#' binned <- bin_distances(detections, surveys,
#'                         dist_breaks = c(0, 25, 50, 100))
#' binned
#'
#' # Each point is one closure unit, keyed on time
#' binned$time <- binned$site
#'
#' @seealso [distsamp()] for the family. [pivot_detection_array()]
#'   converts counts already held as a sites-by-bands matrix. The
#'   `r mvgam_article("distance", "distance sampling article")` fits
#'   binned counts.
#' @author Nicholas J Clark
#' @family model fitting
#' @export
bin_distances <- function(detections,
                          surveys,
                          dist_breaks,
                          by = NULL,
                          distance_col = "distance",
                          series_col = "series",
                          count_col = NULL,
                          y_col = "y") {
  checkmate::assert_data_frame(detections)
  checkmate::assert_data_frame(surveys, min.rows = 1L)
  checkmate::assert_numeric(dist_breaks, lower = 0, finite = TRUE,
                            any.missing = FALSE, min.len = 2L,
                            sorted = TRUE, unique = TRUE)
  checkmate::assert_string(distance_col)
  checkmate::assert_string(series_col)
  checkmate::assert_string(count_col, null.ok = TRUE)
  checkmate::assert_string(y_col)
  own_cols <- c(distance_col, series_col, count_col)
  by <- by %||% setdiff(intersect(names(detections), names(surveys)),
                        own_cols)
  checkmate::assert_character(by, min.len = 1L, any.missing = FALSE,
                              unique = TRUE)
  checkmate::assert_names(names(detections),
                          must.include = c(by, distance_col, count_col))
  checkmate::assert_names(names(surveys), must.include = by)
  assert_no_reserved_cols(names(surveys),
                          c(series_col, y_col, DISTSAMP_EDGES), "surveys")
  checkmate::assert_numeric(detections[[distance_col]], lower = 0,
                            any.missing = FALSE,
                            .var.name = distance_col)
  weight <- if (is.null(count_col)) {
    rep(1L, nrow(detections))
  } else {
    checkmate::assert_integerish(detections[[count_col]], lower = 0,
                                 any.missing = FALSE,
                                 .var.name = count_col)
  }

  survey_key <- row_keys(surveys, by)
  if (anyDuplicated(survey_key)) {
    stop(insight::format_error(c(
      "Each row of 'surveys' must be one survey.",
      x = paste0("Rows sharing their ",
                 paste(sprintf("'%s'", by), collapse = ", "), ": ",
                 sum(duplicated(survey_key)), "."),
      i = "Add the column that separates them to 'by'."
    )), call. = FALSE)
  }
  survey <- match(row_keys(detections, by), survey_key)
  if (anyNA(survey)) {
    stop(insight::format_error(c(
      "Every detection must belong to a row of 'surveys'.",
      x = paste0("Detections outside 'surveys': ", sum(is.na(survey)),
                 ", first at row ", which(is.na(survey))[1L], "."),
      i = "Add the missing surveys to 'surveys'."
    )), call. = FALSE)
  }

  species_raw <- detections[[series_col]] %||%
    factor(rep("sp1", nrow(detections)), levels = "sp1")
  checkmate::assert_atomic_vector(species_raw, any.missing = FALSE,
                                  .var.name = series_col)
  species <- levels(species_raw) %||% sort(unique(as.character(species_raw)))
  sp <- match(as.character(species_raw), species)

  B <- length(dist_breaks) - 1L
  N <- length(species)
  J <- nrow(surveys)
  band <- findInterval(detections[[distance_col]], dist_breaks,
                       rightmost.closed = TRUE)
  inside <- band >= 1L & band <= B
  if (!all(inside)) {
    message(insight::format_message(paste0(
      "Dropped ", sum(!inside), " detection(s) outside the distance ",
      "bands [", dist_breaks[1L], ", ", dist_breaks[B + 1L], "]."
    )))
  }
  cell <- ((survey - 1L) * N + (sp - 1L)) * B + band
  y <- tabulate(rep(cell[inside], weight[inside]), nbins = J * N * B)

  # Band runs fastest, then species, then survey
  grid <- expand.grid(band = seq_len(B), series = seq_len(N),
                      survey = seq_len(J), KEEP.OUT.ATTRS = FALSE)
  out <- data.frame(series = factor(species[grid$series],
                                    levels = species))
  names(out) <- series_col
  out[by] <- surveys[grid$survey, by, drop = FALSE]
  out$dist_lo <- dist_breaks[grid$band]
  out$dist_hi <- dist_breaks[grid$band + 1L]
  out[[y_col]] <- y
  covs <- setdiff(names(surveys), by)
  out[covs] <- surveys[grid$survey, covs, drop = FALSE]
  rownames(out) <- NULL
  out
}


#' Pivot a wide species matrix to mvgam long-format
#'
#' Convert the wide `[J sites, N species]` response matrix used by
#' `Hmsc` (and any single-visit JSDM workflow) into the long-format
#' `(series, time, y, ...)` layout that `mvgam()` / `jsdgam()` with
#' a simplex (`diri()`, `multi()`, `categ()`), continuous-response
#' (`mvn()`, `mvt()`), or bernoulli / binomial / poisson family
#' expects.
#'
#' @param Y A `[J_sites, N_species]` matrix or `data.frame`. Column
#'   names become the `series` factor levels; missing column names
#'   default to `sp1, sp2, ...`.
#' @param site_covs Optional `data.frame` of site-level covariates
#'   with `nrow == J_sites`. The `Hmsc` `XData` slot maps here.
#' @param traits Optional `data.frame` of per-species traits with
#'   `nrow == N_species`. Broadcast across sites. The `Hmsc`
#'   `TrData` slot maps here.
#' @param site_id_name Name of the site identifier in the output.
#'   Defaults to `"time"`.
#' @param series_name Name of the species column. Defaults to
#'   `"series"`.
#' @param values_to Name of the response column. Defaults to `"y"`.
#'
#' @return A long-format `data.frame` with `J * N` rows, each
#'   carrying `series`, `time`, `y`, site covariates broadcast
#'   across species and species traits broadcast across sites.
#'
#' @examples
#' # Counts of three species at five sites, one column per species
#' Y <- matrix(c(3, 0, 5, 2, 7,
#'               1, 1, 0, 4, 2,
#'               0, 6, 2, 3, 1), nrow = 5,
#'             dimnames = list(NULL, c("ant", "bee", "wasp")))
#' long <- pivot_species_matrix(
#'   Y,
#'   site_covs = data.frame(elev = c(120, 340, 560, 780, 910)),
#'   traits = data.frame(body_size = c(2.1, 11.5, 16.0))
#' )
#' # One row per site and species, each carrying its site's elevation
#' # and its species' body size
#' head(long)
#'
#' # Next, fit the long frame with jsdgam(unit = time, species = series)
#'
#' @author Nicholas J Clark
#' @family model fitting
#' @export
pivot_species_matrix <- function(Y,
                                   site_covs = NULL,
                                   traits = NULL,
                                   site_id_name = "time",
                                   series_name = "series",
                                   values_to = "y") {
  checkmate::assert_string(site_id_name)
  checkmate::assert_string(series_name)
  checkmate::assert_string(values_to)
  # Validate the input shape before coercing a data.frame to a
  # matrix. A malformed input then fails with a clear message. Coercion
  # alone would widen it silently.
  checkmate::assert(
    checkmate::check_data_frame(Y, min.rows = 1L, min.cols = 1L),
    checkmate::check_matrix(Y, min.rows = 1L, min.cols = 1L)
  )
  if (is.data.frame(Y)) {
    Y <- as.matrix(Y)
  }

  J <- nrow(Y)
  N <- ncol(Y)
  if (!is.null(colnames(Y)) && anyDuplicated(colnames(Y))) {
    stop(insight::format_error(c(
      "Column names of 'Y' must be unique.",
      x = paste0(
        "Duplicated: ",
        paste(unique(colnames(Y)[duplicated(colnames(Y))]),
              collapse = ", "),
        "."
      )
    )), call. = FALSE)
  }
  species <- colnames(Y) %||% paste0("sp", seq_len(N))

  if (!is.null(site_covs)) {
    checkmate::assert_data_frame(site_covs, nrows = J)
    if (any(c(series_name, site_id_name, values_to)
            %in% colnames(site_covs))) {
      stop(insight::format_error(c(
        "'site_covs' must not contain the reserved output columns.",
        i = paste0("Rename overlaps with: '", series_name,
                   "', '", site_id_name, "', '", values_to, "'.")
      )), call. = FALSE)
    }
  }
  if (!is.null(traits)) {
    checkmate::assert_data_frame(traits, nrows = N)
    if (any(c(series_name, site_id_name, values_to)
            %in% colnames(traits))) {
      stop(insight::format_error(c(
        "'traits' must not contain the reserved output columns.",
        i = paste0("Rename overlaps with: '", series_name,
                   "', '", site_id_name, "', '", values_to, "'.")
      )), call. = FALSE)
    }
  }

  grid <- expand.grid(
    series = seq_len(N),
    site   = seq_len(J),
    KEEP.OUT.ATTRS   = FALSE,
    stringsAsFactors = FALSE
  )
  grid <- grid[, c("series", "site"), drop = FALSE]
  out <- data.frame(matrix(NA, nrow = nrow(grid), ncol = 0L))
  out[[series_name]]    <- factor(species[grid$series], levels = species)
  out[[site_id_name]]   <- grid$site
  out[[values_to]]      <- Y[cbind(grid$site, grid$series)]
  if (!is.null(site_covs)) {
    for (col in colnames(site_covs)) {
      out[[col]] <- site_covs[[col]][grid$site]
    }
  }
  if (!is.null(traits)) {
    for (col in colnames(traits)) {
      out[[col]] <- traits[[col]][grid$series]
    }
  }
  rownames(out) <- NULL
  out
}
