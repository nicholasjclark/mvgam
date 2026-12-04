# Log-scale arithmetic shared by the density, distribution, mean and
# sampling kernels. Every kernel that sums probabilities held as logs
# calls these, which keeps one treatment of overflow and of the
# all-`-Inf` case.


#' `log(1 + exp(x))`, kept finite where `exp(x)` overflows
#'
#' @param x Numeric vector, matrix or array
#' @return `x` transformed, with its dimensions
#' @noRd
log1p_exp <- function(x) {
  out <- log1p(exp(x))
  out[is.infinite(out)] <- x[is.infinite(out)]
  out
}


#' Numerically stable `log(1 - exp(-a))` for `a >= 0`
#'
#' Below `log(2)` the function takes `log(-expm1(-a))`, stable near
#' `a = 0`. Above it the function takes `log1p(-exp(-a))`, stable for
#' large `a`.
#'
#' @param a Non-negative numeric vector or matrix.
#' @return `log(1 - exp(-a))`, with the dimensions of `a`.
#' @noRd
log1mexp <- function(a) {
  out <- a
  # `which()` leaves a `NaN` in place.
  small <- which(a <= log(2))
  large <- which(a > log(2))
  out[small] <- log(-expm1(-a[small]))
  out[large] <- log1p(-exp(-a[large]))
  out
}


#' Elementwise `log(exp(a) + exp(b))`
#'
#' @param a,b Numeric vectors of log values, recycled together.
#' @return The log of the elementwise sum. Two `-Inf` terms give
#'   `-Inf`.
#' @noRd
log_add_exp <- function(a, b) {
  m <- pmax(a, b)
  out <- m + log1p(exp(-abs(a - b)))
  inf <- !is.na(m) & is.infinite(m)
  out[inf] <- m[inf]
  out
}


#' Elementwise `log(exp(a) - exp(b))` for `a >= b`
#'
#' @param a,b Numeric vectors of log values.
#' @return The log of the elementwise difference. Two `-Inf` terms give
#'   `-Inf`.
#' @noRd
log_diff_exp <- function(a, b) {
  out <- a + log1mexp(a - b)
  out[which(a == -Inf)] <- -Inf
  out
}


#' The requested tail of a distribution, from the tail computed directly
#'
#' A distribution function keeps its precision far out only when it
#' computes the far tail itself. One minus the near tail rounds to zero
#' there. Each count family computes the tail away from its bulk and
#' passes it here. The requested tail is that tail, or its complement
#' where the complement is the large tail.
#'
#' @param log_direct Log of the tail computed directly
#' @param direct_is_upper Logical, recycled with `log_direct`: `TRUE`
#'   where `log_direct` is `log(P(Y > q))`, `FALSE` where it is
#'   `log(P(Y <= q))`
#' @param lower.tail Logical. `TRUE` requests `P(Y <= q)`.
#' @return Log of the requested tail, along `log_direct`
#' @noRd
requested_log_tail <- function(log_direct, direct_is_upper, lower.tail) {
  checkmate::assert_numeric(log_direct)
  checkmate::assert_logical(direct_is_upper, any.missing = FALSE)
  checkmate::assert_flag(lower.tail)
  direct_is_upper <- rep_len(direct_is_upper, length(log_direct))
  out <- log_direct
  flip <- which(direct_is_upper == lower.tail)
  out[flip] <- log1mexp(-log_direct[flip])
  out
}


#' `log(P(lo < Y <= hi))` with precision in both tails
#'
#' `F(hi) - F(lo)` rounds to zero when both lie near one. For a `lo`
#' above the median the function takes the mass as `S(lo) - S(hi)`
#' from the survival function. The survival terms are computed only
#' when some `lo` needs them. Without a lower bound the mass is `F(hi)`.
#'
#' @param cdf Function of `(q, lower.tail, log.p)` returning the
#'   distribution function at `q`
#' @param lo,hi Bounds, in the shape `cdf` takes
#' @return Log masses, in the shape `cdf` returns
#' @noRd
log_interval_mass <- function(cdf, lo, hi) {
  checkmate::assert_function(cdf)
  if (isTRUE(all(lo == -Inf))) {
    return(cdf(hi, lower.tail = TRUE, log.p = TRUE))
  }
  log_f_lo <- cdf(lo, lower.tail = TRUE, log.p = TRUE)
  out <- log_diff_exp(cdf(hi, lower.tail = TRUE, log.p = TRUE), log_f_lo)
  right <- which(log_f_lo > log(0.5))
  if (length(right)) {
    out[right] <- log_diff_exp(
      cdf(lo, lower.tail = FALSE, log.p = TRUE),
      cdf(hi, lower.tail = FALSE, log.p = TRUE)
    )[right]
  }
  out
}


#' `log(sum(exp(x)))` over one vector
#'
#' @param x Numeric vector of log values.
#' @return A scalar. An empty or all-`-Inf` vector gives `-Inf`.
#' @noRd
log_sum_exp <- function(x) {
  if (length(x) == 0L) return(-Inf)
  m <- max(x)
  if (is.infinite(m)) return(m)
  m + log(sum(exp(x - m)))
}


#' `log(mean(exp(x)))` over one vector
#'
#' @param x Numeric vector of log values.
#' @return A scalar.
#' @noRd
log_mean_exp <- function(x) {
  log_sum_exp(x) - log(length(x))
}


#' Normalise one vector of log weights to probabilities
#'
#' The transform is invariant to a shift shared by every component.
#' Subtracting the maximum before exponentiating leaves the result
#' unchanged and keeps `exp()` finite for weights of any magnitude.
#'
#' @param x Numeric vector of unnormalised log weights.
#' @return Numeric vector of probabilities summing to one.
#' @noRd
softmax <- function(x) {
  checkmate::assert_numeric(x, min.len = 1L, any.missing = FALSE)
  e <- exp(x - max(x))
  e / sum(e)
}


#' Maximum of each row of a numeric matrix
#'
#' @param m Numeric matrix.
#' @return Numeric vector, one entry per row.
#' @noRd
row_max <- function(m) {
  m[cbind(seq_len(nrow(m)), max.col(m, ties.method = "first"))]
}


#' Variance of each row of a numeric matrix
#'
#' @param m Numeric matrix.
#' @return Numeric vector, one entry per row.
#' @noRd
row_var <- function(m) {
  rowSums((m - rowMeans(m))^2) / (ncol(m) - 1L)
}


#' Centre each row of a matrix within groups of its columns
#'
#' @param m Numeric matrix, one row per draw.
#' @param group Integer group of each column.
#' @return Matrix of the dimensions of `m`, each group of columns with
#'   mean zero in every row.
#' @noRd
centre_within_groups <- function(m, group) {
  idx <- match(group, unique(group))
  m - group_column_means(m, idx)[, idx, drop = FALSE]
}


#' Mean of each row of a matrix within groups of its columns
#'
#' `rowsum()` sums each group without a dense columns-by-groups weight
#' matrix.
#'
#' @param m Numeric matrix, one row per draw.
#' @param group Integer group of each column, every value from 1 to the
#'   number of groups present.
#' @return `[nrow(m) x n_group]` matrix, group `g` in column `g`. A
#'   matrix without columns gives one without groups.
#' @noRd
group_column_means <- function(m, group) {
  checkmate::assert_matrix(m, mode = "numeric")
  checkmate::assert_integerish(group, lower = 1L, len = ncol(m),
                               any.missing = FALSE)
  if (!length(group)) {
    return(matrix(numeric(), nrow(m), 0L))
  }
  counts <- tabulate(group)
  if (any(counts == 0L)) {
    stop_mvgam_fault(
      "Every group from 1 to the largest needs a column.",
      paste0("Group ", which(counts == 0L)[1L], " is empty.")
    )
  }
  unname(t(rowsum(t(m), group, reorder = TRUE)) /
           rep(counts, each = nrow(m)))
}


#' Covariance of two matrices' columns over their rows
#'
#' @param a,b Numeric matrices of one shape. `NULL` for `b` gives each
#'   column's variance.
#' @return Numeric vector, one entry per column.
#' @noRd
column_cov <- function(a, b = NULL) {
  centred <- function(m) m - rep(colMeans(m), each = nrow(m))
  a <- centred(a)
  colSums(a * if (is.null(b)) a else centred(b)) / (nrow(a) - 1L)
}


#' `log(sum(exp(m[i, ])))` for each row of a matrix
#'
#' @param m Numeric matrix of log values.
#' @return Numeric vector, one entry per row. An all-`-Inf` row gives
#'   `-Inf`.
#' @noRd
row_log_sum_exp <- function(m) {
  mx <- row_max(m)
  out <- mx + log(rowSums(exp(m - mx)))
  inf <- !is.na(mx) & is.infinite(mx)
  out[inf] <- mx[inf]
  out
}


#' Normalise each row of log weights to probabilities
#'
#' @param lw Numeric matrix of unnormalised log weights.
#' @return Matrix of the dimensions of `lw` whose rows sum to one.
#' @noRd
row_softmax <- function(lw) {
  w <- exp(lw - row_max(lw))
  w / rowSums(w)
}


#' Draw one column index per row, with probability proportional to
#' `exp(lw[i, ])`
#'
#' Inverse-CDF sampling on each row's running sum of weights. The
#' running sum is built one column at a time over all rows at once,
#' then divided by its final column. That column is then exactly one,
#' which keeps every index inside the matrix. One uniform is drawn
#' per row.
#'
#' @param lw Numeric matrix of unnormalised log weights.
#' @return Integer vector of column indices, one per row.
#' @noRd
sample_row_index <- function(lw) {
  n_k <- ncol(lw)
  cdf <- exp(lw - row_max(lw))
  if (n_k > 1L) {
    for (k in 2:n_k) {
      cdf[, k] <- cdf[, k - 1L] + cdf[, k]
    }
  }
  cdf <- cdf / cdf[, n_k]
  u <- stats::runif(nrow(cdf))
  as.integer(rowSums(cdf < u)) + 1L
}
