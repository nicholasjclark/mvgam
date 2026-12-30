# Random-number generators for the 'discrete_weibull' and 'beta_nb'
# observation families, called by posterior_predict() for those
# families. brms does not export the equivalent generators. The
# COM-Poisson kernels are in R/dist_com_poisson.R. The skew-normal
# distribution function is here too.


#' Whether each value is a count a discrete distribution can take
#'
#' Every mass function of the package gives a value outside this
#' support a probability of zero. A missing value lies outside it. Each
#' mass function returns `NA` for a missing value.
#'
#' @param x Numeric values
#' @param size Largest count in the support, recycled with `x`
#' @return Logical vector along `x`
#' @noRd
in_count_support <- function(x, size = Inf) {
  !is.na(x) & is.finite(x) & x >= 0 & x == floor(x) & !is.na(size) &
    x <= size
}


# Draw `n` values from the discrete Weibull distribution in the
# (mu, shape) parameterisation, where P(Y >= y) = mu ^ (y ^ shape),
# via inverse-CDF sampling.
#' @importFrom stats runif
rdiscrete_weibull_mvgam <- function(n, mu, shape) {
  u <- runif(n, 0, 1)
  ceiling((log(1 - u) / log(mu))^(1 / shape) - 1)
}

# Beta negative binomial variates under mvgam's mean parameterisation.
# The Stan side computes the Beta mixing scale as mu * mtail / shape and
# shifts the first Beta parameter to 1 + mtail. With that shift the mean
# is exactly mu. Drawing the success probability from that Beta and then
# a negative binomial reproduces the same distribution. Vectorised over
# recycled `mu`, `shape` and `mtail`.
rbeta_nb_mvgam <- function(n, mu, shape, mtail) {
  checkmate::assert_int(n, lower = 0L)
  mu <- rep_len(mu, n)
  shape <- rep_len(shape, n)
  mtail <- rep_len(mtail, n)
  prob <- stats::rbeta(n, 1 + mtail, mu * mtail / shape)
  stats::rnbinom(n, size = shape, prob = prob)
}

# Beta negative binomial mass function under the same
# parameterisation, the density `family_dist_spec()` names for
# `beta_nb()`. Written with `lbeta()` so the Gamma-function ratio stays
# on the log scale for large counts. A value outside the counts has no
# mass.
dbeta_nb_mvgam <- function(x, mu, shape, mtail, log = FALSE) {
  a <- recycle_args(x = x, mu = mu, shape = shape, mtail = mtail)
  ok <- in_count_support(a$x)
  # Outside the support the formula is evaluated at zero and discarded,
  # which keeps `lgamma()` from an infinite or negative argument. A
  # missing value passes through as `NA`.
  x <- ifelse(ok | is.na(a$x), a$x, 0)
  alpha <- 1 + a$mtail
  beta <- a$mu * a$mtail / a$shape
  out <- lgamma(x + a$shape) - lgamma(x + 1) - lgamma(a$shape) +
    lbeta(beta + x, alpha + a$shape) - lbeta(beta, alpha)
  out[!ok & !is.na(a$x)] <- -Inf
  if (log) out else exp(out)
}

# Beta negative binomial distribution function under the same
# parameterisation, mirroring the Stan `beta_nb_lcdf`. Accumulates the
# mass function through its term ratio
# p(k+1)/p(k) = (r+k)(beta+k) / ((k+1)(alpha+beta+r+k)),
# which is exact for counts and avoids re-evaluating log-gamma at every
# step. All arguments recycle. Every element steps together up to the
# largest finite quantile. A quantile below zero has no mass; an
# infinite upper quantile has mass one.
pbeta_nb_mvgam <- function(q, mu, shape, mtail, lower.tail = TRUE,
                           log.p = FALSE) {
  n <- max(length(q), length(mu), length(shape), length(mtail))
  q <- floor(rep_len(q, n) + 1e-9)
  mu <- rep_len(mu, n)
  shape <- rep_len(shape, n)
  mtail <- rep_len(mtail, n)
  alpha <- 1 + mtail
  beta <- mu * mtail / shape
  lp <- dbeta_nb_mvgam(0, mu, shape, mtail, log = TRUE)
  acc <- lp
  fin <- !is.na(q) & is.finite(q) & q >= 0
  k_max <- if (any(fin)) max(q[fin]) else 0
  k <- 0
  while (k < k_max) {
    step <- fin & k < q
    lp[step] <- lp[step] + log(shape[step] + k) + log(beta[step] + k) -
      log(k + 1) - log(alpha[step] + beta[step] + shape[step] + k)
    acc[step] <- log_add_exp(acc[step], lp[step])
    k <- k + 1
  }
  acc[!is.na(q) & q < 0] <- -Inf
  acc[!is.na(q) & q == Inf] <- 0
  acc[is.na(q)] <- NA_real_
  acc <- pmin(acc, 0)
  if (!lower.tail) {
    acc <- log1mexp(-acc)
  }
  if (log.p) acc else exp(acc)
}


#' Skew-normal distribution function
#'
#' Under the brms parameterisation, `mu` the mean and `sigma` the
#' standard deviation. For a standardised `z <= 0` and `alpha >= 0` it
#' is `(1 / pi)` times the integral of `exp(-z^2 / (2 sin(phi)^2))` over
#' `phi` from 0 to `atan(1 / alpha)`, from Owen's T function. The
#' integrand has one sign, which leaves no cancellation in the tail. A
#' negative `alpha` takes `2 pnorm(z)` less the value at `-alpha`. The
#' upper tail at `z > 0` is the lower tail at `-z` under `-alpha`.
#'
#' The integrand rises over a range of `log(phi)` about one unit wide,
#' for any `z`. The rule runs over `log(phi)`, from the point where the
#' integrand is `exp(-40)` of its largest value.
#'
#' @param q Quantiles
#' @param mu,sigma,alpha Mean, standard deviation and skewness
#' @param lower.tail,log.p As in [stats::pnorm()]
#' @return Probabilities, as long as the longest argument
#' @noRd
pskew_normal_mvgam <- function(q, mu, sigma, alpha, lower.tail = TRUE,
                               log.p = FALSE) {
  a <- recycle_args(q = q, mu = mu, sigma = sigma, alpha = alpha)
  delta <- a$alpha / sqrt(1 + a$alpha^2)
  omega <- a$sigma / sqrt(1 - 2 / pi * delta^2)
  z <- (a$q - a$mu) / omega + delta * sqrt(2 / pi)
  # The tail on the side of `z` away from the centre
  is_lower <- z <= 0
  skew <- ifelse(is_lower, a$alpha, -a$alpha)
  z <- pmax(abs(z), 1e-12)
  # `1 + alpha^2` is `1 / sin(phi)^2` at the upper limit
  to <- log(asin(1 / sqrt(1 + skew^2)))
  from <- log(asin(1 / sqrt(1 + skew^2 + 80 / z^2)))
  half <- (to - from) / 2
  nodes <- gauss_legendre(64L)
  tail <- 0
  for (k in seq_along(nodes$x)) {
    phi <- exp(from + half * (1 + nodes$x[k]))
    tail <- tail + nodes$w[k] * phi * exp(-z^2 / (2 * sin(phi)^2))
  }
  tail <- tail * half / pi
  tail <- ifelse(skew < 0, 2 * stats::pnorm(-z) - tail, tail)
  p <- ifelse(is_lower == lower.tail, tail, 1 - tail)
  if (log.p) log(p) else p
}
