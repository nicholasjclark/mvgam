# Draws shared by test-factor-alignment.R and
# test-extra-factor-alignment.R.

# Draws of a three-factor model whose factors are reordered and
# flipped at random in every draw, as label switching leaves them.
switched_draws <- function(n_draws = 40L, n_series = 6L, n_time = 5L) {
  set.seed(1)
  truth <- cbind(c(2, 2, 2, 0, 0, 0), c(0, 0, 0, 1, 1, 0),
                 c(0, 0, 0, 0, 0, -0.5))
  ar_truth <- c(0.8, 0.1, 0.5)
  n_lv <- ncol(truth)
  chain <- list()
  for (s in seq_len(n_draws)) {
    order_s <- sample(n_lv)
    sign_s <- sample(c(-1, 1), n_lv, replace = TRUE)
    Z <- (truth + rnorm(length(truth), 0, 0.02))[, order_s] %*% diag(sign_s)
    lv <- matrix(rnorm(n_time * n_lv), n_time)[, order_s] %*% diag(sign_s)
    chain[[s]] <- c(
      stats::setNames(Z, sprintf("Z[%d,%d]", row(Z), col(Z))),
      stats::setNames(lv, sprintf("lv_trend[%d,%d]", row(lv), col(lv))),
      stats::setNames(ar_truth[order_s], sprintf("ar1_trend[%d]", 1:n_lv)),
      "lp__" = -s
    )
  }
  as.data.frame(do.call(rbind, chain), check.names = FALSE)
}

draw_arrays <- function(chain, n_series = 6L, n_time = 5L, n_lv = 3L) {
  pick <- function(stem, n) {
    cols <- sprintf("%s[%d,%d]", stem, rep(seq_len(n), n_lv),
                    rep(seq_len(n_lv), each = n))
    array(as.matrix(chain[cols]), c(nrow(chain), n, n_lv))
  }
  list(Z = pick("Z", n_series), lv = pick("lv_trend", n_time),
       ar = as.matrix(chain[sprintf("ar1_trend[%d]", seq_len(n_lv))]))
}


# The draws of `switched_draws()` after `n_warmup` warmup draws, as a
# fit that saved its warmup stores them. The warmup draws hold the
# highest log density and inflate the smallest factor a hundredfold.
# A reference set from them orders the factors differently.
with_warmup_draws <- function(chain, n_warmup = 10L) {
  warm <- chain[seq_len(n_warmup), ]
  for (s in seq_len(n_warmup)) {
    k <- which.max(abs(unlist(warm[s, sprintf("Z[6,%d]", 1:3)])))
    cols <- sprintf("Z[%d,%d]", 1:6, k)
    warm[s, cols] <- warm[s, cols] * 100
  }
  warm$lp__ <- 100
  rbind(warm, chain)
}
