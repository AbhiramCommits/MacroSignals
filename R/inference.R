# Uncertainty for backtest results.

annual_sharpe <- function(x) mean(x) / stats::sd(x) * sqrt(252)

#' Row indices for circular block bootstrap resamples, one column per resample.
block_indices <- function(n, block, draws) {
  starts <- matrix(sample.int(n, ceiling(n / block) * draws, replace = TRUE),
                   ncol = draws)
  apply(starts, 2, function(s) {
    idx <- rep(s, each = block) + rep(seq_len(block) - 1L, times = length(s))
    ((idx - 1L) %% n + 1L)[seq_len(n)]
  })
}

#' Annualised Sharpe ratio with a percentile block-bootstrap interval.
#'
#' Blocks keep the short-range dependence of daily returns. With `versus`, the
#' result is the Sharpe difference x - versus; both series are resampled on the
#' same days, so what they share cancels out.
sharpe_interval <- function(x, versus = NULL, level = 0.95, block = 21L,
                            draws = 2000L, seed = 1L) {
  if (!is.null(versus) && length(versus) != length(x)) {
    stop("Paired series must have equal length.", call. = FALSE)
  }
  set.seed(seed)
  idx <- block_indices(length(x), block, draws)
  resampled <- function(v) apply(idx, 2, function(i) annual_sharpe(v[i]))
  estimate <- annual_sharpe(x)
  boot <- resampled(x)
  if (!is.null(versus)) {
    estimate <- estimate - annual_sharpe(versus)
    boot <- boot - resampled(versus)
  }
  tail <- (1 - level) / 2
  q <- stats::quantile(boot, c(tail, 1 - tail), names = FALSE, na.rm = TRUE)
  data.frame(estimate = estimate, lower = q[[1]], upper = q[[2]])
}
