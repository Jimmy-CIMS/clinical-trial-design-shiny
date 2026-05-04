# Power calculation for two-proportion z-test
power_two_prop <- function(p1, p2, n, alpha = 0.05, two_sided = TRUE) {
  z_alpha <- if (two_sided) qnorm(1 - alpha / 2) else qnorm(1 - alpha)
  p_bar <- (p1 + p2) / 2
  se_null <- sqrt(2 * p_bar * (1 - p_bar) / n)
  se_alt  <- sqrt((p1 * (1 - p1) + p2 * (1 - p2)) / n)
  ncp <- abs(p1 - p2) / se_alt
  if (two_sided) {
    pnorm(qnorm(alpha / 2, lower.tail = TRUE) + ncp) +
      pnorm(qnorm(1 - alpha / 2) - ncp, lower.tail = FALSE)
  } else {
    pnorm(z_alpha - ncp, lower.tail = FALSE)
  }
}

# Sample size for two-proportion z-test
n_two_prop <- function(p1, p2, alpha = 0.05, power = 0.80, two_sided = TRUE) {
  z_alpha <- if (two_sided) qnorm(1 - alpha / 2) else qnorm(1 - alpha)
  z_beta  <- qnorm(power)
  p_bar   <- (p1 + p2) / 2
  ceiling(
    (z_alpha * sqrt(2 * p_bar * (1 - p_bar)) + z_beta * sqrt(p1 * (1 - p1) + p2 * (1 - p2)))^2 /
      (p1 - p2)^2
  )
}

# Sample size for two-sample t-test
n_two_mean <- function(delta, sd, alpha = 0.05, power = 0.80, two_sided = TRUE) {
  z_alpha <- if (two_sided) qnorm(1 - alpha / 2) else qnorm(1 - alpha)
  z_beta  <- qnorm(power)
  ceiling(2 * ((z_alpha + z_beta) * sd / delta)^2)
}

# Power for two-sample t-test
power_two_mean <- function(delta, sd, n, alpha = 0.05, two_sided = TRUE) {
  z_alpha <- if (two_sided) qnorm(1 - alpha / 2) else qnorm(1 - alpha)
  ncp <- abs(delta) / (sd * sqrt(2 / n))
  if (two_sided) {
    pnorm(z_alpha - ncp, lower.tail = FALSE) + pnorm(-z_alpha - ncp)
  } else {
    pnorm(z_alpha - ncp, lower.tail = FALSE)
  }
}

# Generate block randomization schedule
block_randomize <- function(n, block_size = 4, ratio = c(1, 1), seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  arms <- length(ratio)
  arm_labels <- LETTERS[seq_len(arms)]
  n_blocks <- ceiling(n / block_size)
  schedule <- character(0)
  for (i in seq_len(n_blocks)) {
    block <- rep(arm_labels, times = ratio * (block_size / sum(ratio)))
    schedule <- c(schedule, sample(block))
  }
  schedule[seq_len(n)]
}
