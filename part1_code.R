rm(list = ls())

set.seed(123)

f <- function(x) {
  0.5 * exp(-abs(x))
}

log_f <- function(x) {
  log(0.5) - abs(x)
}

random_walk_metropolis <- function(N, s, x0 = 0) {
  if (N <= 0) stop("N must be positive.")
  if (s <= 0) stop("s must be positive.")
  
  x <- numeric(N + 1)
  x[1] <- x0
  accepted <- 0L
  
  for (i in 2:(N + 1)) {
    x_star <- rnorm(1, mean = x[i - 1], sd = s)
    
    log_r <- log_f(x_star) - log_f(x[i - 1])
    log_u <- log(runif(1))
    
    if (log_u < log_r) {
      x[i] <- x_star
      accepted <- accepted + 1L
    } else {
      x[i] <- x[i - 1]
    }
  }
  
  list(
    full_chain = x,               
    samples = x[-1],              
    acceptance_rate = accepted / N,
    accepted = accepted
  )
}

compute_R_hat <- function(N, s, J, x0_values = NULL) {
  if (J <= 1) stop("J must be at least 2.")
  
  if (is.null(x0_values)) {
    x0_values <- seq(-10, 10, length.out = J)
  }
  
  if (length(x0_values) != J) {
    stop("Length of x0_values must be equal to J.")
  }
  
  chains <- matrix(NA_real_, nrow = N, ncol = J)
  acceptance_rates <- numeric(J)
  
  for (j in 1:J) {
    out <- random_walk_metropolis(N = N, s = s, x0 = x0_values[j])
    chains[, j] <- out$samples
    acceptance_rates[j] <- out$acceptance_rate
  }
  
  M_j <- colMeans(chains)
  
  V_j <- apply(chains, 2, function(z) mean((z - mean(z))^2))
  
  W <- mean(V_j)
  
  M <- mean(M_j)
  
  B <- mean((M_j - M)^2)
  
  R_hat <- sqrt((B + W) / W)
  
  list(
    R_hat = R_hat,
    chains = chains,
    M_j = M_j,
    V_j = V_j,
    W = W,
    M = M,
    B = B,
    acceptance_rates = acceptance_rates
  )
}

cat("========================================\n")
cat("Part 1(a): Random Walk Metropolis\n")
cat("========================================\n")

N_a <- 10000
s_a <- 1
x0_a <- 0

out_a <- random_walk_metropolis(N = N_a, s = s_a, x0 = x0_a)
samples_a <- out_a$samples

sample_mean_a <- mean(samples_a)
sample_sd_a <- sd(samples_a)

cat("N =", N_a, "\n")
cat("s =", s_a, "\n")
cat("Initial value x0 =", x0_a, "\n\n")

cat("Acceptance rate:", round(out_a$acceptance_rate, 4), "\n")
cat("Sample mean:", round(sample_mean_a, 4), "\n")
cat("Sample standard deviation:", round(sample_sd_a, 4), "\n\n")

cat("Theoretical mean:", 0, "\n")
cat("Theoretical standard deviation:", round(sqrt(2), 4), "\n\n")

png("part1a_hist_kde_true_density.png", width = 1000, height = 700)

hist(
  samples_a,
  breaks = 80,
  probability = TRUE,
  col = "lightblue",
  border = "white",
  main = "Part 1(a): Histogram, KDE, and True Density",
  xlab = "x",
  ylab = "Density",
  xlim = c(-8, 8)
)

lines(density(samples_a), col = "blue", lwd = 2)

x_grid <- seq(-8, 8, length.out = 1000)
lines(x_grid, f(x_grid), col = "red", lwd = 2, lty = 2)

legend(
  "topright",
  legend = c("Histogram", "Kernel Density Estimate", "True Density f(x)"),
  fill = c("lightblue", NA, NA),
  border = c("white", NA, NA),
  col = c(NA, "blue", "red"),
  lwd = c(NA, 2, 2),
  lty = c(NA, 1, 2),
  bty = "n"
)

dev.off()

png("part1a_trace_plot.png", width = 1000, height = 500)

plot(
  1:N_a, samples_a,
  type = "l",
  col = "grey40",
  lwd = 1,
  main = "Part 1(a): Trace Plot of MCMC Samples",
  xlab = "Iteration",
  ylab = "x"
)
abline(h = 0, col = "red", lty = 2)

dev.off()

cat("Saved plots:\n")
cat("- part1a_hist_kde_true_density.png\n")
cat("- part1a_trace_plot.png\n\n")

cat("========================================\n")
cat("Part 1(b): Convergence Diagnostic\n")
cat("========================================\n")

set.seed(42)

N_b <- 2000
s_b <- 0.001
J_b <- 4
x0_values_b <- seq(-10, 10, length.out = J_b)

out_b_single <- compute_R_hat(
  N = N_b,
  s = s_b,
  J = J_b,
  x0_values = x0_values_b
)

cat("Single calculation:\n")
cat("N =", N_b, ", s =", s_b, ", J =", J_b, "\n")
cat("Initial values:", paste(round(x0_values_b, 4), collapse = ", "), "\n\n")

cat("Acceptance rates by chain:\n")
print(round(out_b_single$acceptance_rates, 4))

cat("\nChain means M_j:\n")
print(round(out_b_single$M_j, 6))

cat("\nWithin-chain variances V_j:\n")
print(round(out_b_single$V_j, 6))

cat("\nW =", round(out_b_single$W, 6), "\n")
cat("M =", round(out_b_single$M, 6), "\n")
cat("B =", round(out_b_single$B, 6), "\n")
cat("R-hat =", round(out_b_single$R_hat, 6), "\n")

if (out_b_single$R_hat < 1.05) {
  cat("Interpretation: R-hat is below 1.05, suggesting acceptable convergence.\n\n")
} else {
  cat("Interpretation: R-hat is above 1.05, suggesting poor convergence.\n\n")
}

set.seed(42)

s_grid <- seq(0.001, 1, length.out = 50)
R_hat_values <- numeric(length(s_grid))

for (k in seq_along(s_grid)) {
  temp <- compute_R_hat(
    N = N_b,
    s = s_grid[k],
    J = J_b,
    x0_values = x0_values_b
  )
  R_hat_values[k] <- temp$R_hat
}

cat("Summary over the grid of s values:\n")
cat("Min R-hat:", round(min(R_hat_values), 6),
    "at s =", round(s_grid[which.min(R_hat_values)], 4), "\n")
cat("Max R-hat:", round(max(R_hat_values), 6),
    "at s =", round(s_grid[which.max(R_hat_values)], 4), "\n")
cat("Number of s values with R-hat < 1.05:",
    sum(R_hat_values < 1.05), "out of", length(R_hat_values), "\n\n")

png("part1b_Rhat_plot.png", width = 1000, height = 700)

plot(
  s_grid, R_hat_values,
  type = "b",
  pch = 16,
  col = "blue",
  main = expression(hat(R) ~ "over a grid of s values (N=2000, J=4)"),
  xlab = "s (proposal standard deviation)",
  ylab = expression(hat(R)),
  ylim = c(min(R_hat_values) * 0.98, max(R_hat_values) * 1.02)
)

abline(h = 1.05, col = "red", lty = 2, lwd = 2)
abline(h = 1.00, col = "darkgreen", lty = 3, lwd = 2)

legend(
  "topright",
  legend = c(expression(hat(R)), "Threshold = 1.05", "Ideal = 1"),
  col = c("blue", "red", "darkgreen"),
  lty = c(1, 2, 3),
  pch = c(16, NA, NA),
  lwd = c(1, 2, 2),
  bty = "n"
)

dev.off()

png("part1b_Rhat_plot_logscale.png", width = 1000, height = 700)

plot(
  s_grid, R_hat_values,
  type = "b",
  pch = 16,
  col = "blue",
  log = "y",
  main = expression(hat(R) ~ "over a grid of s values (log scale)"),
  xlab = "s (proposal standard deviation)",
  ylab = expression(hat(R))
)

abline(h = 1.05, col = "red", lty = 2, lwd = 2)
abline(h = 1.00, col = "darkgreen", lty = 3, lwd = 2)

legend(
  "topright",
  legend = c(expression(hat(R)), "Threshold = 1.05", "Ideal = 1"),
  col = c("blue", "red", "darkgreen"),
  lty = c(1, 2, 3),
  pch = c(16, NA, NA),
  lwd = c(1, 2, 2),
  bty = "n"
)

dev.off()

cat("Saved plots:\n")
cat("- part1b_Rhat_plot.png\n")
cat("- part1b_Rhat_plot_logscale.png\n\n")

cat("========================================\n")
cat("All Part 1 outputs completed.\n")
cat("========================================\n")