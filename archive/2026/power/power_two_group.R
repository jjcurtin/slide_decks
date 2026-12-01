# Power analysis by simulation: two group design (parallel with foreach)
#
# Based on Example 1 in power.qmd
#   - Two groups (x = 0, 1) with equal n
#   - Quantitative Y; linear model assumptions met
#   - Analysis: lm(y ~ x); hypothesis tested by the coefficient for x
#
# Simulates both power (b = B) and the false positive rate (b = 0) across
# several sample sizes. Runs in parallel with foreach. The PSOCK cluster
# backend works on Windows, macOS, and Linux.


# Setup ------------------------------------------------------------------------

library(tidyverse)
library(foreach)
library(doParallel)
library(doRNG)

options(scipen = 999) # turns off scientific notation


# Settings ---------------------------------------------------------------------
# Edit this block for your own study

N_SIMS <- 1000            # simulations per n; use >= 10,000 for final results
B <- 5                    # effect of x (mean difference between groups)
SD <- 10                  # residual SD; B / SD = Cohen's d (here 0.5)
N <- c(40, 80, 120, 160)  # total sample sizes (must be even for equal groups)
ALPHA <- .05

SEED_POWER <- 12345
SEED_FPR <- 7284

ROWS_PER_JOB <- 250       # rows of the control file sent to a worker at once

# data files are saved to ~/tmp
file_results <- file.path(path.expand("~"), "tmp", "power_two_group.csv")

stopifnot(all(N %% 2 == 0))


# Functions --------------------------------------------------------------------
# sd and alpha are passed as arguments (rather than read as globals) so the
# functions work on the parallel workers, which do not share our environment

# Data generating process
get_data <- function(n, b, sd) {

  # make X
  x <- rep(c(0, 1), length.out = n)

  # make Y
  # y = b0 + b1*x + e
  y <- 100 + b * x + rnorm(n = n, mean = 0, sd = sd)
  tibble(x = x, y = y)
}

# Analysis model
fit_lm <- function(data) {
  lm(y ~ x, data = data)
}

# Extract parameter estimate, p-value, and significance decision for x
extract_lm <- function(model, alpha) {
  results <- summary(model)
  b <- results$coefficients["x", "Estimate"]
  p <- results$coefficients["x", "Pr(>|t|)"]
  sig <- if_else(p < alpha, 1, 0)
  tibble(b, p, sig)
}

# Quick test of the functions on one simulated data set
d <- get_data(n = 10, b = B, sd = SD)
d
m <- fit_lm(d)
extract_lm(m, alpha = ALPHA)


# Control file -----------------------------------------------------------------
# One row per simulation; each row is assigned to a job (batch of rows)

sims <- expand_grid(b = B, n = N, n_sim = 1:N_SIMS) |>
  mutate(job = (row_number() - 1) %/% ROWS_PER_JOB + 1)

nrow(sims)
n_distinct(sims$job)


# Parallel backend -------------------------------------------------------------
# PSOCK clusters work on all OSs (FORK clusters do not work on Windows)
# Leave one core free

n_cores <- max(1, parallel::detectCores() - 1)
cl <- parallel::makeCluster(n_cores, type = "PSOCK")
registerDoParallel(cl)


# Simulate power ---------------------------------------------------------------
# Outer foreach runs jobs in parallel; inner for loop runs a job's rows serially
# %dorng% (doRNG) gives reproducible random numbers across workers

set.seed(SEED_POWER)
sims_power <- foreach(j = sort(unique(sims$job)),
                      .combine = bind_rows,
                      .packages = c("dplyr", "tibble")) %dorng% {

  sims_j <- filter(sims, job == j)

  out <- vector("list", nrow(sims_j))
  for (k in seq_len(nrow(sims_j))) {
    d <- get_data(n = sims_j$n[k], b = sims_j$b[k], sd = SD)
    m <- fit_lm(d)
    out[[k]] <- extract_lm(m, alpha = ALPHA)
  }
  bind_rows(out)
}


# Simulate false positive rate -------------------------------------------------
# Same as above but with b = 0

set.seed(SEED_FPR)
sims_fpr <- foreach(j = sort(unique(sims$job)),
                    .combine = bind_rows,
                    .packages = c("dplyr", "tibble")) %dorng% {

  sims_j <- filter(sims, job == j)

  out <- vector("list", nrow(sims_j))
  for (k in seq_len(nrow(sims_j))) {
    d <- get_data(n = sims_j$n[k], b = 0, sd = SD)  # NOTE b = 0!
    m <- fit_lm(d)
    out[[k]] <- extract_lm(m, alpha = ALPHA)
  }
  bind_rows(out)
}

# Always release the workers when finished
parallel::stopCluster(cl)


# Combine and save -------------------------------------------------------------
# Rows align with sims because jobs are combined in order and each job
# returns its rows in control-file order

sims <- sims |>
  bind_cols(sims_power |> select(model_b = b, model_p = p, model_sig = sig)) |>
  bind_cols(sims_fpr |> select(null_b = b, null_p = p, null_sig = sig))

sims |> write_csv(file_results)


# Power ------------------------------------------------------------------------
# power_se is the Monte Carlo SE: how precisely N_SIMS simulations estimate
# power. If it is too large for your purposes, increase N_SIMS.
# mean_b should be close to B if the estimate of b is unbiased

results_power <- sims |>
  summarise(power = mean(model_sig),
            power_se = sqrt(power * (1 - power) / n()),
            mean_b = mean(model_b),
            .by = n)

results_power

results_power |>
  ggplot(aes(x = n, y = power)) +
  geom_line() +
  geom_point() +
  geom_errorbar(aes(ymin = power - 1.96 * power_se,
                    ymax = power + 1.96 * power_se),
                width = 3) +
  geom_hline(yintercept = .80, linetype = "dashed") +
  labs(x = "Sample size (n)", y = "Power (± 95% Monte Carlo CI)") +
  theme_minimal()


# False positive rate ----------------------------------------------------------
# fpr should be close to ALPHA; mean_b should be close to 0

results_fpr <- sims |>
  summarise(fpr = mean(null_sig),
            mean_b = mean(null_b),
            .by = n)

results_fpr

results_fpr |>
  ggplot(aes(x = n, y = fpr)) +
  geom_line() +
  geom_point() +
  geom_hline(yintercept = ALPHA, linetype = "dashed") +
  labs(x = "Sample size (n)", y = "False Positive Rate") +
  ylim(0, .15) +
  theme_minimal()
