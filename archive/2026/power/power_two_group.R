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
# package this.path is also used and should be installed on computer.  Function
# is called by namespace - this.path::this.dir()

options(scipen = 999) # turns off scientific notation


# Settings ---------------------------------------------------------------------
# Edit this block for your own study

# simulations per n; you may want to use >= 10,000 for final results
# consider the monte carlo SE to see if you have adequate precision in your power
# estimate at your selected value for N_SIMS
N_SIMS <- 1000            

B <- 5                    # effect of x (mean difference between groups)
SD <- 10                  # residual SD; B / SD = Cohen's d (here 0.5)
N <- c(40, 80, 120, 160)  # total sample sizes (must be even for equal groups)
ALPHA <- .05

SEED_POWER <- 12345
SEED_FPR <- 7284

ROWS_PER_JOB <- 250       # rows of the control file sent to a worker at once

# Rerun the simulations?
#   TRUE  = run the simulation and write over any existing csv
#   FALSE = load the existing csv (runs the simulation anyway if no csv exists)
RERUN_POWER <- FALSE
RERUN_FPR <- FALSE

# results are saved in the same folder as this script
# this.path::this.dir() returns the folder containing this script
file_power <- file.path(this.path::this.dir(), "power_two_group_power.csv")
file_fpr <- file.path(this.path::this.dir(), "power_two_group_fpr.csv")

# confirms that sample sizes (from N) are even for equal groups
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


# Quick test of the functions on one simulated data set ------------------------
d <- get_data(n = 10, b = B, sd = SD)
d
m <- fit_lm(d)
extract_lm(m, alpha = ALPHA)


# Control file -----------------------------------------------------------------
# One row per simulation; each row is assigned to a job (batch of rows)

sims <- expand_grid(b = B, n = N, n_sim = 1:N_SIMS) |>
  mutate(job = (row_number() - 1) %/% ROWS_PER_JOB + 1)

# confirm it looks right
nrow(sims)
n_distinct(sims$job)


# Decide which simulations to run ----------------------------------------------
# Run a simulation if you asked to rerun it OR if its csv does not exist yet

run_power <- RERUN_POWER || !file.exists(file_power)
run_fpr <- RERUN_FPR || !file.exists(file_fpr)


# Parallel backend -------------------------------------------------------------
# Only needed if at least one simulation will run
# PSOCK clusters work on all OSs (FORK clusters do not work on Windows)
# Leave one core free

if (run_power || run_fpr) {
  n_cores <- max(1, parallel::detectCores() - 1)
  cl <- parallel::makeCluster(n_cores, type = "PSOCK")
  registerDoParallel(cl)
}


# Simulate power ---------------------------------------------------------------
# Outer foreach runs jobs in parallel; inner for loop runs a job's rows serially
# %dorng% (doRNG) gives reproducible random numbers across workers
# Rows of the results align with sims because jobs are combined in order and
# each job returns its rows in control-file order

if (run_power) {
  message("Running power simulation")

  set.seed(SEED_POWER)
  results <- foreach(j = sort(unique(sims$job)),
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

  sims_power <- sims |>
    bind_cols(results |> select(model_b = b, model_p = p, model_sig = sig))

  sims_power |> write_csv(file_power)
} else {
  message("Loading saved power results from ", file_power)
  sims_power <- read_csv(file_power, show_col_types = FALSE)
}


# Simulate false positive rate -------------------------------------------------
# Same as above but with b = 0

if (run_fpr) {
  message("Running false positive rate simulation")

  set.seed(SEED_FPR)
  results <- foreach(j = sort(unique(sims$job)),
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

  sims_fpr <- sims |>
    mutate(b = 0) |>  # record the true b used for these simulations
    bind_cols(results |> select(null_b = b, null_p = p, null_sig = sig))

  sims_fpr |> write_csv(file_fpr)
} else {
  message("Loading saved false positive rate results from ", file_fpr)
  sims_fpr <- read_csv(file_fpr, show_col_types = FALSE)
}

# Always release the workers when finished
if (run_power || run_fpr) {
  parallel::stopCluster(cl)
}


# Power ------------------------------------------------------------------------
# power_se is the Monte Carlo SE: how precisely N_SIMS simulations estimate
# power. If it is too large for your purposes, increase N_SIMS.
# mean_b should be close to B if the estimate of b is unbiased

results_power <- sims_power |>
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
# fpr_se is the Monte Carlo SE. Use it to judge whether fpr really differs
# from ALPHA or only differs because of simulation noise

results_fpr <- sims_fpr |>
  summarise(fpr = mean(null_sig),
            fpr_se = sqrt(fpr * (1 - fpr) / n()),
            mean_b = mean(null_b),
            .by = n)

results_fpr

results_fpr |>
  ggplot(aes(x = n, y = fpr)) +
  geom_line() +
  geom_point() +
  geom_errorbar(aes(ymin = fpr - 1.96 * fpr_se,
                    ymax = fpr + 1.96 * fpr_se),
                width = 3) +
  geom_hline(yintercept = ALPHA, linetype = "dashed") +
  labs(x = "Sample size (n)", y = "False Positive Rate (± 95% Monte Carlo CI)") +
  ylim(0, .15) +
  theme_minimal()
