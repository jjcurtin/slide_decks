# Power analysis by simulation: 2 x 2 factorial, test of the interaction
# (parallel with foreach)
#
# Modeled on power_two_group.R
#   - Two crossed factors (x1, x2), each with two levels; equal n in all 4 cells
#   - Quantitative Y; linear model assumptions met
#   - Analysis: lm(y ~ x1 * x2); hypothesis tested by the x1:x2 coefficient
#
# The effect is specified as four cell means (plus a residual SD). These are
# converted to regression coefficients (b0 - b3) using centered coding
# (-0.5, 0.5) for both factors.
#
# Simulates both power (b3 implied by the cell means) and the false positive
# rate (b3 = 0, main effects unchanged) across several sample sizes. Runs in
# parallel with foreach. The PSOCK cluster backend works on Windows, macOS,
# and Linux.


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

# Cell means: M_ij is the mean for x1 = level i and x2 = level j
# Example is an attenuation pattern: the effect of x1 is 10 when x2 = 0 but
# only 5 when x2 = 1 (an interaction of -5, or 0.5 SD)
M_00 <- 100
M_10 <- 110
M_01 <- 100
M_11 <- 105

SD <- 10                  # residual SD (same in all cells)
N <- c(200, 400, 600, 800)  # total sample sizes (must be divisible by 4)
ALPHA <- .05

SEED_POWER <- 28917
SEED_FPR <- 6502

ROWS_PER_JOB <- 250       # rows of the control file sent to a worker at once

# Rerun the simulations?
#   TRUE  = run the simulation and write over any existing csv
#   FALSE = load the existing csv (runs the simulation anyway if no csv exists)
RERUN_POWER <- FALSE
RERUN_FPR <- FALSE

# results are saved in the same folder as this script
# this.path::this.dir() returns the folder containing this script
file_power <- file.path(this.path::this.dir(), "power_2x2_interaction_power.csv")
file_fpr <- file.path(this.path::this.dir(), "power_2x2_interaction_fpr.csv")

# confirms that sample sizes (from N) are divisible by 4 for equal cells
stopifnot(all(N %% 4 == 0))


# Coefficients implied by the cell means ---------------------------------------
# With centered coding (x1, x2 = -0.5 or 0.5):
#   b0 = grand mean (mean of the four cells)
#   b1 = main effect of x1 (difference between its marginal means)
#   b2 = main effect of x2 (difference between its marginal means)
#   b3 = interaction (difference in differences): the effect of x1 when x2 = 1
#        minus the effect of x1 when x2 = 0

B0 <- (M_00 + M_10 + M_01 + M_11) / 4
B1 <- (M_10 + M_11) / 2 - (M_00 + M_01) / 2
B2 <- (M_01 + M_11) / 2 - (M_00 + M_10) / 2
B3 <- (M_11 - M_01) - (M_10 - M_00)

# Standardized interaction: b3 in SD units (comparable to Cohen's d in the
# two group example). Cohen's f for the interaction (as used by G*Power) is
# |b3| / (4 * SD)
tibble(b0 = B0, b1 = B1, b2 = B2, b3 = B3,
       b3_sd_units = B3 / SD,
       cohens_f = abs(B3) / (4 * SD))


# Functions --------------------------------------------------------------------
# Coefficients, sd, and alpha are passed as arguments (rather than read as
# globals) so the functions work on the parallel workers, which do not share
# our environment

# Data generating process
get_data <- function(n, b0, b1, b2, b3, sd) {

  # make X1 and X2 with centered coding; cycling through the four cells gives
  # equal n per cell when n is divisible by 4
  x1 <- rep(c(-0.5, 0.5), length.out = n)
  x2 <- rep(c(-0.5, -0.5, 0.5, 0.5), length.out = n)

  # make Y
  # y = b0 + b1*x1 + b2*x2 + b3*x1*x2 + e
  y <- b0 + b1 * x1 + b2 * x2 + b3 * x1 * x2 + rnorm(n = n, mean = 0, sd = sd)
  tibble(x1 = x1, x2 = x2, y = y)
}

# Analysis model
fit_lm <- function(data) {
  lm(y ~ x1 * x2, data = data)
}

# Extract parameter estimate, p-value, and significance decision for x1:x2
extract_lm <- function(model, alpha) {
  results <- summary(model)
  b <- results$coefficients["x1:x2", "Estimate"]
  p <- results$coefficients["x1:x2", "Pr(>|t|)"]
  sig <- if_else(p < alpha, 1, 0)
  tibble(b, p, sig)
}


# Quick test of the functions ---------------------------------------------------

# With a very large n, the sample cell means should match M_00 - M_11
d <- get_data(n = 40000, b0 = B0, b1 = B1, b2 = B2, b3 = B3, sd = SD)
d |>
  summarise(mean_y = mean(y), n = n(), .by = c(x1, x2))

# One simulated data set at a realistic n
d <- get_data(n = 200, b0 = B0, b1 = B1, b2 = B2, b3 = B3, sd = SD)
m <- fit_lm(d)
extract_lm(m, alpha = ALPHA)


# Control file -----------------------------------------------------------------
# One row per simulation; each row is assigned to a job (batch of rows)

sims <- expand_grid(b3 = B3, n = N, n_sim = 1:N_SIMS) |>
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
      d <- get_data(n = sims_j$n[k], b0 = B0, b1 = B1, b2 = B2,
                    b3 = sims_j$b3[k], sd = SD)
      m <- fit_lm(d)
      out[[k]] <- extract_lm(m, alpha = ALPHA)
    }
    bind_rows(out)
  }

  sims_power <- sims |>
    bind_cols(results |> select(model_b3 = b, model_p = p, model_sig = sig))

  sims_power |> write_csv(file_power)
} else {
  message("Loading saved power results from ", file_power)
  sims_power <- read_csv(file_power, show_col_types = FALSE)
}


# Simulate false positive rate -------------------------------------------------
# Same as above but with b3 = 0. The main effects (b1, b2) are kept so the null
# describes a realistic world with main effects but no interaction. (Because
# b0 - b2 are in the analysis model, their values do not change the test of b3)

if (run_fpr) {
  message("Running false positive rate simulation")

  set.seed(SEED_FPR)
  results <- foreach(j = sort(unique(sims$job)),
                     .combine = bind_rows,
                     .packages = c("dplyr", "tibble")) %dorng% {

    sims_j <- filter(sims, job == j)

    out <- vector("list", nrow(sims_j))
    for (k in seq_len(nrow(sims_j))) {
      d <- get_data(n = sims_j$n[k], b0 = B0, b1 = B1, b2 = B2,
                    b3 = 0, sd = SD)  # NOTE b3 = 0!
      m <- fit_lm(d)
      out[[k]] <- extract_lm(m, alpha = ALPHA)
    }
    bind_rows(out)
  }

  sims_fpr <- sims |>
    mutate(b3 = 0) |>  # record the true b3 used for these simulations
    bind_cols(results |> select(null_b3 = b, null_p = p, null_sig = sig))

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
# mean_b3 should be close to B3 if the estimate of b3 is unbiased

results_power <- sims_power |>
  summarise(power = mean(model_sig),
            power_se = sqrt(power * (1 - power) / n()),
            mean_b3 = mean(model_b3),
            .by = n)

results_power

results_power |>
  ggplot(aes(x = n, y = power)) +
  geom_line() +
  geom_point() +
  geom_errorbar(aes(ymin = power - 1.96 * power_se,
                    ymax = power + 1.96 * power_se),
                width = 15) +
  geom_hline(yintercept = .80, linetype = "dashed") +
  labs(x = "Sample size (n)", y = "Power (± 95% Monte Carlo CI)") +
  theme_minimal()


# False positive rate ----------------------------------------------------------
# fpr should be close to ALPHA; mean_b3 should be close to 0
# fpr_se is the Monte Carlo SE. Use it to judge whether fpr really differs
# from ALPHA or only differs because of simulation noise

results_fpr <- sims_fpr |>
  summarise(fpr = mean(null_sig),
            fpr_se = sqrt(fpr * (1 - fpr) / n()),
            mean_b3 = mean(null_b3),
            .by = n)

results_fpr

results_fpr |>
  ggplot(aes(x = n, y = fpr)) +
  geom_line() +
  geom_point() +
  geom_errorbar(aes(ymin = fpr - 1.96 * fpr_se,
                    ymax = fpr + 1.96 * fpr_se),
                width = 15) +
  geom_hline(yintercept = ALPHA, linetype = "dashed") +
  labs(x = "Sample size (n)", y = "False Positive Rate (± 95% Monte Carlo CI)") +
  ylim(0, .15) +
  theme_minimal()
