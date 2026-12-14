# Design check with {cbcTools} (course Day 1, 01-2_conjoints-design) ---------
#
# The course builds designs with cbc_design() and checks them with
# cbc_inspect() and cbc_power(). Our design is made by make_design.R instead,
# because cbc_design() cannot keep importance, budget and framing the SAME for
# both panels in a task (it draws every attribute per alternative). So here we
# take our existing design.csv and run the course's checks on it:
#
#   1. Balance  : cbcTools' balance score per attribute
#   2. Overlap  : share of tasks where both panels show the same level
#   3. D-error  : cbcTools' D-error, for our design and two alternatives
#   4. Power    : cbc_power() on choices simulated from our design
#
# Priors (assumed utilities) follow the hypothesis directions in the protocol;
# the sizes are assumptions, not estimates.
#
# Packages:
# install.packages(c("dplyr", "tidyr", "readr", "here", "cbcTools"))

library(dplyr)
library(tidyr)
library(readr)
library(here)
library(cbcTools)

set.seed(2026)
design <- read_csv(here("data", "design.csv"), show_col_types = FALSE)

# Same coding as analysis_marketing.R -----------------------------------------

to_long <- function(des) {
  base <- des |>
    mutate(obsID = as.integer(factor(paste(respID, qID))),
           frame_loss = as.integer(frame == "loss"))
  bind_rows(
    base |> mutate(altID = 1L, asc = 1L, price_k = prob_cost / 1000,
                   bias = 0, scope = "none", left = as.integer(prob_left)),
    base |> mutate(altID = 2L, asc = 0L, price_k = nwp_cost / 1000,
                   bias = nwp_bias, scope = nwp_scope,
                   left = as.integer(!prob_left))
  ) |>
    arrange(obsID, altID) |>
    mutate(
      bias5 = as.integer(bias == 5), bias10 = as.integer(bias == 10),
      bias30 = as.integer(bias == 30),
      `scope1/10` = as.integer(scope == "1/10"), `scope1/5` = as.integer(scope == "1/5"),
      `scope1/2` = as.integer(scope == "1/2"), scopeall = as.integer(scope == "all"),
      asc_decisive = asc * (importance == "decisive"),
      asc_b300 = asc * (budget == 300000), asc_b500 = asc * (budget == 500000),
      asc_loss = asc * frame_loss
    )
}

pars <- c("price_k", "bias5", "bias10", "bias30", "scope1/10", "scope1/5",
          "scope1/2", "scopeall", "left", "asc", "asc_decisive", "asc_b300",
          "asc_b500", "asc_loss")

priors <- c(price_k = -0.05, bias5 = -0.3, bias10 = -0.6, bias30 = -0.9,
            `scope1/10` = -0.1, `scope1/5` = -0.2, `scope1/2` = -0.4,
            scopeall = -0.6, left = 0, asc = 0.2, asc_decisive = 0.4,
            asc_b300 = 0.2, asc_b500 = 0.3, asc_loss = 0.1)

long <- to_long(design)

# 1. Balance (cbcTools' score: 1 = every level equally often) -----------------

counts <- list(
  importance = table(design$importance),
  budget     = table(design$budget),
  prob_cost  = table(design$prob_cost),
  nwp_bias   = table(design$nwp_bias),
  nwp_scope  = table(design$nwp_scope[design$nwp_bias > 0]),
  frame      = table(design$frame[design$prob_cost > design$nwp_cost]),
  prob_left  = table(design$prob_left)
)
balance <- cbcTools:::calculate_balance_metrics(counts)
cat("\n== 1. Balance score per attribute ==\n")
print(round(sapply(balance, function(x) x$balance_score), 3))

# 2. Overlap (both panels show the same level in a task) ----------------------

cat("\n== 2. Overlap: share of tasks where both panels have the same level ==\n")
print(round(c(
  cost  = mean(design$prob_cost == design$nwp_cost),
  bias  = mean(design$nwp_bias == 0),
  both  = mean(design$prob_cost == design$nwp_cost & design$nwp_bias == 0)
), 3))

# 3. D-error (cbcTools formula; lower = more information) ---------------------

d_error <- function(lg, b = NULL) {
  X <- as.matrix(lg[, pars])
  X_list <- lapply(split(seq_len(nrow(X)), lg$obsID), function(i) X[i, , drop = FALSE])
  p <- if (is.null(b)) rep(0.5, nrow(X)) else {
    v <- exp(drop(X %*% b[pars]))
    v / ave(v, lg$obsID, FUN = sum)
  }
  cbcTools:::compute_d_error(X_list, p, lg$obsID)
}

# Alternative designs drawn the same way, for comparison
draw_design <- function(p_equal, n = 1000, n_q = 6) {
  m <- n * n_q
  tibble(
    respID = rep(seq_len(n), each = n_q), qID = rep(seq_len(n_q), n),
    importance = sample(c("exploratory", "decisive"), m, TRUE),
    budget = sample(c(100000, 300000, 500000), m, TRUE),
    prob_cost = sample(c(4000, 8000, 20000, 40000), m, TRUE,
                       prob = c(p_equal, rep((1 - p_equal) / 3, 3))),
    nwp_cost = 4000,
    nwp_bias = sample(c(0, 5, 10, 30), m, TRUE,
                      prob = c(p_equal, rep((1 - p_equal) / 3, 3))),
    prob_left = sample(c(TRUE, FALSE), m, TRUE)
  ) |>
    mutate(
      nwp_scope = if_else(nwp_bias == 0, "none",
                          sample(c("1/20", "1/10", "1/5", "1/2", "all"), m, TRUE)),
      frame = if_else(prob_cost == nwp_cost, "no_impact",
                      sample(c("savings", "loss"), m, TRUE))
    )
}

alt_uniform <- to_long(draw_design(0.25))
alt_rare    <- to_long(draw_design(0.05))

cat("\n== 3. D-error for 1,000 blocks x 6 tasks (lower is better) ==\n")
print(tibble(
  design = c("Ours (10/30/30/30)", "Uniform (25/25/25/25)", "Rarer equal/unbiased (5/32/32/32)"),
  d_error_null   = c(d_error(long), d_error(alt_uniform), d_error(alt_rare)),
  d_error_priors = c(d_error(long, priors), d_error(alt_uniform, priors), d_error(alt_rare, priors))
) |> mutate(across(where(is.numeric), ~ round(.x * 1000, 4))))
cat("(values x 1000; compare designs with each other only)\n")

# 4. Power with cbc_power() -----------------------------------------------------
# Simulate choices for 400 respondents from our blocks, using the priors, and
# run cbc_power(), which refits the model at increasing sample sizes.
# cbc_power()'s own "power" column is computed from one dataset's estimate
# (observed power), which overstates power for small effects. So the whole
# thing is repeated n_sims times and power is taken as the share of
# simulations in which the coefficient is significant (empirical power).

simulate_choices <- function(sim_resp = 400) {
  sim <- tibble(respID_new = seq_len(sim_resp),
                respID = sample(unique(design$respID), sim_resp)) |>
    left_join(design, by = "respID", relationship = "many-to-many") |>
    mutate(respID = respID_new) |>
    select(-respID_new) |>
    to_long()
  v <- drop(as.matrix(sim[, pars]) %*% priors[pars])
  sim <- sim |>
    mutate(u = v + -log(-log(runif(n())))) |>
    group_by(obsID) |>
    mutate(choice = as.integer(u == max(u))) |>
    ungroup() |>
    arrange(respID, qID, altID) |>
    mutate(obsID = as.integer(factor(paste(sprintf("%04d", respID), qID))))
  names(sim) <- make.names(names(sim))
  sim
}

pars_ok <- make.names(pars)
n_sims <- 100
runs <- lapply(seq_len(n_sims), function(i) {
  pw <- suppressMessages(cbc_power(simulate_choices(), outcome = "choice",
                                   obsID = "obsID", pars = pars_ok, n_breaks = 8,
                                   n_q = 6, panelID = "respID", n_cores = 2))
  pw$power_summary |> mutate(sim = i)
})

power_avg <- bind_rows(runs) |>
  group_by(sample_size, parameter) |>
  summarise(power = mean(abs(estimate / std_error) > qnorm(0.975)),
            .groups = "drop")

cat("\n== 4. Power by number of respondents (alpha = 0.05;", n_sims, "simulations) ==\n")
cat("Assumed utilities:\n"); print(priors)
print(power_avg |>
        mutate(power = round(power, 2)) |>
        pivot_wider(names_from = sample_size, values_from = power),
      n = Inf, width = Inf)
