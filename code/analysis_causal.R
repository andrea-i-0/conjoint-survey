# CAUSAL-INFERENCE analysis (AMCEs, marginal means) ----------------------------------------------------------
#
# Conjoint experiment: probability vs. nonprobability online panel choice.
# Causal-inference estimands: marginal means (MMs) and AMCEs, with
# respondent-clustered standard errors, following the course approach
# ({marginaleffects}, Hainmueller et al. 2014, Leeper et al. 2020).
#
# Run order:
#   Part A (simulation) runs NOW, before fieldwork, using only data/design.csv.
#   Part B onwards runs on the real data (data/responses.csv exported from Supabase).
#
# Packages:
# install.packages(c("dplyr", "tidyr", "readr", "here", "marginaleffects", "sandwich", "mclogit"))
# Optional Bayesian model (B8): install.packages("brms")

library(dplyr)
library(tidyr)
library(readr)
library(here)
library(marginaleffects)

options(marginaleffects_safe = FALSE)

# Attribute levels (reference level first) ------------------------------------

lv <- list(
  importance = c("exploratory", "decisive"),
  budget     = c("100000", "300000", "500000"),
  bias       = c("5", "0", "10", "30"),               # reference: 5%
  scope      = c("none", "1/20", "1/10", "1/5", "1/2", "all"),
  cost       = c("8000", "4000", "20000", "40000"),   # reference: EUR 8,000
  frame      = c("no_impact", "savings", "loss"),
  prob_left  = c("TRUE", "FALSE")
)

# Turn design columns into analysis factors.
# Linked attributes are combined so the model never mixes impossible cells:
#   bias_scope = bias x proportion of biased variables (16 possible cells)
#   cost_frame = cost x funds framing (7 possible cells)
prep_attributes <- function(d) {
  d |>
    mutate(
      importance = factor(importance, lv$importance),
      budget     = factor(format(budget, scientific = FALSE, trim = TRUE), lv$budget),
      bias       = factor(as.character(nwp_bias), lv$bias),
      scope      = factor(nwp_scope, lv$scope),
      cost       = factor(format(prob_cost, scientific = FALSE, trim = TRUE), lv$cost),
      frame      = factor(frame, lv$frame),
      prob_left  = factor(as.character(prob_left), lv$prob_left),
      bias_scope = factor(paste(bias, scope, sep = "|")),
      cost_frame = factor(paste(cost, frame, sep = "|"))
    )
}

# Reference grid with EQUAL weights per level ---------------------------------
#
# Each importance, budget, cost and bias level gets equal weight.
# Proportion of biased variables: equal weights within bias > 0%.
# Funds framing: equal weights within cost > EUR 4,000.
# Panel position: equal weights.
# Only combinations that can occur are in the grid.

make_grid <- function(data) {
  w_bias <- bind_rows(
    tibble(bias = "0", scope = "none", w_b = 1 / 4),
    expand_grid(bias = c("5", "10", "30"), scope = lv$scope[-1]) |>
      mutate(w_b = (1 / 4) * (1 / 5))
  )
  w_cost <- bind_rows(
    tibble(cost = "4000", frame = "no_impact", w_c = 1 / 4),
    expand_grid(cost = c("8000", "20000", "40000"), frame = c("savings", "loss")) |>
      mutate(w_c = (1 / 4) * (1 / 2))
  )
  expand_grid(
    importance = lv$importance,
    budget     = lv$budget,
    prob_left  = lv$prob_left
  ) |>
    cross_join(w_bias) |>
    cross_join(w_cost) |>
    mutate(
      w = (1 / 2) * (1 / 3) * (1 / 2) * w_b * w_c,
      importance = factor(importance, lv$importance),
      budget     = factor(budget, lv$budget),
      bias       = factor(bias, lv$bias),
      scope      = factor(scope, lv$scope),
      cost       = factor(cost, lv$cost),
      frame      = factor(frame, lv$frame),
      prob_left  = factor(prob_left, lv$prob_left),
      bias_scope = factor(paste(bias, scope, sep = "|"), levels(data$bias_scope)),
      cost_frame = factor(paste(cost, frame, sep = "|"), levels(data$cost_frame)),
      session_id = data$session_id[1] # placeholder; not used by the model
    ) |>
    select(-w_b, -w_c)
}

# Main model (course Day 2, part 2): conditional logit --------------------------
#
# The course moves from the linear probability model (LPM) to a conditional
# logit, mclogit(choice | choice_id ~ ...), on long data. Each of our tasks has
# exactly two alternatives, so the conditional logit is the same model as a
# binary logit on one row per task: P(probability panel) = logistic(V_prob - V_nonprob).
# We fit it with glm(family = binomial), which gives identical estimates (checked
# against mclogit in Part A) and, unlike mclogit, lets {marginaleffects} use
# the equal-weights grid and respondent-clustered SEs.
# The LPM, the course's Day 2 part 1 model, is kept as a robustness check.
f_main <- ~ importance + budget + bias_scope + cost_frame + prob_left

fit_main <- function(d, outcome = "prob") {
  glm(update(f_main, as.formula(paste(outcome, "~ ."))), data = d, family = binomial)
}

# Estimate MMs and AMCEs for every attribute ----------------------------------
#
# MM   = weighted average prediction at each level of the attribute.
# AMCE = difference between a level's MM and the reference level's MM
#        (in an additive model this equals the AMCE).
# scope is estimated among bias > 0% only; frame among cost > EUR 4,000 only.

estimate_all <- function(model, data, cluster = ~session_id) {
  grid <- make_grid(data)
  sub <- list(
    importance = grid,
    budget     = grid,
    bias       = grid,
    scope      = filter(grid, bias != "0") |> mutate(scope = droplevels(scope)),
    cost       = grid,
    frame      = filter(grid, cost != "4000") |> mutate(frame = droplevels(frame))
  )
  mm <- lapply(names(sub), function(a) {
    avg_predictions(model, newdata = sub[[a]], by = a, wts = "w", vcov = cluster) |>
      as_tibble() |>
      transmute(attribute = a, level = as.character(.data[[a]]),
                estimate, std.error, conf.low, conf.high)
  }) |> bind_rows()
  amce <- lapply(names(sub), function(a) {
    avg_predictions(model, newdata = sub[[a]], by = a, wts = "w", vcov = cluster,
                    hypothesis = difference ~ reference) |>
      as_tibble() |>
      transmute(attribute = a, contrast = hypothesis,
                estimate, std.error, conf.low, conf.high, p.value)
  }) |> bind_rows()
  list(mm = mm, amce = amce)
}

# =============================================================================
# PART A: Simulation check (run before fieldwork)
# =============================================================================
# Simulates choices from the real design with assumed effects, then checks that
# the model recovers them and how precise the estimates are at N = 300 and 400.

simulate_choices <- function(n_resp, seed = 1) {
  set.seed(seed)
  design <- read_csv(here("data", "design.csv"), show_col_types = FALSE)
  blocks <- sample(unique(design$respID), n_resp, replace = TRUE)
  d <- tibble(session_id = seq_len(n_resp), respID = blocks) |>
    left_join(design, by = "respID", relationship = "many-to-many") |>
    prep_attributes()
  # Assumed true effects (probability scale), plus a respondent random intercept
  u <- rnorm(n_resp, 0, 0.10)
  p <- 0.45 +
    0.08 * (d$importance == "decisive") +
    0.04 * (d$budget == "300000") + 0.08 * (d$budget == "500000") -
    0.15 * (d$bias == "0") + 0.05 * (d$bias == "10") + 0.15 * (d$bias == "30") +
    0.02 * (d$scope %in% c("1/5")) + 0.05 * (d$scope == "1/2") + 0.10 * (d$scope == "all") +
    0.15 * (d$cost == "4000") - 0.10 * (d$cost == "20000") - 0.20 * (d$cost == "40000") +
    0.03 * (d$frame == "loss") +
    u[d$session_id]
  d$prob <- rbinom(nrow(d), 1, pmin(pmax(p, 0.01), 0.99))
  d
}

for (n in c(300, 400)) {
  sim <- simulate_choices(n)
  m_sim <- fit_main(sim)
  res <- estimate_all(m_sim, sim)
  if (requireNamespace("mclogit", quietly = TRUE)) {
    # Check: the same model as a conditional logit on long data (course syntax)
    sim_long <- bind_rows(
      sim |> mutate(alt = 1L, choice = prob, asc = 1L),
      sim |> mutate(alt = 0L, choice = 1L - prob, asc = 0L)
    ) |> mutate(choice_id = as.integer(factor(paste(session_id, qID))))
    m_cl <- mclogit::mclogit(cbind(choice, choice_id) ~ asc + asc:importance + asc:budget +
                               asc:bias_scope + asc:cost_frame + asc:prob_left,
                             data = sim_long,
                             control = mclogit::mclogit.control(trace = FALSE))
    cat("Log-likelihood, binary logit vs conditional logit:",
        round(as.numeric(logLik(m_sim)), 3), "vs", round(as.numeric(logLik(m_cl)), 3), "\n")
  }
  cat("\n==== Simulated N =", n, "(AMCEs; compare with assumed effects) ====\n")
  print(res$amce, n = Inf)
}

# =============================================================================
# PART B: Real data (run after fieldwork)
# =============================================================================
# Export the Supabase 'responses' table to data/responses.csv first.

if (file.exists(here("data", "responses.csv"))) {

  design <- read_csv(here("data", "design.csv"), show_col_types = FALSE)
  raw    <- read_csv(here("data", "responses.csv"), show_col_types = FALSE)

  # B1. Long format: one row per respondent x task ----------------------------
  long <- raw |>
    filter(consent == "yes") |>   # also drop test rows here (by date or flag)
    select(session_id, respID, sector, experience, used_panels,
           matches("^(choice|strength)_[0-9]+$")) |>
    mutate(across(matches("^(choice|strength)_"), as.character)) |>
    pivot_longer(matches("^(choice|strength)_"),
                 names_to = c(".value", "qID"), names_sep = "_",
                 names_transform = list(qID = as.integer)) |>
    filter(!is.na(choice)) |>
    left_join(design, by = c("respID", "qID")) |>
    prep_attributes() |>
    mutate(
      prob     = as.integer(choice == "prob"),
      strength = as.numeric(strength),
      no_tradeoff = cost == "4000" & bias != "0"
    )

  n_tasks_done <- count(long, session_id, name = "n_tasks")
  long <- left_join(long, n_tasks_done, by = "session_id")

  # B2. Descriptives ----------------------------------------------------------
  cat("Respondents:", n_distinct(long$session_id), " Tasks:", nrow(long), "\n")
  print(count(n_tasks_done, n_tasks))

  # B3. Main analysis: primary outcome ----------------------------------------
  m1 <- fit_main(long)
  main <- estimate_all(m1, long)
  print(main$mm, n = Inf)
  print(main$amce, n = Inf)

  # B4. Secondary outcome (1-7 preference rating) ---------------------------------------
  m2 <- lm(update(f_main, strength ~ .), data = long)
  sec <- estimate_all(m2, long)

  # B5. Quality check: tasks without a trade-off ------------------------------
  fails <- long |> filter(no_tradeoff) |>
    group_by(session_id) |> summarise(fail = any(prob == 0))
  cat("Share choosing nonprobability in no-trade-off tasks:",
      round(mean(long$prob[long$no_tradeoff] == 0), 3), "\n")

  # Rating vs. choice consistency: rating on the opposite side of the choice
  cat("Rating opposite to forced choice:",
      round(mean((long$prob == 1 & long$strength < 4) |
                 (long$prob == 0 & long$strength > 4), na.rm = TRUE), 3), "\n")

  # Randomization balance: respondent characteristics by attribute level
  for (a in c("importance", "budget", "bias", "cost")) {
    print(round(prop.table(table(long[[a]], long$sector), 1), 2))
  }

  # B6. Robustness ------------------------------------------------------------
  # (a) Excluding respondents who failed a no-trade-off task
  keep <- setdiff(long$session_id, fails$session_id[fails$fail])
  d_a  <- filter(long, session_id %in% keep)
  rob_a <- estimate_all(fit_main(d_a), d_a)
  # (b) Complete respondents only (all 6 tasks)
  d_b  <- filter(long, n_tasks == 6)
  rob_b <- estimate_all(fit_main(d_b), d_b)
  # (c) Linear probability model instead of logit (course Day 2, part 1)
  m_c  <- lm(update(f_main, prob ~ .), data = long)
  rob_c <- estimate_all(m_c, long)
  # (d) As-fielded weights (10/30/30/30) instead of equal weights
  rob_d <- avg_comparisons(m1, variables = c("importance", "budget", "prob_left"),
                           vcov = ~session_id)
  # (e) Task order (stability): tasks 1-3 vs 4-6
  long$late <- long$qID > 3
  m_e <- glm(prob ~ late * (importance + budget + bias_scope + cost_frame) + prob_left,
             data = long, family = binomial)
  rob_e <- avg_predictions(m_e, newdata = make_grid(long) |> cross_join(tibble(late = c(FALSE, TRUE))),
                           by = c("bias", "late"), wts = "w", vcov = ~session_id)

  # B8. OPTIONAL: Bayesian multilevel model (course Day 2 part 2; Jensen et al. 2021)
  # Choices are nested in respondents; a respondent random intercept keeps that
  # structure. Same priors as the course (normal(0, 3) on coefficients,
  # exponential(1) on the SD). With two alternatives the course's
  # categorical() family reduces to bernoulli(). Needs {brms} and a Stan backend;
  # takes several minutes, so it is off by default.
  run_bayes <- FALSE
  if (run_bayes) {
    library(brms)
    dir.create(here("models"), showWarnings = FALSE)
    m_bayes <- brm(
      update(f_main, prob ~ . + (1 | session_id)),
      data = long, family = bernoulli(),
      prior = c(prior(normal(0, 3), class = b),
                prior(exponential(1), class = sd)),
      chains = 4, cores = 4, iter = 2000, seed = 1234,
      file = here("models", "m_bayes")
    )
    # MMs and AMCEs from the posterior, over the same equal-weights grid,
    # for an average respondent (re_formula = NA)
    grid_b <- make_grid(long)
    for (a in c("importance", "budget", "bias", "cost")) {
      print(avg_predictions(m_bayes, newdata = grid_b, by = a, wts = "w",
                            re_formula = NA))
      print(avg_predictions(m_bayes, newdata = grid_b, by = a, wts = "w",
                            re_formula = NA, hypothesis = difference ~ reference))
    }
    # Course-style statement, e.g. probability that the 30% vs 5% bias AMCE > 0:
    # draws <- get_draws(avg_predictions(m_bayes, newdata = grid_b, by = "bias",
    #                    wts = "w", re_formula = NA, hypothesis = difference ~ reference))
  }

  # B7. Exploratory subgroups (differences in marginal means; Leeper et al. 2020)
  for (g in c("sector", "experience", "used_panels")) {
    long$grp <- factor(long[[g]])
    m_g <- glm(prob ~ grp * (importance + budget + bias_scope + cost_frame) + prob_left,
               data = long, family = binomial)
    grid_g <- make_grid(long) |> cross_join(tibble(grp = levels(long$grp)))
    print(avg_predictions(m_g, newdata = grid_g, by = c("bias", "grp"),
                          wts = "w", vcov = ~session_id))
  }
}
