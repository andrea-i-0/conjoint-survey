# MARKETING / PREFERENCE analysis (utilities, importance, WTP, simulations) ----
#
# Same survey and same data as analysis_causal.R. Only the data format,
# the model and the quantities differ (course Day 3: 03-1_preference-conjoints).
#
#   Data:   LONG format, 2 rows per task (probability + nonprobability panel)
#   Model:  conditional (multinomial) logit, {mclogit}, numeric price
#   Output: part-worth utilities, relative importance, willingness to pay (WTP),
#           break-even price premium, choice-share simulations
#
# Run order:
#   Part A (simulation check) runs NOW, before fieldwork, using data/design.csv.
#   Part B runs on the real data (data/responses.csv exported from Supabase).
#
# Packages:
# install.packages(c("dplyr", "tidyr", "readr", "here", "mclogit", "marginaleffects"))

library(dplyr)
library(tidyr)
library(readr)
library(here)
library(mclogit)
library(marginaleffects)
options(marginaleffects_safe = FALSE)

# 1. Long format: one row per alternative -------------------------------------
#
# Alternative-specific attributes (differ between the two panels):
#   price_k : survey cost in EUR 1,000 (probability: 4/8/20/40; nonprobability: 4)
#   bias    : relative bias (probability: always 0; nonprobability: 0/5/10/30)
#   scope_b : proportion of key variables with bias. Reference = 1/20.
#             "none" (0% bias) is coded as the reference too: in a choice model
#             "none" is fully explained by the bias levels, so the bias
#             utilities are read as "k% bias affecting 1/20 of key variables"
#             and the scope utilities as the extra effect of a wider spread.
#   left    : shown in the left column (position check)
# Context attributes (same for both panels in a task) cannot have their own
# utilities in a choice model; they enter as interactions with asc:
#   asc     : 1 = probability panel (alternative-specific constant)
#   importance, budget, frame_loss (1 = loss frame, 0 = savings or equal costs)

make_long <- function(tasks) {
  # tasks: one row per respondent x task, with design columns and `prob`
  # (1 = probability panel chosen)
  base <- tasks |>
    mutate(task_id = paste(session_id, qID, sep = "_"),
           frame_loss = as.integer(frame == "loss"))
  bind_rows(
    base |> mutate(alt = "prob", asc = 1L, price_k = prob_cost / 1000,
                   bias = "0", scope = "none", left = as.integer(prob_left),
                   choice = as.integer(prob == 1)),
    base |> mutate(alt = "nonprob", asc = 0L, price_k = nwp_cost / 1000,
                   bias = as.character(nwp_bias), scope = nwp_scope,
                   left = as.integer(!prob_left),
                   choice = as.integer(prob == 0))
  ) |>
    mutate(
      bias       = factor(bias, c("0", "5", "10", "30")),
      scope_b    = factor(if_else(scope == "none", "1/20", scope),
                          c("1/20", "1/10", "1/5", "1/2", "all")),
      importance = factor(importance, c("exploratory", "decisive")),
      budget     = factor(format(budget, scientific = FALSE, trim = TRUE),
                          c("100000", "300000", "500000"))
    ) |>
    arrange(task_id, desc(asc)) |>
    mutate(task_num = as.integer(factor(task_id)),  # mclogit needs a numeric set id
           price_f = factor(price_k, c(4, 8, 20, 40)))  # categorical price
}

# 2. Model ---------------------------------------------------------------------

f_mnl <- choice | task_num ~ price_k + bias + scope_b + left +
  asc + asc:importance + asc:budget + asc:frame_loss

# bquote puts the formula itself into the call (mclogit reads the call)
# Course 03-1: price is CATEGORICAL for part-worth utilities and relative
# importance (main utility model), and NUMERIC only for WTP, where beta_price
# must be utility per euro. The WTP model (f_mnl) is also used for the
# break-even premium and the share simulations.
f_cat <- choice | task_num ~ price_f + bias + scope_b + left +
  asc + asc:importance + asc:budget + asc:frame_loss

fit_mnl <- function(d, f = f_mnl) {
  eval(bquote(mclogit(.(f), data = d, control = mclogit.control(trace = FALSE))))
}

# 3. Quantities ---------------------------------------------------------------

# Willingness to pay = -beta_feature / beta_price, in EUR (price is in EUR 1,000)
# Positive = respondents would pay this much MORE for the probability panel /
# the feature; negative = they must be compensated.
wtp_table <- function(b) {
  terms <- setdiff(names(b), "price_k")
  tibble(term = terms, wtp_eur = -b[terms] / b["price_k"] * 1000)
}

# Relative importance: range of utilities within each attribute, as % of total
importance_table <- function(b) {
  rng <- function(x) diff(range(c(0, x)))
  r <- c(
    Cost       = if (any(grepl("^price_f", names(b)))) rng(b[grep("^price_f", names(b))])
                 else abs(b["price_k"]) * (40 - 4),
    Bias       = rng(b[grep("^bias", names(b))]),
    Proportion = rng(b[grep("^scope_b", names(b))]),
    Importance = rng(b[grep("importance", names(b))]),
    Budget     = rng(b[grep("budget", names(b))]),
    Framing    = rng(b[grep("frame_loss", names(b))]),
    Position   = rng(b["left"])
  )
  names(r) <- c("Cost", "Bias", "Proportion", "Importance", "Budget", "Framing", "Position")
  tibble(attribute = names(r), range = unname(r), importance_pct = 100 * r / sum(r)) |>
    arrange(desc(importance_pct))
}

# OPTION: centred part-worths (course 03-1, "Center coding") -----------------
# Within each attribute, utilities are shifted so their mean is 0. Positive =
# above average for that attribute. WTP and relative importance do not change;
# only the zero point of each attribute (and so the plots) changes.
# Cost comes from the categorical-price model (one utility per price level).
centered_utilities <- function(b) {
  lv_util <- function(attribute, levels, values) {
    tibble(attribute, level = levels, utility = values,
           utility_centered = values - mean(values))
  }
  g <- function(nm) if (nm %in% names(b)) unname(b[nm]) else 0
  bind_rows(
    lv_util("Cost (EUR)", c("4,000", "8,000", "20,000", "40,000"),
            if (any(grepl("^price_f", names(b))))
              c(0, g("price_f8"), g("price_f20"), g("price_f40"))
            else g("price_k") * c(4, 8, 20, 40)),
    lv_util("Bias", c("0%", "5%", "10%", "30%"),
            c(0, g("bias5"), g("bias10"), g("bias30"))),
    lv_util("Proportion", c("1/20", "1/10", "1/5", "1/2", "all"),
            c(0, g("scope_b1/10"), g("scope_b1/5"), g("scope_b1/2"), g("scope_ball"))),
    lv_util("Importance (prob. panel)", c("exploratory", "decisive"),
            c(0, g("asc:importancedecisive"))),
    lv_util("Budget (prob. panel)", c("100,000", "300,000", "500,000"),
            c(0, g("asc:budget300000"), g("asc:budget500000"))),
    lv_util("Framing (prob. panel)", c("savings / equal", "loss"),
            c(0, g("asc:frame_loss"))),
    lv_util("Position", c("right", "left"), c(0, g("left")))
  )
}

# Utility of each alternative in a scenario, and predicted choice shares
utilities <- function(b, newdata) {
  X <- model.matrix(~ price_k + bias + scope_b + left + asc + asc:importance +
                      asc:budget + asc:frame_loss, newdata)
  drop(X[, names(b), drop = FALSE] %*% b)
}

simulate_shares <- function(b, scenario) {
  scenario |>
    mutate(utility = utilities(b, scenario)) |>
    group_by(scenario_id) |>
    mutate(share = exp(utility) / sum(exp(utility))) |>
    ungroup()
}

# Break-even premium: the probability-panel price (EUR) at which respondents
# are 50/50 between the panels in a scenario. This replaces the dropped
# "maximum price" question: it is estimated from the choices.
break_even <- function(b, scenario) {
  u <- utilities(b, scenario |> mutate(price_k = 0))
  s <- scenario |> mutate(u_nonprice = u)
  s |>
    group_by(scenario_id) |>
    summarise(
      nonprob_price_eur = 1000 * price_k[asc == 0],
      break_even_eur = 1000 * (price_k[asc == 0] +
        (u_nonprice[asc == 1] - u_nonprice[asc == 0]) / -b["price_k"]),
      .groups = "drop")
}

# Example scenarios: probability panel at EUR 20,000 vs nonprobability at
# EUR 4,000 with increasing bias (decisive results, EUR 300,000, savings frame)
make_scenarios <- function() {
  sc <- expand_grid(scenario_id = 1:4, asc = c(1L, 0L)) |>
    mutate(
      bias  = if_else(asc == 1, "0", c("0", "5", "10", "30")[scenario_id]),
      scope = if_else(asc == 1 | bias == "0", "none", "1/5"),
      price_k = if_else(asc == 1, 20, 4),
      left = asc, importance = "decisive", budget = "300000", frame_loss = 0L
    )
  sc |> mutate(
    bias = factor(bias, c("0", "5", "10", "30")),
    scope_b = factor(if_else(scope == "none", "1/20", scope),
                     c("1/20", "1/10", "1/5", "1/2", "all")),
    importance = factor(importance, c("exploratory", "decisive")),
    budget = factor(budget, c("100000", "300000", "500000"))
  )
}

# WTP CIs, method 1 (course 03-1): hypotheses() from {marginaleffects}
# (delta method). Treats all choices as independent, so CIs may be too narrow.
wtp_delta <- function(m) {
  b <- coef(m)
  k <- which(names(b) == "price_k")
  idx <- setdiff(seq_along(b), k)
  h <- hypotheses(m, hypothesis = sprintf("-b%d / b%d * 1000 = 0", idx, k))
  tibble(term = names(b)[idx], delta_low = h$conf.low, delta_high = h$conf.high)
}

# WTP CIs, method 2: respondent-level (cluster) bootstrap, below.
# Uncertainty: repeated choices by the same respondent are not independent,
# so CIs come from a respondent-level (cluster) bootstrap.
boot_ci <- function(d, stat_fun, B = 200, seed = 1) {
  set.seed(seed)
  ids <- unique(d$session_id)
  draws <- lapply(seq_len(B), function(i) {
    pick <- tibble(session_id = sample(ids, replace = TRUE), rep = seq_along(ids))
    db <- inner_join(pick, d, by = "session_id", relationship = "many-to-many") |>
      mutate(task_num = as.integer(factor(paste(rep, task_id))))
    stat_fun(coef(fit_mnl(db)))
  })
  bind_rows(draws, .id = "draw")
}

summarise_boot <- function(draws, key, value) {
  draws |>
    group_by(.data[[key]]) |>
    summarise(conf.low = quantile(.data[[value]], .025),
              conf.high = quantile(.data[[value]], .975), .groups = "drop")
}

report <- function(d, B = 200, centered = TRUE) {
  # Main utility model: categorical price (course 03-1)
  m_cat <- fit_mnl(d, f_cat)
  b_cat <- coef(m_cat)
  cat("\n-- Part-worth utilities, categorical price (log-odds; reference: EUR 4,000, 0% bias) --\n")
  print(round(cbind(estimate = b_cat, se = sqrt(diag(vcov(m_cat)))), 3))
  if (centered) {
    cat("\n-- OPTION: centred part-worth utilities (mean 0 within each attribute) --\n")
    print(centered_utilities(b_cat), n = Inf)
  }
  imp <- importance_table(b_cat)
  cat("\n-- Relative importance (%) --\n")
  print(imp)

  # WTP model: numeric price (course 03-1, "Willingness to pay")
  m <- fit_mnl(d)
  b <- coef(m)
  cat("\n-- WTP model: numeric price (EUR 1,000) --\n")
  print(round(cbind(estimate = b, se = sqrt(diag(vcov(m)))), 3))
  wtp <- wtp_table(b)
  bt  <- boot_ci(d, wtp_table, B = B)
  cat("\n-- Willingness to pay (EUR), 95% CIs: delta method (course) and respondent bootstrap --\n")
  wtp <- wtp |>
    left_join(wtp_delta(m), by = "term") |>
    left_join(summarise_boot(bt, "term", "wtp_eur") |>
                rename(boot_low = conf.low, boot_high = conf.high), by = "term")
  print(wtp |> mutate(across(where(is.numeric), round)), n = Inf)
  cat("\n-- Simulated choice shares (WTP model) --\n")
  print(simulate_shares(b, make_scenarios()) |> select(scenario_id, asc, bias, price_k, share))
  cat("\n-- Break-even price of the probability panel (EUR) --\n")
  print(break_even(b, make_scenarios()))
  invisible(list(model_utilities = m_cat, model_wtp = m, wtp = wtp, importance = imp))
}

# =============================================================================
# PART A: Simulation check (run before fieldwork)
# =============================================================================
# Simulates choices from the real design with KNOWN utilities and checks that
# the model recovers them. True WTP: bias30 = -0.9/0.05*1000 = -EUR 18,000;
# asc:importancedecisive = 0.4/0.05*1000 = EUR 8,000.

simulate_tasks <- function(n_resp, seed = 1) {
  set.seed(seed)
  design <- read_csv(here("data", "design.csv"), show_col_types = FALSE)
  tasks <- tibble(session_id = seq_len(n_resp),
                  respID = sample(unique(design$respID), n_resp, replace = TRUE)) |>
    left_join(design, by = "respID", relationship = "many-to-many") |>
    mutate(prob = 0L)
  d <- make_long(tasks)
  true_b <- c(price_k = -0.05, bias5 = -0.3, bias10 = -0.6, bias30 = -0.9,
              `scope_b1/10` = -0.1, `scope_b1/5` = -0.2,
              `scope_b1/2` = -0.4, scope_ball = -0.6, left = 0.1, asc = 0.2,
              `asc:importancedecisive` = 0.4, `asc:budget300000` = 0.2,
              `asc:budget500000` = 0.3, `asc:frame_loss` = 0.1)
  d |>
    mutate(v = utilities(true_b, d), g = -log(-log(runif(n())))) |>
    group_by(task_id) |>
    mutate(choice = as.integer(v + g == max(v + g))) |>
    ungroup() |>
    select(-v, -g)
}

sim <- simulate_tasks(300)
cat("\n==== Simulated N = 300 (true price_k = -0.05, bias30 = -0.9, scope_ball = -0.6) ====\n")
report(sim, B = 50)

# =============================================================================
# PART B: Real data (run after fieldwork)
# =============================================================================

if (file.exists(here("data", "responses.csv"))) {
  design <- read_csv(here("data", "design.csv"), show_col_types = FALSE)
  raw    <- read_csv(here("data", "responses.csv"), show_col_types = FALSE)

  tasks <- raw |>
    filter(consent == "yes") |>          # also drop test rows here
    select(session_id, respID, sector, experience, used_panels,
           matches("^choice_[0-9]+$")) |>
    pivot_longer(matches("^choice_"), names_to = "qID", names_prefix = "choice_",
                 names_transform = list(qID = as.integer), values_to = "choice") |>
    filter(!is.na(choice)) |>
    left_join(design, by = c("respID", "qID")) |>
    mutate(prob = as.integer(choice == "prob")) |>
    select(-choice)

  d <- make_long(tasks)
  main <- report(d, B = 500)

  # Robustness: drop respondents who chose the nonprobability panel in a task
  # without a trade-off (equal cost, biased nonprobability panel)
  fails <- tasks |>
    filter(prob_cost == nwp_cost, nwp_bias > 0, prob == 0) |>
    distinct(session_id)
  report(filter(d, !session_id %in% fails$session_id), B = 200)

  # Robustness: complete respondents only (all 6 tasks)
  complete <- tasks |> count(session_id) |> filter(n == 6)
  report(filter(d, session_id %in% complete$session_id), B = 200)

  # Exploratory heterogeneity: does the label preference and price sensitivity
  # differ by sector? (interactions with asc and price)
  m_sector <- fit_mnl(d, update(f_mnl, . ~ . + asc:sector + price_k:sector))
  print(summary(m_sector))

  # Optional (course 03-2): hierarchical Bayesian model with respondent-level
  # utilities. With two alternatives, the conditional logit equals a binary
  # logit on the task level, which is the form the course fits with {brms}.
  # library(brms)
  # tasks_hb <- tasks |>
  #   mutate(price_diff = (prob_cost - nwp_cost) / 1000,
  #          nwp_bias = factor(nwp_bias, c(0, 5, 10, 30)),
  #          nwp_scope = factor(if_else(nwp_scope == "none", "1/20", nwp_scope),
  #                             c("1/20", "1/10", "1/5", "1/2", "all")),
  #          frame_loss = as.integer(frame == "loss"))
  # m_hb <- brm(prob ~ price_diff + nwp_bias + nwp_scope + prob_left +
  #               importance + factor(budget) + frame_loss +
  #               (1 + price_diff | session_id),
  #             data = tasks_hb, family = bernoulli(),
  #             chains = 4, cores = 4, file = here("models", "m_hb"))
  # Signs flip: here nonprobability bias RAISES the chance of choosing the
  # probability panel, so the bias coefficients are positive.
}
