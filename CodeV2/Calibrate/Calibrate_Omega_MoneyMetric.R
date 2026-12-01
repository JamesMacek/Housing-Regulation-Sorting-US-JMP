# Converts Omega(z) estimates into money-metric units, expressed as a percent
# of income, by deflating by the average marginal utility of income (MUI) per
# skill group and normalising by mean income.
#
# The paper's consumption value (Eq. 4, divided by z) is:
#
#   C(z) = (w_c - A_bar * P / z) / P^beta          [unconstrained]
#   C(z) = (I - R)^{1-beta} (R - A_bar*P)^beta     [constrained, binding]
#            / (z * beta^beta * (1-beta)^{1-beta} * P^beta)
#
# Differentiating with respect to income I = w_c * z gives:
#
#   Unconstrained:  dC/dI = 1 / (z * P^beta)
#   Constrained:    dC/dI = [(1-beta)(R - A_bar*P) / (beta * P * (I - R))]^beta / z
#
# The binding condition is R > beta * I + (1-beta) * P * A_bar.
#
# Omega_pct_income = Omega(z) / (MUI_bar(z) * mean_income(z)) is the WTP for a
# 1 log-point increase in neighbourhood income, expressed as a fraction of own
# income, averaged over the population of each skill group.
#
# Output: Omega_MoneyMetric.RData in DataV2/Counterfactuals/Calibration_Output/

library(haven)
library(dplyr)

source("CodeV2/Calibrate/Parameters/GlobalParameters.R")
source("CodeV2/Counterfactual/Parameters/GlobalParameters.R")  # for Omega vector

BASELINE_SPECIFICATION <- list(pref = "SG", bySkill_to_pass = FALSE)

Master <- read_dta(paste0("DataV2/Counterfactuals/Master_post_calibration_bySkill",
                          BASELINE_SPECIFICATION$bySkill_to_pass,
                          "_pref_", BASELINE_SPECIFICATION$pref, ".dta"))

# ─── Parameters ────────────────────────────────────────────────────────────────
beta   <- beta_StGeary
A_bar  <- min_hReq

# Omega(z): 7-element vector from Counterfactual GlobalParameters.R,
# mapped from 3 IV groups (Low = bins 1-2, Med = bins 3-4, High = bins 5-7)
Omega_7bin <- Omega

income_labels <- c("$0-25k", "$25-50k", "$50-75k",
                   "$75-100k", "$100-150k", "$150-200k", "$200k+")

# ─── Analytical MUI by block group x skill ─────────────────────────────────────
MUI_bar    <- numeric(7)   # population-weighted average MUI per skill bin
income_bar <- numeric(7)   # population-weighted average income per skill bin
pop_total  <- numeric(7)   # total population per skill bin (for weighted mean)

for (k in 1:7) {

  z_k      <- Master[[paste0("ability_grp", k)]]          # skill level z_k
  income_k <- Master$PooledWage * z_k                     # I_{ik} = w_c * z_k

  P_R <- Master$price_regulated
  P_U <- Master$price_unregulated
  R   <- Master$IncomeStringency_model_rents

  # Binding condition: regulation forces housing spending above the desired level.
  # Also requires the household can afford the lot (income_k > R) and R > A_bar*P_R
  # (so the regulated minimum exceeds the Stone-Geary subsistence floor).
  binding_R <- (R > beta * income_k + (1 - beta) * P_R * A_bar) &
               (income_k > R) &
               (R > A_bar * P_R)

  # MUI in regulated zone: dC/dI = 1/(z * P^beta) unconstrained;
  #   = [(1-beta)(R - A_bar*P) / (beta * P * (I - R))]^beta / z  constrained.
  MUI_R_constrained   <- ((1 - beta) * (R - A_bar * P_R) /
                            (beta * P_R * (income_k - R)))^beta / z_k
  MUI_R_unconstrained <- 1 / (z_k * P_R^beta)
  MUI_R_k <- ifelse(binding_R, MUI_R_constrained, MUI_R_unconstrained)

  # MUI in unregulated zone: R = 0, never constrained -> dC/dI = 1/(z * P_U^beta)
  MUI_U_k <- 1 / (z_k * P_U^beta)

  # Zone-weighted MUI for Regulation_code == 1 block groups
  pop_z1    <- Master[[paste0("Population_type_", k, "_z1")]]   # regulated zone pop
  pop_z2    <- Master[[paste0("Population_type_", k, "_z2")]]   # unregulated zone pop
  denom_z   <- pop_z1 + pop_z2
  MUI_code1 <- (pop_z1 * MUI_R_k + pop_z2 * MUI_U_k) / denom_z

  # Combined MUI by regulation code
  MUI_i_k <- dplyr::case_when(
    Master$Regulation_code == 0 ~ MUI_U_k,    # no regulated zone; P_U = P_R here
    Master$Regulation_code == 2 ~ MUI_R_k,    # no unregulated zone
    Master$Regulation_code == 1 ~ MUI_code1   # mixed: weighted by zone populations
  )

  # Population-weighted averages over block groups
  pop_k  <- Master[[paste0("Population_type_", k)]]
  valid  <- is.finite(MUI_i_k) & is.finite(pop_k) & pop_k > 0

  MUI_bar[k]    <- sum(pop_k[valid] * MUI_i_k[valid]) / sum(pop_k[valid])
  income_bar[k] <- sum(pop_k[valid] * income_k[valid]) / sum(pop_k[valid])
  pop_total[k]  <- sum(pop_k[valid])
}

# ─── Results table: 7 skill bins ───────────────────────────────────────────────
# Omega_pct_income = Omega / (MUI_bar * mean_income): WTP for a 1 log-point
# increase in neighbourhood income, as a fraction of own income.
results_7bin <- data.frame(
  income_bin       = income_labels,
  Omega            = Omega_7bin,
  MUI_avg          = MUI_bar,
  mean_income      = income_bar,
  Omega_dollar     = Omega_7bin / MUI_bar,
  Omega_pct_income = Omega_7bin / (MUI_bar * income_bar),
  pop_total        = pop_total,
  stringsAsFactors = FALSE
)

# ─── Aggregate to 3 IV estimation groups ───────────────────────────────────────
# Omega is constant within each group (set in Counterfactual GlobalParameters.R).
# MUI_avg, mean_income, and Omega_pct_income are population-weighted within group.
results_3group <- results_7bin %>%
  mutate(group = c("Low", "Low", "Medium", "Medium", "High", "High", "High")) %>%
  group_by(group) %>%
  summarise(
    income_bins      = paste(income_bin, collapse = ", "),
    Omega            = first(Omega),
    MUI_avg          = weighted.mean(MUI_avg,     pop_total),
    mean_income      = weighted.mean(mean_income, pop_total),
    Omega_dollar     = Omega / MUI_avg,
    Omega_pct_income = Omega / (MUI_avg * mean_income),
    pop_total        = sum(pop_total),
    .groups          = "drop"
  ) %>%
  mutate(group = factor(group, levels = c("Low", "Medium", "High"))) %>%
  arrange(group)

# ─── Print ──────────────────────────────────────────────────────────────────────
cat("\n=== Average Marginal Utility of Income and Money-Metric Omega: 7 Skill Bins ===\n\n")
print(results_7bin[, c("income_bin", "Omega", "MUI_avg", "mean_income",
                        "Omega_dollar", "Omega_pct_income")], digits = 4)

cat("\n=== Money-Metric Omega: 3 Aggregated Skill Groups ===\n")
cat("Omega_dollar:     dollar equivalent of a 1 log-point increase in neighbourhood income\n")
cat("Omega_pct_income: same, expressed as a fraction of own income\n\n")
print(results_3group[, c("group", "Omega", "MUI_avg", "mean_income",
                          "Omega_dollar", "Omega_pct_income")], digits = 4)

# ─── Save ───────────────────────────────────────────────────────────────────────
save(results_7bin, results_3group,
     file = "DataV2/Counterfactuals/Calibration_Output/Omega_MoneyMetric.RData")
cat("\nSaved to DataV2/Counterfactuals/Calibration_Output/Omega_MoneyMetric.RData\n")

rm(list = ls())
