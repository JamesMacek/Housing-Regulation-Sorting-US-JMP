# ==============================================================================
# Construct_LocalAbilityDistributions.R
#
# Constructs ability distributions by block group for pooled, college, and
# noncollege workers. Requires IncomeDist_byCollegeShare.do and
# Construct_CityWages.do output, plus crosswalk output.
# Performs many adjustments of these local ability bins to be used with the model. 
# ==============================================================================

library(dplyr)
library(haven)
library(readr)
library(stringr)


# ==============================================================================
# PARAMETERS
# ==============================================================================

# Fraction of group mean used to impute zero-population bins.
# Results are robust to any value here.
smoothPop_para <- 0.5

# Weight on ACS median housing value (AMWBE001) relative to observed ACS
# income when constructing true skill bins within neighborhoods
#   0 = pure ACS income (default behaviour I want)
#   1 = pure median housing value
# The blend is standardised within each MSA and rescaled to preserve the
# original within-MSA cross-neighbourhood mean AND standard deviation of
# implied mean ability, so aggregate MSA statistics are unchanged. 
# Idea: some neighborhoods are high wealth, but report low labour income. Model predicts these neighborhoods as being expensive and low amenity for pathological reasons
lambda_price <- 0 

# If TRUE, rescale NHGIS nominal income bin shares to real ability units; 
# uses interpolation procedure to do this with aggregated income bins.
# using city productivity W_j = PooledWage (average city normalised to 1).
adjust_productivity <- TRUE

# Upper cap (nominal $) assumed for the open-ended top income bin [200k, inf)
# when interpolating the CDF. A piecewise-uniform distribution within
# [200k, top_cap] is assumed. Increasing this has negligible effect in
# practice because the mass at stake is small.
top_cap <- 1e6

# ==============================================================================
# FUNCTION: CDF-based bin rescaling
# ==============================================================================
# Given a 7-element share vector and a compound scale factor s_ij = W_j /
# alpha_ij, returns a new share vector by evaluating the original piecewise-
# linear CDF at the rescaled nominal income cutpoints that correspond to each
# ability bin boundary.
#
# Derivation: ability A = nominal_income / W_j; after price-blend adjustment
# the effective nominal income is scaled by alpha_ij. So the nominal income
# range corresponding to ability bin [c_k, c_{k+1}] is
#   [c_k * W_j / alpha_ij, c_{k+1} * W_j / alpha_ij] = [c_k * s, c_{k+1} * s].
# We evaluate F_Y at those scaled cutpoints and take differences.
rescale_bin_shares <- function(shares, scale_factor) {

  if (is.na(scale_factor) || abs(scale_factor - 1) < 1e-8) return(shares)
  if (any(is.na(shares)) || sum(shares, na.rm = TRUE) < 1e-10) return(shares)

  # Nominal income bin cutpoints (matching Construct_CityWages.do)
  # 8 points: left edges + top_cap as proxy for the open right end
  x_known <- c(0, 25e3, 50e3, 75e3, 100e3, 150e3, 200e3, top_cap)

  # Known CDF values: F(0)=0, F(25k)=f1, ..., F(200k)=1-f7, F(top_cap)=1
  F_known <- c(0, cumsum(shares[1:6]), 1)

  # Nominal income cutpoints that correspond to each ability bin boundary,
  # after applying the compound scale factor
  query_pts <- c(0, 25e3, 50e3, 75e3, 100e3, 150e3, 200e3) * scale_factor

  # Interpolate (linear, clamp outside range)
  F_new <- approx(x = x_known, y = F_known, xout = query_pts,
                  method = "linear", yleft = 0, yright = 1)$y
  F_new <- pmax(0, pmin(1, F_new))

  # Bin shares: differences at interior cutpoints; top bin absorbs remainder
  new_shares <- c(diff(F_new), 1 - F_new[7])
  new_shares <- pmax(0, new_shares)

  total <- sum(new_shares)
  if (total > 0) new_shares / total else shares
}

# ==============================================================================
# CURRENT SAMPLE  (2016-2020 ACS / 2020 Census)
# ==============================================================================

# --- Sample geography (provides CBSA) ---
SampleGeo <- read_dta("DataV2/US_Data/Output/SampleGeography.dta") %>%
  select(-ALAND)

# --- 2020 Census: housing unit counts ---
Census2020 <- read_csv("DataV2/US_Data/NHGIS/nhgis_2020_blck_grp.csv",
                       show_col_types = FALSE) %>%
  mutate(State      = as.numeric(STATEA),
         County     = as.numeric(COUNTYA),
         Tract      = as.numeric(TRACTA),
         BlockGroup = as.numeric(BLKGRPA)) %>%
  rename(total_housing_units_cen = U7G001) %>%
  select(State, County, Tract, BlockGroup, total_housing_units_cen)

# Left-join so all SampleGeo block groups are retained
geo_tmp <- left_join(SampleGeo, Census2020,
                     by = c("State", "County", "Tract", "BlockGroup"))
rm(Census2020)

# --- ACS 2016-2020: income bins, housing type, etc. ---
ACS2020 <- read_csv("DataV2/US_Data/NHGIS/nhgis_20205_blck_grp.csv",
                    show_col_types = FALSE) %>%
  mutate(State      = as.numeric(STATEA),
         County     = as.numeric(COUNTYA),
         Tract      = as.numeric(TRACTA),
         BlockGroup = as.numeric(BLKGRPA))

df <- left_join(geo_tmp, ACS2020,
                by = c("State", "County", "Tract", "BlockGroup"))
rm(ACS2020, geo_tmp)

# --- College income shares by CBSA (IncomeDist_byCollegeShare.do output) ---
college_shares <- read_dta("DataV2/US_Data/Output/CBSA_Income_bins_by_skill.dta")
df <- left_join(df, college_shares, by = "CBSA")

# Drop the ~3 small MSAs absent from CBSA_Income_bins_by_skill
# (Corvalis OR, Midland MI, Weirton-Steubenville WV-OH)
df <- df %>% filter(!is.na(income_bin_College_share1))

# --- City productivity + bin midpoints (Construct_CityWages.do output) ---
# ability_grp1...7 are city-specific, household-equally-weighted averages of
# real ability (hhincome / PooledWage) within each nominal income bin.
# These are the correct bin midpoints for computing implied mean ability.
city_prod <- read_dta("DataV2/US_Data/Output/CityProd_individual.dta") %>%
  select(CBSA, PooledWage, starts_with("ability_grp"))

df <- left_join(df, city_prod, by = "CBSA")

# ==============================================================================
# POOLED ABILITY BINS  (NHGIS household income table AMR7E)
# ==============================================================================
# Nominal income bins [0,25k), [25k,50k), [50k,75k), [75k,100k),
#   [100k,150k), [150k,200k), [200k,inf).
# Note: nominal income bin == ability bin assumed here. adjust_productivity
# corrects for this if enabled.

df <- df %>%
  mutate(
    Pooled_Ability_bin_1 = (AMR7E002 + AMR7E003 + AMR7E004 + AMR7E005) / AMR7E001,
    Pooled_Ability_bin_2 = (AMR7E006 + AMR7E007 + AMR7E008 + AMR7E009 + AMR7E010) / AMR7E001,
    Pooled_Ability_bin_3 = (AMR7E011 + AMR7E012) / AMR7E001,
    Pooled_Ability_bin_4 =  AMR7E013 / AMR7E001,
    Pooled_Ability_bin_5 = (AMR7E014 + AMR7E015) / AMR7E001,
    Pooled_Ability_bin_6 =  AMR7E016 / AMR7E001,
    Pooled_Ability_bin_7 =  AMR7E017 / AMR7E001
  )

bin_cols <- paste0("Pooled_Ability_bin_", 1:7)

# ==============================================================================
# NEW: HOUSING PRICE AND/OR PRODUCTIVITY ADJUSTMENT
# ==============================================================================
# Both adjustments compose into a single compound CDF scale factor per block
# group:  s_ij = W_j / alpha_ij
#
#   W_j      -- city productivity (1 if adjust_productivity = FALSE)
#   alpha_ij -- ratio of adjusted to observed mean ability; computed by
#               blending within-MSA z-scores of income and housing price,
#               then rescaling to preserve the original MSA income distribution
#               moments.
#
# Implied mean ability uses ability_grp1...7 as bin midpoints (city-specific,
# already in real ability units), so the income and housing price signals are
# both expressed in commensurable terms before blending.

apply_adjustment <- (lambda_price > 0 || adjust_productivity == TRUE)

if (apply_adjustment) {

  # Step 1: implied mean ability for each block group
  # Dot product of bin shares (from NHGIS) x city-specific bin midpoints
  df <- df %>%
    mutate(
      mean_ability =
        Pooled_Ability_bin_1 * ability_grp1 +
        Pooled_Ability_bin_2 * ability_grp2 +
        Pooled_Ability_bin_3 * ability_grp3 +
        Pooled_Ability_bin_4 * ability_grp4 +
        Pooled_Ability_bin_5 * ability_grp5 +
        Pooled_Ability_bin_6 * ability_grp6 +
        Pooled_Ability_bin_7 * ability_grp7
    )

  # Step 2: within-MSA z-scores for income and ACS median housing value
  # AMWBE001 = median value of owner-occupied housing units (ACS B25077).
  # Standardising within MSA makes units irrelevant for the blend.
  df <- df %>%
    group_by(CBSA) %>%
    mutate(
      mu_income    = mean(mean_ability, na.rm = TRUE),
      sigma_income = sd(mean_ability,   na.rm = TRUE),
      z_income     = if_else(sigma_income > 0,
                             (mean_ability - mu_income) / sigma_income,
                             0),
      mu_price     = mean(AMWBE001, na.rm = TRUE),
      sigma_price  = sd(AMWBE001,   na.rm = TRUE),
      # Fall back to income z-score if housing price is missing for a block group
      z_price      = if_else(
                       sigma_price > 0 & !is.na(AMWBE001),
                       (AMWBE001 - mu_price) / sigma_price,
                       z_income)
    ) %>%
    ungroup()

  # Step 3: blend z-scores, then rescale to preserve within-MSA mean AND SD
  # of implied mean ability.  Dividing by sigma_z restores the original
  # dispersion; multiplying by sigma_income and adding mu_income restores scale.
  df <- df %>%
    mutate(z_blend = (1 - lambda_price) * z_income + lambda_price * z_price) %>%
    group_by(CBSA) %>%
    mutate(
      sigma_z          = sd(z_blend, na.rm = TRUE),
      mean_ability_adj = mu_income +
                         sigma_income * if_else(sigma_z > 0, z_blend / sigma_z, 0),
      # alpha_ij: multiplicative adjustment to implied neighbourhood income.
      # >1 means neighbourhood is wealthier than ACS labour income suggests.
      alpha_ij         = if_else(mean_ability > 0,
                                 mean_ability_adj / mean_ability,
                                 1)
    ) %>%
    ungroup()

  # Step 4: compound CDF scale factor
  # Higher W_j  --> more nominal income required for same ability  --> s > 1
  #                 --> bins shift toward lower ability bins (correct)
  # Higher alpha --> neighbourhood effectively richer              --> s < 1
  #                 --> bins shift toward higher ability bins (correct)
  df <- df %>%
    mutate(
      W_j          = if (adjust_productivity) PooledWage else 1,
      scale_factor = W_j / alpha_ij
    )

  # Step 5: snapshot raw bins, apply CDF rescaling, compute differences
  raw_bin_cols <- paste0("Pooled_Ability_bin_raw_", 1:7)
  df[, raw_bin_cols] <- df[, bin_cols]   # preserve unadjusted shares

  share_matrix  <- as.matrix(df[, bin_cols])
  scale_vec     <- df$scale_factor

  adjusted_matrix <- t(mapply(
    function(i) rescale_bin_shares(share_matrix[i, ], scale_vec[i]),
    seq_len(nrow(df))
  ))

  df[, bin_cols] <- adjusted_matrix

  # Differences: adjusted minus raw, one column per bin
  diff_bin_cols <- paste0("adj_diff_bin_", 1:7)
  for (k in 1:7) {
    df[[diff_bin_cols[k]]] <-
      df[[bin_cols[k]]] - df[[raw_bin_cols[k]]]
  }

  # --- Diagnostic summary ---
  # Positive mean: adjustment shifted mass into this bin on average.
  # Negative mean: adjustment shifted mass out.
  # pct_up / pct_down: fraction of block groups where that bin gained / lost share.
  cat("\n=== Adjustment diagnostics to construct local ability distributions: change in Pooled_Ability_bin shares ===\n")
  cat(sprintf("  %-8s  %+9s  %9s  %9s  %9s\n",
              "Bin", "Mean diff", "SD diff", "Pct up", "Pct down"))
  for (k in 1:7) {
    d <- df[[diff_bin_cols[k]]]
    cat(sprintf("  Bin %-4d  %+9.5f  %9.5f  %8.1f%%  %8.1f%%\n",
                k,
                mean(d, na.rm = TRUE),
                sd(d,   na.rm = TRUE),
                100 * mean(d > 1e-10, na.rm = TRUE),
                100 * mean(d < -1e-10, na.rm = TRUE)))
  }
  cat(sprintf("\n  Mean absolute change (pooled across bins): %.5f\n",
              mean(abs(unlist(df[, diff_bin_cols])), na.rm = TRUE)))
  cat("===================================================================\n\n")

  # Remove all intermediate and diagnostic columns before saving
  df <- df %>%
    select(-mean_ability, -mu_income, -sigma_income, -z_income,
           -mu_price, -sigma_price, -z_price, -z_blend,
           -sigma_z, -mean_ability_adj, -alpha_ij, -W_j, -scale_factor,
           -all_of(raw_bin_cols), -all_of(diff_bin_cols))
}

# ==============================================================================
# SKILL-GROUP ABILITY BINS  (independence assumption within cities)
# ==============================================================================
# College/NoCollege bin shares are derived from the pooled bins via Bayes' rule,
# using MSA-level college shares per income bin from IncomeDist_byCollegeShare.do.
# Note: we assume skill composition is independent of location within each bin.

for (i in 1:7) {
  df[[paste0("income_bin_NoCollege_share", i)]] <-
    1 - df[[paste0("income_bin_College_share", i)]]
}

for (i in 1:7) {
  df[[paste0("College_Ability_bin_",   i)]] <-
    df[[paste0("Pooled_Ability_bin_",  i)]] *
    df[[paste0("income_bin_College_share",   i)]]

  df[[paste0("NoCollege_Ability_bin_", i)]] <-
    df[[paste0("Pooled_Ability_bin_",  i)]] *
    df[[paste0("income_bin_NoCollege_share", i)]]
}

# Implied skill shares (each sums to 1 by construction)
df <- df %>%
  mutate(
    implied_College_share   = rowSums(across(starts_with("College_Ability_bin_"))),
    implied_NoCollege_share = rowSums(across(starts_with("NoCollege_Ability_bin_")))
  )

# ==============================================================================
# POPULATION DISTRIBUTIONS  (bin share x census housing unit count)
# ==============================================================================

for (i in 1:7) {
  df[[paste0("Population_type_", i)]] <-
    df[[paste0("Pooled_Ability_bin_", i)]] * df$total_housing_units_cen

  for (sg in c("College", "NoCollege")) {
    df[[paste0("Population_type_", sg, "_", i)]] <-
      df[[paste0(sg, "_Ability_bin_", i)]] * df$total_housing_units_cen
  }
}

# ==============================================================================
# SMOOTHING: impute zero-population cells within low/medium/high groups
# ==============================================================================
# Groups: low = bins 1-2, medium = bins 3-4, high = bins 5-7 (correspond to bins used in estimation)
# Aggregation limits the prevalence of zeros within each neighbourhood.
# Pooled and skill-group populations are smoothed identically so relative
# skill shares within a neighbourhood are preserved.

# Snapshot pooled population counts before smoothing for diagnostics
pop_cols_pooled <- paste0("Population_type_", 1:7)
pop_raw_cols    <- paste0("Population_type_raw_", 1:7)
df[, pop_raw_cols] <- df[, pop_cols_pooled]

df <- df %>%
  mutate(
    smooth_flag_l = as.integer(Population_type_1 == 0 | Population_type_2 == 0),
    smooth_flag_m = as.integer(Population_type_3 == 0 | Population_type_4 == 0),
    smooth_flag_h = as.integer(
      Population_type_5 == 0 | Population_type_6 == 0 | Population_type_7 == 0)
  )

# Group means for imputation target
df <- df %>%
  mutate(
    Population_avg_l =
      rowMeans(cbind(Population_type_1, Population_type_2), na.rm = TRUE),
    Population_avg_m =
      rowMeans(cbind(Population_type_3, Population_type_4), na.rm = TRUE),
    Population_avg_h =
      rowMeans(cbind(Population_type_5, Population_type_6,
                     Population_type_7), na.rm = TRUE)
  )

for (sg in c("College", "NoCollege")) {
  df[[paste0("Population_avg_", sg, "_l")]] <- rowMeans(
    cbind(df[[paste0("Population_type_", sg, "_1")]],
          df[[paste0("Population_type_", sg, "_2")]]), na.rm = TRUE)
  df[[paste0("Population_avg_", sg, "_m")]] <- rowMeans(
    cbind(df[[paste0("Population_type_", sg, "_3")]],
          df[[paste0("Population_type_", sg, "_4")]]), na.rm = TRUE)
  df[[paste0("Population_avg_", sg, "_h")]] <- rowMeans(
    cbind(df[[paste0("Population_type_", sg, "_5")]],
          df[[paste0("Population_type_", sg, "_6")]],
          df[[paste0("Population_type_", sg, "_7")]]), na.rm = TRUE)
}

# Apply smoothing: zero cells are nudged toward the group mean
for (i in 1:7) {
  grp     <- if (i <= 2) "l" else if (i <= 4) "m" else "h"
  flag_col <- paste0("smooth_flag_", grp)
  avg_col  <- paste0("Population_avg_", grp)
  pop_col  <- paste0("Population_type_", i)

  df[[pop_col]] <- ifelse(
    df[[flag_col]] == 1,
    smoothPop_para * df[[avg_col]] + (1 - smoothPop_para) * df[[pop_col]],
    df[[pop_col]]
  )

  for (sg in c("College", "NoCollege")) {
    sg_pop <- paste0("Population_type_", sg, "_", i)
    sg_avg <- paste0("Population_avg_", sg, "_", grp)

    df[[sg_pop]] <- ifelse(
      df[[flag_col]] == 1,
      smoothPop_para * df[[sg_avg]] + (1 - smoothPop_para) * df[[sg_pop]],
      df[[sg_pop]]
    )
  }
}

# --- Smoothing diagnostics ---
# Reports on pooled population counts (housing units). College/NoCollege counts
# are adjusted by the same flags so their pattern is identical.
# pct_affected: share of block groups where the smoothing flag fired for the
# group containing this bin (i.e. at least one bin in the group was zero).
n_affected_l <- mean(df$smooth_flag_l, na.rm = TRUE)
n_affected_m <- mean(df$smooth_flag_m, na.rm = TRUE)
n_affected_h <- mean(df$smooth_flag_h, na.rm = TRUE)

cat("\n=== Smoothing diagnostics: change in Population_type counts ===\n")
cat(sprintf("  Block groups affected -- low (bins 1-2): %4.1f%%   medium (bins 3-4): %4.1f%%   high (bins 5-7): %4.1f%%\n",
            100 * n_affected_l, 100 * n_affected_m, 100 * n_affected_h))
cat(sprintf("  %-8s  %+12s  %12s  %9s  %9s\n",
            "Bin", "Mean diff (HU)", "SD diff (HU)", "Pct up", "Pct down"))
for (k in 1:7) {
  d <- df[[pop_cols_pooled[k]]] - df[[pop_raw_cols[k]]]
  cat(sprintf("  Bin %-4d  %+12.3f  %12.3f  %8.1f%%  %8.1f%%\n",
              k,
              mean(d, na.rm = TRUE),
              sd(d,   na.rm = TRUE),
              100 * mean(d > 1e-10, na.rm = TRUE),
              100 * mean(d < -1e-10, na.rm = TRUE)))
}
cat(sprintf("\n  Mean absolute change (pooled across bins): %.3f housing units\n",
            mean(abs(unlist(df[, pop_cols_pooled] - df[, pop_raw_cols])), na.rm = TRUE)))
cat("===============================================================\n\n")

df <- df %>% select(-all_of(pop_raw_cols))

# ==============================================================================
# ADDITIONAL VARIABLES
# ==============================================================================

df <- df %>%
  mutate(
    # Share of housing units in regulated structures (attached / multi-unit)
    regulated_housingUnit_share =
      (AMU5E003 + AMU5E004 + AMU5E005 + AMU5E006 +
       AMU5E014 + AMU5E015 + AMU5E016 + AMU5E017) / AMU5E001,
    # Share of households with zero wage/salary income
    noEarnings_share       = AMSME003 / AMSME001,
    # Share of households with zero interest/dividend income
    noCapIncome_share      = AMSOE003 / AMSOE001,
    # Share of households receiving no Social Security
    noSocialSecurity_share = AMSQE003 / AMSQE001,
    # Share of owner-occupier households
    OwnerOccupier_share    = AMUFE002 / AMUFE001
  )

# ==============================================================================
# SELECT AND SAVE
# ==============================================================================

ability_cols <- c(paste0("Pooled_Ability_bin_",   1:7),
                  paste0("College_Ability_bin_",   1:7),
                  paste0("NoCollege_Ability_bin_", 1:7))
pop_cols     <- grep("^Population_type", names(df), value = TRUE)

df %>%
  select(State, County, Tract, BlockGroup, CBSA,
         all_of(ability_cols),
         all_of(pop_cols),
         implied_College_share, implied_NoCollege_share,
         total_housing_units_cen,
         regulated_housingUnit_share,
         noEarnings_share, noCapIncome_share,
         noSocialSecurity_share, OwnerOccupier_share) %>%
  write_dta("DataV2/US_Data/Output/LocalAbilityDistributions.dta")

rm(df, college_shares, city_prod, SampleGeo)

# ==============================================================================
# HISTORICAL SAMPLE  (2008-2012 ACS / 2010 Census)
# Note: this is only used in the placebo test regression. 
# Make no adjustments as we want essentially raw data; this is not used with the model at all. 
# ==============================================================================

# --- 2010 Census: housing unit counts (NHGIS code IFC001) ---
Census2010 <- read_csv("DataV2/US_Data/NHGIS/nhgis_2010_blck_grp.csv",
                       show_col_types = FALSE) %>%
  mutate(State      = as.numeric(STATEA),
         County     = as.numeric(COUNTYA),
         Tract      = as.numeric(TRACTA),
         BlockGroup = as.numeric(BLKGRPA)) %>%
  rename(total_housing_units_cen = IFC001) %>%
  select(State, County, Tract, BlockGroup, GISJOIN, total_housing_units_cen)

# --- ACS 2008-2012 ---
ACS2010 <- read_csv("DataV2/US_Data/NHGIS/nhgis_20105_blck_grp.csv",
                    show_col_types = FALSE) %>% 
  mutate(State      = as.numeric(STATEA),
         County     = as.numeric(COUNTYA),
         Tract      = as.numeric(TRACTA),
         BlockGroup = as.numeric(BLKGRPA)) %>% select(-GISJOIN)

df_hist <- inner_join(Census2010, ACS2010,
                      by = c("State", "County", "Tract", "BlockGroup"))
rm(Census2010, ACS2010)

# --- Pooled ability bins (historical variable prefix QU0E) ---
df_hist <- df_hist %>%
  mutate(
    Pooled_Ability_bin_1 = (QU0E002 + QU0E003 + QU0E004 + QU0E005) / QU0E001,
    Pooled_Ability_bin_2 = (QU0E006 + QU0E007 + QU0E008 + QU0E009 + QU0E010) / QU0E001,
    Pooled_Ability_bin_3 = (QU0E011 + QU0E012) / QU0E001,
    Pooled_Ability_bin_4 =  QU0E013 / QU0E001,
    Pooled_Ability_bin_5 = (QU0E014 + QU0E015) / QU0E001,
    Pooled_Ability_bin_6 =  QU0E016 / QU0E001,
    Pooled_Ability_bin_7 =  QU0E017 / QU0E001,
    regulated_housingUnit_share =
      (QYZE003 + QYZE004 + QYZE005 + QYZE006 +
       QYZE014 + QYZE015 + QYZE016 + QYZE017) / QYZE001,
    noEarnings_share       = QVOE003 / QVOE001,
    noCapIncome_share      = QVRE003 / QVRE001,
    noSocialSecurity_share = QVSE003 / QVSE001
  )

# --- Build GEOID_2012 from GISJOIN for crosswalk ---
# GISJOIN format: G + state(2) + "0" + county(3) + "0" + tract(6) + blkgrp(1)
df_hist <- df_hist %>%
  mutate(GEOID_2012 = paste0(
    str_sub(GISJOIN, 2, 3),    # state: characters 2-3
    str_sub(GISJOIN, 5, 7),    # county: characters 5-7
    str_sub(GISJOIN, 9, 14),   # tract: characters 9-14
    str_sub(GISJOIN, 15, 15)   # block group: character 15
  )) %>%
  select(-GISJOIN)

# --- Merge 2010->2020 block group crosswalk (wt_hh from crosswalk file) ---
crosswalk <- read_dta("DataV2/US_Data/Shapefiles/blkgrp_2010_2020_crosswalk.dta")
df_hist <- inner_join(df_hist, crosswalk, by = "GEOID_2012")
rm(crosswalk)

# --- Collapse to 2020 GEOIDs ---
# Share variables: population-weighted mean using crosswalk weight wt_hh
# Count variable: sum
share_cols_hist <- c(paste0("Pooled_Ability_bin_", 1:7),
                     "regulated_housingUnit_share",
                     "noEarnings_share", "noCapIncome_share",
                     "noSocialSecurity_share")

df_hist <- df_hist %>%
  filter(!is.na(GEOID_2020)) %>%
  group_by(GEOID_2020) %>%
  summarise(
    across(all_of(share_cols_hist),
           ~ weighted.mean(.x, w = wt_hh, na.rm = TRUE)),
    total_housing_units_cen = sum(total_housing_units_cen, na.rm = TRUE),
    .groups = "drop"
  )

# --- Reconstruct geographic identifiers from GEOID_2020 ---
df_hist <- df_hist %>%
  mutate(
    State      = as.numeric(str_sub(GEOID_2020,  1,  2)),
    County     = as.numeric(str_sub(GEOID_2020,  3,  5)),
    Tract      = as.numeric(str_sub(GEOID_2020,  6, 11)),
    BlockGroup = as.numeric(str_sub(GEOID_2020, 12, 12))
  ) %>%
  select(-GEOID_2020)

# --- Productivity adjustment for historical bins (if requested) ---
# Applies only W_j rescaling (no housing price blend -- AMWBE001 not used
# for historical, and the placebo test only needs the pooled bins anyway).
if (adjust_productivity) {

  hist_prod <- read_dta("DataV2/US_Data/Output/CityProd_individual_historical.dta") %>%
    select(CBSA, PooledWage)

  # CBSA comes from SampleGeography (2020 geography, same CBSA definitions)
  SampleGeo_hist <- read_dta("DataV2/US_Data/Output/SampleGeography.dta") %>%
    select(State, County, Tract, BlockGroup, CBSA)

  df_hist <- left_join(df_hist, SampleGeo_hist,
                       by = c("State", "County", "Tract", "BlockGroup")) %>%
             left_join(hist_prod, by = "CBSA")

  rm(SampleGeo_hist, hist_prod)

  # Pure productivity rescaling: scale_factor = W_j (alpha = 1, no price blend)
  hist_bin_cols   <- paste0("Pooled_Ability_bin_", 1:7)
  hist_share_mat  <- as.matrix(df_hist[, hist_bin_cols])
  hist_scale_vec  <- df_hist$PooledWage

  df_hist[, hist_bin_cols] <- t(mapply(
    function(i) rescale_bin_shares(hist_share_mat[i, ], hist_scale_vec[i]),
    seq_len(nrow(df_hist))
  ))

  df_hist <- df_hist %>% select(-CBSA, -PooledWage)
}

# --- Population counts (bin share x census housing units) ---
# Computed after any productivity adjustment so counts reflect adjusted shares.
for (i in 1:7) {
  df_hist[[paste0("Population_type_", i)]] <-
    df_hist[[paste0("Pooled_Ability_bin_", i)]] * df_hist$total_housing_units_cen
}

# --- Save ---
df_hist %>%
  write_dta("DataV2/US_Data/Output/LocalAbilityDistributions_historical.dta")

rm(list = ls())
