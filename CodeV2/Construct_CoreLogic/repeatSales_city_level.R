# repeatSales_city_level.R
# Constructs a city-level repeat sales price index measuring log price growth
# from 2008-2012 to 2018-2022. Only properties that transacted in BOTH periods
# ("common properties") contribute to identification.
#
# Output: data/corelogic/repeatSales_city_level.csv
#         data/corelogic/repeatSales_city_level.Rda

library(dplyr)
library(collapse)
library(lfe)
library(haven)

##############################################################################
#  PARAMETERS
##############################################################################

early_start   <- 2008
early_end     <- 2012
late_start    <- 2018
late_end      <- 2022

min_obs_CBSA  <- 100   # minimum repeat-sale pairs required to keep a CBSA

output_path   <- "DataV2/CoreLogic/output/"

##############################################################################
#  1. LOAD DATA
##############################################################################

# Attach CBSA from current assessments (identified by clip)
assessments  <- read_dta(paste0(output_path, "currentAssess_master.dta")) %>%
  select(clip, CBSA, State, County, Tract, BlockGroup) #property identifiers; locations
gc()


transactions <- read_dta(paste0(output_path, "transactions_master.dta"))
transactions_hist <- read_dta(paste0(output_path, "transactions_master_historical.dta"))

transactions <- inner_join(transactions, assessments, by = "clip")
transactions_hist <- inner_join(transactions_hist, assessments, by = "clip")
gc()

##############################################################################
#  2. FILTER transactions TO THE TWO PERIODS (groups of 4 years to maximize sample size)
##############################################################################

transactions <- transactions %>%
  filter(
    (yearSold >= early_start & yearSold <= early_end) |
    (yearSold >= late_start  & yearSold <= late_end)
  ) %>%
  filter(!is.na(saleamount) & saleamount > 0 & !is.na(CBSA))

transactions_hist <- transactions_hist %>%
  filter(
    (yearSold >= early_start & yearSold <= early_end) |
      (yearSold >= late_start  & yearSold <= late_end)
  ) %>%
  filter(!is.na(saleamount) & saleamount > 0 & !is.na(CBSA))

##############################################################################
#  3. KEEP ONLY COMMON PROPERTIES (present in both periods)
##############################################################################

clips_early  <- transactions_hist %>%
  filter(yearSold >= early_start & yearSold <= early_end) %>%
  distinct(clip)

clips_late   <- transactions %>%
  filter(yearSold >= late_start  & yearSold <= late_end)  %>%
  distinct(clip)

clips_common <- inner_join(clips_early, clips_late, by = "clip")

transactions <- inner_join(transactions, clips_common, by = "clip")
transactions_hist <- inner_join(transactions_hist, clips_common, by = "clip")

rm(clips_early, clips_late, clips_common)
gc()

transactions <- dplyr::bind_rows(transactions, transactions_hist) #conflicting value labels, don't care


cat("Repeat-sale observations:", nrow(transactions), "\n")
cat("Unique properties (clips):", n_distinct(transactions$clip), "\n")
cat("Unique CBSAs:", n_distinct(transactions$CBSA), "\n")

rm(transactions_hist)

##############################################################################
#  4. REPEAT SALES REGRESSION: partial out clip and year-month FEs
##############################################################################

# Time fixed effect at the year-month level captures aggregate price trends
transactions$year_month_FE <- as.factor(paste0(transactions$yearSold, "_",
                                                transactions$monthSold))

# Residuals represent property-level deviations from the national trend,
# net of permanent unobserved property quality (clip FE)
transactions$rep_log_saleamount <- felm(
  log(saleamount) ~ 1 | clip + year_month_FE,
  data = transactions
)$residuals

# Label each transaction as belonging to the early or late period
transactions$period <- ifelse(transactions$yearSold <= early_end, "early", "late")

##############################################################################
#  5. COLLAPSE TO CBSA LEVEL
##############################################################################

# Mean residual log price by CBSA x period
cbsa_period <- collap(transactions,
                      rep_log_saleamount ~ CBSA + period,
                      FUN = fmean)

# Count repeat-sale properties per CBSA (for the minimum-obs filter)
cbsa_counts <- transactions %>%
  group_by(CBSA) %>%
  summarise(n_clips = n_distinct(clip), .groups = "drop")

# Pivot to wide: one row per CBSA
cbsa_early <- cbsa_period %>%
  filter(period == "early") %>%
  select(CBSA, index_early = rep_log_saleamount)

cbsa_late  <- cbsa_period %>%
  filter(period == "late")  %>%
  select(CBSA, index_late  = rep_log_saleamount)

rs_index <- inner_join(cbsa_early, cbsa_late, by = "CBSA") %>%
  mutate(log_price_growth = index_late - index_early) %>%
  left_join(cbsa_counts, by = "CBSA")

rm(cbsa_period, cbsa_early, cbsa_late, cbsa_counts)

# Drop CBSAs with too few repeat-sale pairs; potentially noisy
rs_index <- rs_index %>% filter(n_clips >= min_obs_CBSA)

cat("CBSAs in final index:", nrow(rs_index), "\n")
cat("Summary of log price growth (2008-2012 → 2018-2022):\n")
print(summary(rs_index$log_price_growth)) #negatively skewed gr


##############################################################################
#  7. SAVE OUTPUT
##############################################################################

saveRDS(rs_index,
        paste0("DataV2/US_Data/Output/repeatSales_city_level.Rda"),
        compress = FALSE)

cat("Saved to", " DataV2/US_Data/Output/repeatSales_city_level.Rda", "\n")

rm(list = ls())
