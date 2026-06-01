# Construct_UserCost_BlockGroup.R
# Matches 2020 census block groups to 2010 PUMAs via spatial centroid join,
# then attaches Bishop, Dowling, Kuminoff & Murphy (2025) PUMA-level user cost
# rates for two calibration periods:
#   user_cost_rate_current : 2016-2017 average (pre-TCJA; aligns with 2016-2020 ACS)
#   user_cost_rate_hist    : 2012       (earliest available; aligns with 2008-2012 ACS)
#
# Output: DataV2/US_Data/Output/UserCost_BlockGroup.dta
# Merge keys: State, County, Tract, BlockGroup  (integers, matching Constructed_Block_V2)
#
# DATE CREATED: April 2026

library(sf)
library(dplyr)
library(readr)
library(haven)

# ---- 1. Load shapefiles -------------------------------------------------

bg_sf <- st_read("DataV2/US_Data/Shapefiles/US_blck_grp_2020.shp") %>%
  mutate(
    State      = as.integer(STATEFP),
    County     = as.integer(COUNTYFP),
    Tract      = as.integer(TRACTCE),
    BlockGroup = as.integer(BLKGRPCE)
  ) %>%
  select(State, County, Tract, BlockGroup, geometry)

# 2010 PUMA shapefile (Census TIGER) — variables STATEFP10, PUMACE10
puma_sf <- st_read("DataV2/US_Data/Shapefiles/US_puma_2010.shp") %>%
  mutate(
    statefp = as.integer(STATEFP10),
    puma5ce = as.integer(PUMACE10)
  ) %>%
  select(statefp, puma5ce, geometry)

# ---- 2. Block-group centroids -> PUMA spatial join ----------------------
# NAD83 Conus Albers (EPSG:5070) for accurate area computations
bg_centroids <- bg_sf %>%
  st_transform(5070) %>%
  st_centroid()

puma_proj <- puma_sf %>% st_transform(5070)

# st_within: assign each centroid to the PUMA that contains it.
# A small number of centroids sitting exactly on PUMA borders may be unmatched;
# those are filled with the national fallback below.
bg_puma_xwalk <- st_join(bg_centroids, puma_proj, join = st_intersects) %>%
  st_drop_geometry() %>%
  select(State, County, Tract, BlockGroup, statefp, puma5ce)

n_unmatched_spatial <- sum(is.na(bg_puma_xwalk$statefp))
message(paste0(n_unmatched_spatial, " block group centroids not within any 2010 PUMA ",
               "(boundary cases — will receive national mean UCR)."))

# ---- 3. Load Murphy et al. user cost data --------------------------------
# Columns: statefp (int), puma5ce (int), year, user_cost_rate, wt
ucr <- read_csv(
  "DataV2/US_Data/UserCost_murphy_et_al/ucr_puma_public_v2.csv",
  col_types = cols(
    statefp        = col_integer(),
    puma5ce        = col_integer(),
    year           = col_integer(),
    user_cost_rate = col_double(),
    wt             = col_double()
  )
)

# ---- 4. Collapse UCR to one value per PUMA per calibration period --------

# Current sample (2016-2020 ACS): 2016-2017 pre-TCJA baseline
ucr_current <- ucr %>%
  filter(year %in% 2016:2017) %>%
  group_by(statefp, puma5ce) %>%
  summarise(
    user_cost_rate_current = weighted.mean(user_cost_rate, w = wt, na.rm = TRUE),
    wt                     = sum(wt, na.rm = TRUE),
    .groups = "drop"
  )

# Historical sample (2008-2012 ACS): 2012 (earliest year available)
ucr_hist <- ucr %>%
  filter(year == 2012) %>%
  group_by(statefp, puma5ce) %>%
  summarise(
    user_cost_rate_hist = weighted.mean(user_cost_rate, w = wt, na.rm = TRUE),
    wt                  = sum(wt, na.rm = TRUE),
    .groups = "drop"
  )

# ---- 5. Merge UCR onto crosswalk ----------------------------------------
bg_ucr <- bg_puma_xwalk %>%
  left_join(ucr_current, by = c("statefp", "puma5ce")) %>%
  left_join(ucr_hist,    by = c("statefp", "puma5ce"))

# National (PUMA population-weighted) fallback for any unmatched block groups
national_current <- weighted.mean(ucr_current$user_cost_rate_current, na.rm = TRUE)
national_hist    <- weighted.mean(ucr_hist$user_cost_rate_hist,    na.rm = TRUE)

n_na_current <- sum(is.na(bg_ucr$user_cost_rate_current))
n_na_hist    <- sum(is.na(bg_ucr$user_cost_rate_hist))
message(paste0(n_na_current, " block groups filled with national mean UCR (current): ",
               round(national_current, 4)))
message(paste0(n_na_hist,    " block groups filled with national mean UCR (historical): ",
               round(national_hist, 4)))

bg_ucr$user_cost_rate_current[is.na(bg_ucr$user_cost_rate_current)] <- national_current
bg_ucr$user_cost_rate_hist[is.na(bg_ucr$user_cost_rate_hist)]       <- national_hist

# Diagnostics
message(paste0("Distribution of current UCR  — ",
               "p10: ", round(quantile(bg_ucr$user_cost_rate_current, 0.10), 4), "  ",
               "mean: ", round(mean(bg_ucr$user_cost_rate_current), 4), "  ",
               "p90: ", round(quantile(bg_ucr$user_cost_rate_current, 0.90), 4)))
message(paste0("Distribution of historical UCR — ",
               "p10: ", round(quantile(bg_ucr$user_cost_rate_hist, 0.10), 4), "  ",
               "mean: ", round(mean(bg_ucr$user_cost_rate_hist), 4), "  ",
               "p90: ", round(quantile(bg_ucr$user_cost_rate_hist, 0.90), 4)))

# ---- 6. Save -------------------------------------------------------------
bg_ucr %>%
  select(State, County, Tract, BlockGroup,
         user_cost_rate_current, user_cost_rate_hist) %>%
  write_dta("DataV2/US_Data/Output/UserCost_BlockGroup.dta")

message("Saved: DataV2/US_Data/Output/UserCost_BlockGroup.dta")
