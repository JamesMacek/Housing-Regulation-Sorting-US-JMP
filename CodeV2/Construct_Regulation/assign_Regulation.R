# assign_Regulation.R
#
# Purpose: Constructs minimum lot size (unit density restriction) and income
#          stringency measures of zoning regulation at the block group level.
#
# Translation of assign_Regulation.do to R, extended with:
#   - Song (2025) structural break detection as an alternative UDR estimator
#   - Vintage-stratified modes: all housing, post-1940, post-1970
#   - Count of housing units on lots below the detected structural break
#
# Parallelized over the 30 hyperparameter combinations
# (alpha x min-cluster x municipality definition).
#
# Requires output from cluster_ZoningDistricts.R.
# Date created: March 2026.

library(haven)
library(dplyr)
library(data.table)
library(fixest)       # feols() replaces xtreg ... fe
library(foreach)

# Base data path (project root assumed as working directory, matching other modules)
cl_path <- "DataV2/CoreLogic"

# ─────────────────────────────────────────────────────────────────────────────
# PART 1: Load and clean CoreLogic assessment data
# ─────────────────────────────────────────────────────────────────────────────
props <- as.data.table(
  read_dta(file.path(cl_path, "output/currentAssess_master.dta"),
           col_select = c("clip", "landusecode", "propertyindicatorcode",
                          "numberofunits", "acres", "landsquarefootage",
                          "yearbuilt", "effectiveyearbuilt",
                          "State", "County", "Tract", "BlockGroup", "CBSA"))
)

# Fill missing acreage from square footage
props[is.na(acres) & !is.na(landsquarefootage), acres := landsquarefootage / 43560]

# Drop very small parcels (< ~100 sq ft; likely not real housing parcels)
props <- props[acres >= 0.0023]

# Assign structure type indicators ──────────────────────────────────────────
props[, `:=`(keepind        = 0L,
             singlefamilyind = 0L,
             duplexind       = 0L,
             triplexind      = 0L,
             quadriplexind   = 0L)]

# Single family: propertyindicatorcode == 10 or landusecode == 163
props[propertyindicatorcode == 10 | landusecode == 163,             keepind := 1L]
props[propertyindicatorcode == 10 | landusecode == 163 | numberofunits == 1,
      singlefamilyind := 1L]

# Duplex
props[propertyindicatorcode == 21 | landusecode == 115, keepind := 1L]
props[landusecode == 115 | numberofunits == 2,          duplexind := 1L]

# Triplex and quadriplex
props[landusecode == 165 | landusecode == 151,           keepind := 1L]
props[landusecode == 165 | numberofunits == 3,           triplexind := 1L]
props[landusecode == 151 | numberofunits == 4,           quadriplexind := 1L]

# Any property with <= 4 reported units
props[!is.na(numberofunits) & numberofunits <= 4, keepind := 1L]

# Drop mobile homes (landusecodes 135–137)
props <- props[!(landusecode >= 135 & landusecode <= 137)]

# Keep only regulated structures
props <- props[keepind == 1]
props[, keepind := NULL]

# Effective year built: use yearbuilt, fall back to effectiveyearbuilt otherwise
props[, year_built_eff := fifelse(!is.na(yearbuilt), yearbuilt, effectiveyearbuilt)]

# Implied units per property (for counting units below structural break later)
props[, implied_units := fcase(
  !is.na(numberofunits) & numberofunits >= 1 & numberofunits <= 4, as.integer(numberofunits),
  quadriplexind == 1,   4L,
  triplexind    == 1,   3L,
  duplexind     == 1,   2L,
  default               = 1L
)]

kept_props <- copy(props)
rm(props)

#Diagnostics: print yearbuilteff 
#base::print(summary(lm(year_built_eff ~ yearbuilt, data = kept_props))) #R^2 of virtually one


# ─────────────────────────────────────────────────────────────────────────────
# PART 2: Block group level lot stats (fallback modes and median lot sizes)
# ─────────────────────────────────────────────────────────────────────────────
structure_list  <- c("singlefamily", "duplex", "triplex", "quadriplex")
structure_inds  <- c("singlefamilyind", "duplexind", "triplexind", "quadriplexind")
structure_units <- 1:4

# Mode helper: returns smallest mode when there are ties (matches Stata minmode function)
mode_minmode <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0L) return(NA_real_)
  tbl <- table(x)                           # table() sorts names ascending
  as.numeric(names(tbl)[tbl == max(tbl)][1])
}

# ── Song (2025) structural break helpers ────────────────────────────────────
# Defined here so they are available for the block group fallback below (Part 2)
# and exported to parallel workers (Part 6).
#
# Adapted from Song (2025) replication package.
# Fits a piecewise polynomial regression to the empirical CDF of lot sizes to
# detect the minimum-lot-size regulation as a structural break ("kink") in the
# CDF. Under a binding minimum lot size, the CDF is concave below the
# regulation threshold and changes slope above it.
#
# Arguments:
#   dt      - data.table with columns y_var (CDF value), x_var (lot size),
#             p_var (frequency weight = count at each unique lot size / total N)
#   x_break - candidate break point (acres)
#   x_log   - if TRUE, transform x to log scale before fitting
#   p_order - polynomial order for piecewise regression (default 1 = linear)
#
# Returns list(rss = weighted RSS at this break point)

fit_break_song <- function(dt, y_var = "cump", x_var = "x", p_var = "p",
                            x_break, x_log = TRUE, p_order = 1L) {

  dt_l <- dt[get(x_var) <  x_break, .SD, .SDcols = c(y_var, x_var, p_var)]
  dt_r <- dt[get(x_var) >= x_break, .SD, .SDcols = c(y_var, x_var, p_var)]

  if (nrow(dt_l) == 0L || nrow(dt_r) == 0L) return(list(rss = Inf))

  setnames(dt_l, c("y_temp", "x_temp", "p_temp"))
  setnames(dt_r, c("y_temp", "x_temp", "p_temp"))

  enough_l <- nrow(dt_l) > p_order + 1L
  enough_r <- nrow(dt_r) > p_order + 1L

  if (x_log) {
    if (any(dt_l$x_temp <= 0) || any(dt_r$x_temp <= 0)) return(list(rss = Inf))
    dt_l[, x_temp := log(x_temp)]
    dt_r[, x_temp := log(x_temp)]
  }

  reg_form <- as.formula(paste0("y_temp ~ poly(x_temp, ", p_order, ", raw = TRUE)"))

  fit_side <- function(side_dt, do_fit) {
    if (do_fit) {
      tryCatch(
        fitted(lm(reg_form, data = side_dt, weights = side_dt$p_temp)),
        error = function(e) side_dt$y_temp
      )
    } else {
      side_dt$y_temp
    }
  }

  dt_l[, y_fit := fit_side(dt_l, enough_l)]
  dt_r[, y_fit := fit_side(dt_r, enough_r)]

  dt_all <- rbindlist(list(dt_l, dt_r))
  dt_all[, residual := y_temp - y_fit]

  list(rss = dt_all[, sum(residual^2 * p_temp)])
}


# Detects the structural break in the lot size CDF for a group of properties.
#
# Arguments:
#   lots        - numeric vector of lot sizes (acres)
#   p_order     - polynomial order passed to fit_break_song (default 1)
#   n_candidates- number of candidate break points on the quantile grid
#   min_obs     - minimum observations required to attempt estimation
#
# Returns list(break_point = estimated minimum lot size in acres,
#              rss_at_break = RSS at the selected break)

song_structural_break <- function(lots, p_order = 1L, n_candidates = 30L,
                                   min_obs = 15L) {
  lots <- lots[!is.na(lots) & lots > 0]
  n    <- length(lots)
  if (n < min_obs) return(list(break_point = NA_real_, rss_at_break = NA_real_))

  lots_sorted <- sort(lots)

  dt <- data.table(x = lots_sorted, rank = seq_len(n))
  dt[, cump := rank / n]
  dt_agg <- dt[, .(cump = max(cump), p = .N / n), by = x]

  if (nrow(dt_agg) < 4L) return(list(break_point = NA_real_, rss_at_break = NA_real_))

  candidates <- unique(quantile(lots_sorted,
                                probs = seq(0.05, 0.75, length.out = n_candidates)))
  if (length(candidates) == 0L) return(list(break_point = NA_real_, rss_at_break = NA_real_))

  rss_vec <- vapply(candidates, function(xb) {
    tryCatch(
      fit_break_song(copy(dt_agg), x_break = xb, p_order = p_order)$rss,
      error = function(e) Inf
    )
  }, numeric(1L))

  best <- which.min(rss_vec)
  list(break_point  = candidates[best],
       rss_at_break = rss_vec[best])
}

blkgrp_lotstats <- kept_props[, .(State, County, Tract, BlockGroup, CBSA,
                                   acres, singlefamilyind, duplexind,
                                   triplexind, quadriplexind)]

for (i in seq_along(structure_list)) {
  sname  <- structure_list[i]
  sind   <- structure_inds[i]
  sunits <- structure_units[i]

  # Median lot size for this structure type within block group
  med_dt <- blkgrp_lotstats[get(sind) == 1,
                              .(med_val = median(acres, na.rm = TRUE)),
                              by = .(State, County, Tract, BlockGroup)]
  setnames(med_dt, "med_val", paste0(sname, "_med_eLotSize"))
  blkgrp_lotstats <- merge(blkgrp_lotstats, med_dt,
                            by = c("State", "County", "Tract", "BlockGroup"), all.x = TRUE)

  # Mode lot size (per unit) for this structure type within block group
  # Used as fallback for block groups not assigned to a zoning district
  mode_dt <- blkgrp_lotstats[get(sind) == 1,
                               .(mode_val = mode_minmode(acres) / sunits),
                               by = .(State, County, Tract, BlockGroup)]
  setnames(mode_dt, "mode_val", paste0(sname, "_blkgrp_m"))
  blkgrp_lotstats <- merge(blkgrp_lotstats, mode_dt,
                            by = c("State", "County", "Tract", "BlockGroup"), all.x = TRUE)
}


# Collapse to block group level (means are constant within BG after the by= above)
elotsize_cols <- grep("_med_eLotSize$|_blkgrp_m$|^StructuralBreak_blkgrp$",
                      names(blkgrp_lotstats), value = TRUE)
blkgrp_lotstats <- blkgrp_lotstats[, lapply(.SD, function(x) mean(x, na.rm = TRUE)),
                                    by = .(State, County, Tract, BlockGroup, CBSA),
                                    .SDcols = elotsize_cols]

saveRDS(blkgrp_lotstats, file.path(cl_path, "temp/temp_blkgrp_lotstats.rds"))
rm(blkgrp_lotstats, med_dt, mode_dt)

# ─────────────────────────────────────────────────────────────────────────────
# PART 3A: Contemporary transactions — estimate land value density slope
# ─────────────────────────────────────────────────────────────────────────────
transactions <- as.data.table(
  read_dta(file.path(cl_path, "output/transactions_master.dta"))
)

# Inner join: properties × transactions (joinby equivalent; many-to-many on clip)
prop_trans <- merge(kept_props[, .(clip, State, County, Tract, BlockGroup, CBSA, acres)],
                    transactions, by = "clip", all = FALSE)
rm(transactions)

# Keep most recent transaction per (clip, pre/post COVID split)
prop_trans[, PreCovidIndicator := as.integer(yearSold <= 2019)]
prop_trans[, max_timeSold := max(100L * yearSold + monthSold, na.rm = TRUE),
           by = .(clip, PreCovidIndicator)]
prop_trans <- prop_trans[100L * yearSold + monthSold == max_timeSold | is.na(max_timeSold)]
prop_trans <- unique(prop_trans, by = c("clip", "PreCovidIndicator"))

# Inflate to 2020 USD using official rates;
prop_trans[yearSold == 2016, saleamount := saleamount * 1.0784]
prop_trans[yearSold == 2017, saleamount := saleamount * 1.0559]
prop_trans[yearSold == 2018, saleamount := saleamount * 1.03  ]
prop_trans[yearSold == 2019, saleamount := saleamount * 1.023 ]
prop_trans[yearSold == 2021, saleamount := saleamount * (1 - 0.0449)]
prop_trans[yearSold == 2022, saleamount := saleamount * (1 - 0.1307)]

# Block group summary statistics
prop_trans[, median_lotsize    := median(acres,      na.rm = TRUE), by = .(State, County, Tract, BlockGroup)]
prop_trans[, median_saleamount := median(saleamount, na.rm = TRUE), by = .(State, County, Tract, BlockGroup)]

# Pre-COVID median: compute on subset, then broadcast to all rows for that BG
prop_trans[, median_saleamount_precov := NA_real_]
prop_trans[PreCovidIndicator == 1,
           median_saleamount_precov := median(saleamount, na.rm = TRUE),
           by = .(State, County, Tract, BlockGroup)]
prop_trans[, median_saleamount_precov := mean(median_saleamount_precov, na.rm = TRUE),
           by = .(State, County, Tract, BlockGroup)]

# Block group FE panel regression per CBSA: saleamount ~ acres | BlockGroupID
prop_trans[, BlockGroupID := .GRP, by = .(State, County, Tract, BlockGroup)]

cbsa_vec <- unique(prop_trans$CBSA)
cbsa_slopes <- rbindlist(lapply(cbsa_vec, function(cbsa_i) {
  dt_i <- prop_trans[CBSA == cbsa_i & !is.na(saleamount) & !is.na(acres)]
  ok   <- nrow(dt_i) >= 10 && uniqueN(dt_i$BlockGroupID) >= 2
  slope <- if (ok) {
    tryCatch(coef(feols(saleamount ~ acres | BlockGroupID, data = dt_i))["acres"],
             error = function(e) NA_real_)
  } else NA_real_
  data.table(CBSA = cbsa_i, saleamount_slope = slope)
}))

# Collapse property-transaction data to block group level
bg_current <- prop_trans[, .(median_lotsize           = first(median_lotsize),
                              median_saleamount        = first(median_saleamount),
                              median_saleamount_precov = first(median_saleamount_precov)),
                          by = .(State, County, Tract, BlockGroup, CBSA)]
bg_current <- merge(bg_current, cbsa_slopes, by = "CBSA", all.x = TRUE)

saveRDS(bg_current, file.path(cl_path, "temp/temp_est_landval_current.rds"))
rm(prop_trans)

# ─────────────────────────────────────────────────────────────────────────────
# PART 3B: Historical transactions
# ─────────────────────────────────────────────────────────────────────────────
transactions_hist <- as.data.table(
  read_dta(file.path(cl_path, "output/transactions_master_historical.dta"))
)

prop_trans_hist <- merge(kept_props[, .(clip, State, County, Tract, BlockGroup, CBSA, acres)],
                          transactions_hist, by = "clip", all = FALSE)
rm(transactions_hist)

# Keep most recent historical transaction per clip
prop_trans_hist[, max_timeSold := max(100L * yearSold + monthSold, na.rm = TRUE), by = clip]
prop_trans_hist <- prop_trans_hist[100L * yearSold + monthSold == max_timeSold | is.na(max_timeSold)]
prop_trans_hist <- unique(prop_trans_hist, by = "clip")

# Inflate to 2010 USD
prop_trans_hist[yearSold == 2008, saleamount := saleamount * 1.03]
prop_trans_hist[yearSold == 2009, saleamount := saleamount * 1.03]
prop_trans_hist[yearSold == 2011, saleamount := saleamount * 0.98]
prop_trans_hist[yearSold == 2012, saleamount := saleamount * 0.96]

prop_trans_hist[, median_saleamount_hist := median(saleamount, na.rm = TRUE),
                by = .(State, County, Tract, BlockGroup)]
prop_trans_hist[, median_lotsize_tmp := median(acres, na.rm = TRUE),
                by = .(State, County, Tract, BlockGroup)]

bg_hist <- prop_trans_hist[, .(median_saleamount_hist = first(median_saleamount_hist),
                                median_lotsize_tmp     = first(median_lotsize_tmp)),
                             by = .(State, County, Tract, BlockGroup, CBSA)]
rm(prop_trans_hist)

# Merge historical and contemporary block group data
bg_landval_full <- merge(bg_hist, bg_current,
                          by = c("State", "County", "Tract", "BlockGroup", "CBSA"), all = TRUE)
bg_landval_full[is.na(median_lotsize), median_lotsize := median_lotsize_tmp]
bg_landval_full[, median_lotsize_tmp := NULL]

# Fill missing slopes: use CBSA-median slope for block groups not covered
# by contemporary transactions (mirrors Stata's bysort CBSA: replace slope=slope[1])
cbsa_med_slope <- cbsa_slopes[!is.na(saleamount_slope),
                               .(cbsa_slope_fill = median(saleamount_slope, na.rm = TRUE)),
                               by = CBSA]
bg_landval_full <- merge(bg_landval_full, cbsa_med_slope, by = "CBSA", all.x = TRUE)
bg_landval_full[is.na(saleamount_slope), saleamount_slope := cbsa_slope_fill]
bg_landval_full[, cbsa_slope_fill := NULL]

saveRDS(bg_landval_full, file.path(cl_path, "temp/temp_landval_full.rds"))
rm(bg_current, bg_hist, cbsa_slopes)

# ─────────────────────────────────────────────────────────────────────────────
# PART 4: ACS variables
# ─────────────────────────────────────────────────────────────────────────────
acs_raw <- fread("DataV2/US_Data/NHGIS/nhgis_20205_blck_grp.csv")

acs <- acs_raw[, .(
  State    = STATEA,
  County   = COUNTYA,
  Tract    = TRACTA,
  BlockGroup = BLKGRPA,
  regulated_housingUnit_share = (AMU5E003 + AMU5E004 + AMU5E005 + AMU5E006 +
                                   AMU5E014 + AMU5E015 + AMU5E016 + AMU5E017) / AMU5E001,
  median_ACS_houseval  = AMWBE001,
  average_ACS_houseval = AMWEE001 / AMU5E001,
  SampledHousingUnitsACS = AMU5E001
)]
rm(acs_raw)

saveRDS(acs, file.path(cl_path, "temp/temp_acs.rds"))

# Save a slim version of kept_props for the parallel workers.
# clip/landusecode/propertyindicatorcode/numberofunits/landsquarefootage/
# yearbuilt/effectiveyearbuilt are all consumed before this point and are not
# referenced inside the parallel loop, so they are dropped here to keep the
# RDS small enough to deserialise efficiently across workers.
kept_props <- kept_props[, .(State, County, Tract, BlockGroup, CBSA,
                              acres, singlefamilyind, duplexind,
                              triplexind, quadriplexind,
                              year_built_eff, implied_units)]
saveRDS(kept_props, file.path(cl_path, "temp/temp_kept_props.rds"))



# ─────────────────────────────────────────────────────────────────────────────
# PART 5: Hyperparameter grids (must match cluster_ZoningDistricts.R)
# ─────────────────────────────────────────────────────────────────────────────
alpha_grid        <- c("0.5", "0.75", "0.95")
min_Clust_grid    <- c("5", "25", "100")
cluster_type_grid <- c("CORELOGIC", "GEOCODED")

param_grid <- expand.grid(alpha        = alpha_grid,
                           min_Clust    = min_Clust_grid,
                           cluster_type = cluster_type_grid,
                           stringsAsFactors = FALSE)
param_grid <- bind_rows(param_grid, c("0.5", "1", "CORELOGIC") %>% setNames(c("alpha", "min_Clust", "cluster_type")))
#only do one min_Clust1 cluster size, as the exact same clusters exist for all other parameters if min_Clust_grid = 1

# Main specification — matches Merge_stringency.R validated on future runs of the data. 
#        Used to calculate Song's structural break algorithm to test similarities between either approach. 
Main_alpha       <- "0.5"
Main_minClust    <- "5"
Main_municipality <- "CORELOGIC"

# Vintage definitions for mode stratification (Song 2025 robustness)
# NULL = no filter (all housing)
vintage_list <- list(
  all      = NULL,
  post1940 = quote(!is.na(year_built_eff) & year_built_eff > 1940),
  post1970 = quote(!is.na(year_built_eff) & year_built_eff > 1970)
)


#kept_props <- readRDS(file.path(cl_path, "temp/temp_kept_props.rds"))
gc()

# ─────────────────────────────────────────────────────────────────────────────
# PART 6: Parallel loop over the 30 hyperparameter combinations
# ─────────────────────────────────────────────────────────────────────────────
foreach(
  row_i        = seq_len(nrow(param_grid)),
  .packages    = c("haven", "data.table", "fixest"),
  .export      = c("mode_minmode", "song_structural_break", "fit_break_song",
                   "structure_list", "structure_inds", "structure_units",
                   "vintage_list", "cl_path",
                   "Main_alpha", "Main_minClust", "Main_municipality")
) %do% { #can't parallelize; not enough memory

  alpha_choice <- param_grid$alpha[row_i]
  min_Clust    <- param_grid$min_Clust[row_i]
  cluster_type <- param_grid$cluster_type[row_i]

  # Read pre-processed data from disk (avoids serialising large objects per worker)
  blkgrp_stats  <- readRDS(file.path(cl_path, "temp/temp_blkgrp_lotstats.rds"))
  bg_landval    <- readRDS(file.path(cl_path, "temp/temp_landval_full.rds"))
  acs           <- readRDS(file.path(cl_path, "temp/temp_acs.rds"))
  gc()

  # ── 7a. Load zoning district assignments ───────────────────────────────────
  zoning_file <- file.path(
    cl_path, "output",
    paste0("ConstructedZoningDistricts_alpha_", alpha_choice,
           "_minClust", min_Clust, "_", cluster_type, ".dta")
  )
  zoning <- as.data.table(
    read_dta(zoning_file,
             col_select = c("State", "County", "Tract", "BlockGroup", "CBSA",
                            "CBSA_NAME", "ZoningDistrictID",
                            "Assigned_municipality",
                            "Assigned_geocoded_municipality",
                            "Assigned_zoningcode"))
  )

  municipality_dfn <- if (cluster_type == "CORELOGIC") {
    "Assigned_municipality"
  } else {
    "Assigned_geocoded_municipality"
  }

  # Only run Song structural break on the main specification
  is_main_spec <- (alpha_choice == Main_alpha &&
                   min_Clust    == Main_minClust &&
                   cluster_type == Main_municipality)


  # Grouping variables that define a zoning district (mirror .do file bysort)
  by_district <- c("CBSA", municipality_dfn, "Assigned_zoningcode", "ZoningDistrictID")

  # ── 7b. Merge properties with zoning assignments ───────────────────────────
  props_z <- merge(kept_props, zoning,
                   by = c("State", "County", "Tract", "BlockGroup", "CBSA"),
                   all.x = TRUE)

  # Merge in block group fallback mode columns
  fallback_cols <- c("State", "County", "Tract", "BlockGroup",
                     grep("_blkgrp_m$", names(blkgrp_stats), value = TRUE))
  
  props_z <- merge(props_z, blkgrp_stats[, ..fallback_cols],
                   by = c("State", "County", "Tract", "BlockGroup"), all.x = TRUE)

  # ── 7c. Compute modes per zoning district, by structure type and vintage ───
  #
  # For each combination of (structure type, vintage):
  #   - Restrict to rows where the structure indicator == 1 and the vintage filter passes
  #   - Compute the mode of lot sizes (in acres per unit) within each zoning district
  #   - Assign to every property in that district; fall back to block group mode
  #     for unassigned block groups (only for the "all" vintage, matching .do file)

  for (vname in names(vintage_list)) {
    vfilter <- vintage_list[[vname]]

    for (i in seq_along(structure_list)) {
      sname  <- structure_list[i]
      sind   <- structure_inds[i]
      sunits <- structure_units[i]
      col_out <- paste0(sname, "_mode", if (vname == "all") "" else paste0("_", vname))

      # Subset: structure type filter + vintage filter + non-missing ZoningDistrictID
      if (is.null(vfilter)) {
        sub_dt <- props_z[get(sind) == 1 & !is.na(ZoningDistrictID),
                          c(by_district, "acres"), with = FALSE]
      } else {
        sub_dt <- props_z[get(sind) == 1 & !is.na(ZoningDistrictID) & eval(vfilter),
                          c(by_district, "acres"), with = FALSE]
      }

      if (nrow(sub_dt) > 0L) {
        mode_dt <- sub_dt[, .(mode_val = mode_minmode(acres) / sunits), by = by_district]
        props_z <- merge(props_z, mode_dt, by = by_district, all.x = TRUE)
        setnames(props_z, "mode_val", col_out)
        # Mirror Stata's bysort...if behaviour: only rows satisfying the structure
        # indicator receive the mode value; all others get NA.
        props_z[get(sind) != 1, (col_out) := NA_real_]
      } else {
        props_z[, (col_out) := NA_real_]
      }

      # For all-housing vintage: fill unassigned block groups with BG-level fallback
      if (vname == "all") {
        bg_fallback <- paste0(sname, "_blkgrp_m")
        if (bg_fallback %in% names(props_z)) {
          props_z[is.na(ZoningDistrictID), (col_out) := get(bg_fallback)]
        }
      }
    }
  }

  # ── 7d. Song (2025) structural break per zoning district ───────────────────
  # Only computed for the main specification (matches Merge_stringency.R).

  if (is_main_spec) {
    sb_input <- props_z[!is.na(ZoningDistrictID),
                         c(by_district, "acres"), with = FALSE]

    if (nrow(sb_input) > 0L) {
      sb_dt <- sb_input[, {
        res <- song_structural_break(acres, p_order = 3L, n_candidates = 30L, min_obs = 15L) #just do simple first order polynomial. 
        list(StructuralBreak = res$break_point)
      }, by = by_district]
      props_z <- merge(props_z, sb_dt, by = by_district, all.x = TRUE)
    } else {
      props_z[, StructuralBreak := NA_real_]
    }

    props_z[, units_below_SB := fcase(
      !is.na(StructuralBreak) & acres < StructuralBreak, implied_units,
      default = 0L
    )]
  }

  # ── 7e. Fraction of regulated units below the mode ─────────────────────────
  # For each property, compute district-level UDR (pmin of base mode columns,
  # identical to 7f but applied before the collapse so we have property-level
  # lot sizes to compare against).  Then flag units whose per-unit lot size
  # falls below that threshold.
  base_mode_cols <- paste0(structure_list, "_mode")
  props_z[, district_UDR := do.call(pmin,
            c(lapply(base_mode_cols, function(x) .SD[[x]]), list(na.rm = TRUE))),
          .SDcols = base_mode_cols]

  props_z[, below_mode_units := fcase(
    !is.na(district_UDR) & !is.na(acres) & !is.na(implied_units) &
      (acres / implied_units) < district_UDR, implied_units,
    default = 0L
  )]

  # ── 7f. Collapse to block group level ──────────────────────────────────────
  all_mode_cols <- grep("_mode", names(props_z), value = TRUE)
  by_bg <- quote(.(State, County, Tract, BlockGroup, CBSA, CBSA_NAME,
                   Assigned_municipality, Assigned_geocoded_municipality,
                   Assigned_zoningcode, ZoningDistrictID))

  if (is_main_spec) {
    bg <- props_z[, c(
      lapply(.SD[, all_mode_cols, with = FALSE], function(x) mean(x, na.rm = TRUE)),
      list(StructuralBreak    = mean(StructuralBreak,   na.rm = TRUE),
           n_units_below_SB   = sum(units_below_SB,     na.rm = TRUE),
           n_units_below_mode = sum(below_mode_units,   na.rm = TRUE),
           n_regulated_units  = sum(implied_units,      na.rm = TRUE))
    ), by = eval(by_bg)]
  } else {
    bg <- props_z[, c(
      lapply(.SD[, all_mode_cols, with = FALSE], function(x) mean(x, na.rm = TRUE)),
      list(n_units_below_mode = sum(below_mode_units,   na.rm = TRUE),
           n_regulated_units  = sum(implied_units,      na.rm = TRUE))
    ), by = eval(by_bg)]
  }

  bg[, frac_units_below_mode := fifelse(n_regulated_units > 0L,
                                        n_units_below_mode / n_regulated_units,
                                        NA_real_)]

  # ── 7f. Unit density restrictions (minimum across structure types) ──────────
  # Main (all-housing vintage)
  main_mode_cols <- paste0(structure_list, "_mode")
  bg[, UnitDensityRestriction :=
       do.call(pmin, c(lapply(main_mode_cols, function(x) .SD[[x]]), list(na.rm = TRUE))),
     .SDcols = main_mode_cols]

  # Post-1940 vintage
  post1940_cols <- paste0(structure_list, "_mode_post1940")
  if (all(post1940_cols %in% names(bg))) {
    bg[, UnitDensityRestriction_post1940 :=
         do.call(pmin, c(lapply(post1940_cols, function(x) .SD[[x]]), list(na.rm = TRUE))),
       .SDcols = post1940_cols]
  }

  # Post-1970 vintage
  post1970_cols <- paste0(structure_list, "_mode_post1970")
  if (all(post1970_cols %in% names(bg))) {
    bg[, UnitDensityRestriction_post1970 :=
         do.call(pmin, c(lapply(post1970_cols, function(x) .SD[[x]]), list(na.rm = TRUE))),
       .SDcols = post1970_cols]
  }

  # ── 7g. Identify which structure type drives the main UDR ──────────────────
  # Merge _med_eLotSize columns first so they are available for MedLotSize_minimum_struct
  eLot_cols <- c("State", "County", "Tract", "BlockGroup",
                 grep("_eLotSize$", names(blkgrp_stats), value = TRUE))
  bg <- merge(bg, blkgrp_stats[, ..eLot_cols],
              by = c("State", "County", "Tract", "BlockGroup"), all.x = TRUE)

  bg[, `:=`(structure_of_UDR = NA_integer_, MedLotSize_minimum_struct = NA_real_)]
  for (i in seq_along(structure_list)) {
    sname    <- structure_list[i]
    col_mode <- paste0(sname, "_mode")
    col_eLot <- paste0(sname, "_med_eLotSize")
    bg[abs(get(col_mode) - UnitDensityRestriction) <= 0.001 & !is.na(get(col_mode)),
       structure_of_UDR := i]
    bg[structure_of_UDR == i,
       MedLotSize_minimum_struct := get(col_eLot) / i]
  }

  # Post-1940 vintage: identify which structure type drives UnitDensityRestriction_post1940
  if ("UnitDensityRestriction_post1940" %in% names(bg)) {
    bg[, structure_of_UDR_post1940 := NA_integer_]
    for (i in seq_along(structure_list)) {
      sname    <- structure_list[i]
      col_mode <- paste0(sname, "_mode_post1940")
      if (col_mode %in% names(bg)) {
        bg[abs(get(col_mode) - UnitDensityRestriction_post1940) <= 0.001 & !is.na(get(col_mode)),
           structure_of_UDR_post1940 := i]
      }
    }
  }

  # Post-1970 vintage: identify which structure type drives UnitDensityRestriction_post1970
  if ("UnitDensityRestriction_post1970" %in% names(bg)) {
    bg[, structure_of_UDR_post1970 := NA_integer_]
    for (i in seq_along(structure_list)) {
      sname    <- structure_list[i]
      col_mode <- paste0(sname, "_mode_post1970")
      if (col_mode %in% names(bg)) {
        bg[abs(get(col_mode) - UnitDensityRestriction_post1970) <= 0.001 & !is.na(get(col_mode)),
           structure_of_UDR_post1970 := i]
      }
    }
  }

  # ── 7h. Merge supplemental data ────────────────────────────────────────────

  bg <- merge(bg, bg_landval,
              by = c("State", "County", "Tract", "BlockGroup", "CBSA"), all.x = TRUE)

  bg <- merge(bg, acs, by = c("State", "County", "Tract", "BlockGroup"), all.x = TRUE)
  bg <- bg[!is.na(State)]   # drop ACS-only rows with no regulation data

  # ── 7i. Outlier control on sale amounts ────────────────────────────────────
  # Block groups with >$1M median in a cheap CBSA (<=$300K median) are
  # replaced with the CBSA median (likely sparse data with luxury outliers)
  for (var in c("median_saleamount", "median_saleamount_precov", "median_saleamount_hist")) {
    cbsa_col <- paste0(var, "_CBSA")
    bg[, (cbsa_col) := median(get(var), na.rm = TRUE), by = CBSA]

    above_1m    <- !is.na(bg[[var]]) & bg[[var]] > 1e6
    cheap_cbsa  <- !is.na(bg[[cbsa_col]]) & bg[[cbsa_col]] <= 3e5
    imputed     <- above_1m & cheap_cbsa

    bg[imputed, (var) := get(cbsa_col)]
    bg[, paste0(var, "_impind") := as.integer(imputed)]
  }

  # ── 7j. Land value density ─────────────────────────────────────────────────
  bg[, saleamount_intercept        := median_saleamount        - saleamount_slope * median_lotsize]
  bg[, saleamount_intercept_precov := median_saleamount_precov - saleamount_slope * median_lotsize]
  bg[, saleamount_intercept_hist   := median_saleamount_hist   - saleamount_slope * median_lotsize]

  # Predicted land value per acre at the implied minimum lot size
  # LVD = (intercept + slope * n_units * UDR) / (n_units * UDR)
  bg[, LandValueDensity_matched :=
       (saleamount_intercept        + saleamount_slope * structure_of_UDR * UnitDensityRestriction) /
       (UnitDensityRestriction * structure_of_UDR)]
  bg[, LandValueDensity_preCovid :=
       (saleamount_intercept_precov + saleamount_slope * UnitDensityRestriction * structure_of_UDR) /
       (UnitDensityRestriction * structure_of_UDR)]
  bg[, LandValueDensity_hist :=
       (saleamount_intercept_hist   + saleamount_slope * UnitDensityRestriction * structure_of_UDR) /
       (UnitDensityRestriction * structure_of_UDR)]

  # Vintage-stratified land value densities: same intercept/slope, but evaluated at the
  # post-1940/post-1970 modal lot size (and possibly a different driving structure type).
  if ("UnitDensityRestriction_post1940" %in% names(bg) && "structure_of_UDR_post1940" %in% names(bg)) {
    bg[, LandValueDensity_post1940 :=
         (saleamount_intercept + saleamount_slope * structure_of_UDR_post1940 * UnitDensityRestriction_post1940) /
         (UnitDensityRestriction_post1940 * structure_of_UDR_post1940)]
  }

  if ("UnitDensityRestriction_post1970" %in% names(bg) && "structure_of_UDR_post1970" %in% names(bg)) {
    bg[, LandValueDensity_post1970 :=
         (saleamount_intercept + saleamount_slope * structure_of_UDR_post1970 * UnitDensityRestriction_post1970) /
         (UnitDensityRestriction_post1970 * structure_of_UDR_post1970)]
  }

  # Censor negative land value predictions at zero
  lvd_cols <- grep("^LandValueDensity", names(bg), value = TRUE)
  for (col in lvd_cols) bg[get(col) < 0, (col) := 0]

  # ── 7k. Measure of R_{i} Income Stringency ──────────────────────────────────────────────────
  bg[!is.na(LandValueDensity_matched),
     IncomeStringency := LandValueDensity_matched * UnitDensityRestriction * regulated_housingUnit_share]
  bg[regulated_housingUnit_share == 0, IncomeStringency := 0]

  bg[!is.na(LandValueDensity_preCovid),
     IncomeStringency_preCovid := LandValueDensity_preCovid * UnitDensityRestriction * regulated_housingUnit_share]
  bg[regulated_housingUnit_share == 0, IncomeStringency_preCovid := 0]

  # Drop block groups with no contemporary transaction data in their CBSA
  bg <- bg[!is.na(median_saleamount_CBSA)]

  # ── 7l. Save ───────────────────────────────────────────────────────────────
  setorder(bg, State, County, Tract, BlockGroup, CBSA)

  outfile <- file.path(
    cl_path, "output",
    paste0("Regulation_measurements_alpha_", alpha_choice,
           "_minClust", min_Clust, "_", cluster_type, ".dta")
  )
  write_dta(bg, outfile)
  NULL
  gc()
}


gc()
rm(list = ls())
