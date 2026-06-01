library(sf)
library(haven) #Reading stata.dta files
library(dplyr)
library(readr)
library(collapse)
library(stringr)
library(labelled)
library(ggplot2)
library(estimatr)
library(rlang)


#Date created: December 17th, 2022
#Merges measures of lot size stringency for use with the facts and other uses in different programs.
#Requires output from NaNDA_Construct.R and assign_Regulation.do

###_________PARAMETERS_________########
CleanLotSize <- 2 #parameter for censoring minimum lot size estimates that are implausibly large.
                  #Facts are robust to a large range of these parameters, including == Inf

#PART 1:______________________________________________________________________
#Choose MAIN CLUSTERING DEFINITION from analysis__________(THIS IS A PARAMETER)
#This choice comes from the validate_Regulation.R results,
#where we choose these hyperparameters to minimize error between hand-collected minimum lot size data and our estimates.
Main_alpha        <- "0.5"
Main_minClust     <- "5"
Main_municipality <- "CORELOGIC"
#______________________________________________________________________________

#Loading facts dataset.
load(file = "DataV2/US_Data/Output/Constructed_Block.Rdata")
for (col in c("State", "County", "Tract", "BlockGroup")) {
  US_BLOCK[[col]] <- as.double(US_BLOCK[[col]])
}

#Importing all clustering definitions in from our dataset.
filelist   <- list.files("DataV2/CoreLogic/Output")
e.filelist <- filelist[grepl("Regulation_measurements", filelist, fixed = TRUE)]

Regulation <- list()
for (file in e.filelist) {
  Regulation <- append(Regulation, list(read_dta(paste0("DataV2/CoreLogic/Output/", file))))
}

#Loading: main (desired) clustering definition as standalone data frame.
Main_regulation_index <- which(e.filelist == paste0("Regulation_measurements_alpha_",
                                                    Main_alpha, "_minClust", Main_minClust, "_", Main_municipality,
                                                    ".dta"))
Main_regulation <- Regulation[[Main_regulation_index]]
Main_regulation <- Main_regulation %>% dplyr::select(
  State, County, Tract, BlockGroup, CBSA, Assigned_municipality,
  Assigned_geocoded_municipality, Assigned_zoningcode, ZoningDistrictID,
  UnitDensityRestriction, UnitDensityRestriction_post1940, UnitDensityRestriction_post1970,
  starts_with("LandValueDensity"),
  IncomeStringency, IncomeStringency_preCovid, regulated_housingUnit_share,
  frac_units_below_mode,
  MedLotSize_minimum_struct, ends_with("eLotSize"))

#Note: there are some selection issues here that come from the CoreLogic coverage vs the entire sample of 196,204 block groups.
US_BLOCK <- left_join(US_BLOCK, Main_regulation, by = c("State", "County", "Tract", "BlockGroup", "CBSA"))

# Historical income stringency: same formula as IncomeStringency but using historical land values and historical ACS regulated share.
# Assume regulation essentially remains fixed over time.
# IncomeStringency = LandValueDensity * UnitDensityRestriction * regulated_housingUnit_share (see assign_Regulation.R)
US_BLOCK["IncomeStringency_hist"] <- US_BLOCK$LandValueDensity_hist * US_BLOCK$UnitDensityRestriction * US_BLOCK$ACS_regulated_housing_share_hist
US_BLOCK$IncomeStringency_hist[!is.na(US_BLOCK$ACS_regulated_housing_share_hist) & US_BLOCK$ACS_regulated_housing_share_hist == 0] <- 0

# Vintage income stringency: modes and land value density computed from post-1940 and post-1970 lots only.
# LandValueDensity_post1940/_post1970 are evaluated at the vintage-specific modal lot size
# (and the structure type that drives each vintage UDR), so they correctly reflect the
# land value per acre at the implied minimum lot size for those vintages.
US_BLOCK["IncomeStringency_post1940"] <- US_BLOCK$LandValueDensity_post1940 * US_BLOCK$UnitDensityRestriction_post1940 * US_BLOCK$regulated_housingUnit_share
US_BLOCK$IncomeStringency_post1940[!is.na(US_BLOCK$regulated_housingUnit_share) & US_BLOCK$regulated_housingUnit_share == 0] <- 0

US_BLOCK["IncomeStringency_post1970"] <- US_BLOCK$LandValueDensity_post1970 * US_BLOCK$UnitDensityRestriction_post1970 * US_BLOCK$regulated_housingUnit_share
US_BLOCK$IncomeStringency_post1970[!is.na(US_BLOCK$regulated_housingUnit_share) & US_BLOCK$regulated_housingUnit_share == 0] <- 0

# Adjusted regulated housing share: treat units on lots below the minimum lot size as
# "unregulated" because they are non-conforming structures that already exist below the binding constraint.
# frac_units_below_mode: share of 1-4 unit parcels on lots smaller than the measured mode for the zoning district.
# Where frac_units_below_mode is NA (no CoreLogic parcel data), fall back to zero adjustment.
frac_below <- pmin(1, pmax(0, ifelse(is.na(US_BLOCK$frac_units_below_mode), 0, US_BLOCK$frac_units_below_mode)))
US_BLOCK["regulated_housingUnit_share_adj"] <- US_BLOCK$regulated_housingUnit_share * (1 - frac_below)
rm(frac_below)

US_BLOCK["IncomeStringency_adjshare"] <- US_BLOCK$LandValueDensity_matched * US_BLOCK$UnitDensityRestriction * US_BLOCK$regulated_housingUnit_share_adj
US_BLOCK$IncomeStringency_adjshare[!is.na(US_BLOCK$regulated_housingUnit_share_adj) & US_BLOCK$regulated_housingUnit_share_adj == 0] <- 0

# Censoring: when the estimated mode > CleanLotSize * median lot size, replace UDR with the median.
# For income stringency measures, rescale by (median / UDR) to reflect the replaced UDR without changing LandValueDensity.
# Each pair maps an income stringency variable to the UDR column used in its computation (needed for correct rescaling).
censor_mask <- !is.na(US_BLOCK$UnitDensityRestriction) & !is.na(US_BLOCK$MedLotSize_minimum_struct) &
               US_BLOCK$UnitDensityRestriction > CleanLotSize * US_BLOCK$MedLotSize_minimum_struct
print(paste0("There are ", sum(censor_mask), " block groups that will be censored by cleaning of lot size"))

US_BLOCK["UnitDensityRestriction_cl"] <- US_BLOCK$UnitDensityRestriction
US_BLOCK$UnitDensityRestriction_cl[censor_mask] <- US_BLOCK$MedLotSize_minimum_struct[censor_mask]

is_udr_pairs <- list(
  c("IncomeStringency",          "UnitDensityRestriction"),
  c("IncomeStringency_preCovid", "UnitDensityRestriction"),
  c("IncomeStringency_hist",     "UnitDensityRestriction"),
  c("IncomeStringency_post1940", "UnitDensityRestriction_post1940"),
  c("IncomeStringency_post1970", "UnitDensityRestriction_post1970"),
  c("IncomeStringency_adjshare", "UnitDensityRestriction")
)
for (pair in is_udr_pairs) {
  var <- pair[1]; udr_col <- pair[2]; cl_var <- paste0(var, "_cl")
  US_BLOCK[[cl_var]] <- US_BLOCK[[var]]
  US_BLOCK[[cl_var]][censor_mask] <- US_BLOCK[[var]][censor_mask] *
    (US_BLOCK$MedLotSize_minimum_struct[censor_mask] / US_BLOCK[[udr_col]][censor_mask])
}

# Demean by CBSA for each type for facts.
# demeaned_stringency_raw uses uncleaned UDR for robustness; all others use _cl versions.
demean_pairs <- list(
  c("IncomeStringency_cl",          "demeaned_stringency"),
  c("IncomeStringency_preCovid_cl", "demeaned_stringency_precovid"),
  c("IncomeStringency_hist_cl",     "demeaned_stringency_hist"),
  c("UnitDensityRestriction_cl",    "demeaned_densrestriction"),
  c("IncomeStringency",             "demeaned_stringency_raw"),
  c("IncomeStringency_post1940_cl", "demeaned_stringency_post1940"),
  c("IncomeStringency_post1970_cl", "demeaned_stringency_post1970"),
  c("IncomeStringency_adjshare_cl", "demeaned_stringency_adjshare")
)
for (pair in demean_pairs) {
  src <- pair[1]; tgt <- pair[2]
  US_BLOCK <- US_BLOCK %>% group_by(CBSA) %>%
    mutate(!!tgt := !!sym(src) - mean(!!sym(src), na.rm = TRUE))
}
rm(Main_regulation)

#Constructing Lat/Lon coordinates for use with other programs
US_BLOCK <- st_as_sf(US_BLOCK)
US_BLOCK <- st_centroid(US_BLOCK)
US_BLOCK <- st_transform(US_BLOCK, crs = 4269)
US_BLOCK <- cbind(US_BLOCK, st_coordinates(US_BLOCK))
US_BLOCK <- rename(US_BLOCK, Lon = X, Lat = Y)

#Saving to STATA for use with other programs (namely the structural IV estimation + assigning data to the counterfactuals)
US_BLOCK <- US_BLOCK %>% st_drop_geometry() %>% rename(
  dm_car_transport_share          = demeaned_car_transport_share,
  dm_car_transport_share_hist     = demeaned_car_transport_share_hist,
  dm_public_transport_share       = demeaned_public_transport_share,
  dm_public_transport_share_hist  = demeaned_public_transport_share_hist,
  dm_regulated_housing_share_hist = demeaned_regulated_housing_share_hist)
write_dta(US_BLOCK, "DataV2/US_Data/Output/Constructed_Block_V2.dta") #Use this when you need the unit density restriction for other programs!

#Saving raw regulation by block group for use with other programs
Regulation_data <- US_BLOCK %>% dplyr::select(State, County, Tract, BlockGroup, CBSA, UnitDensityRestriction, IncomeStringency,
                                              LandValueDensity_matched, LandValueDensity_hist,
                                              regulated_housingUnit_share, regulated_housingUnit_share_adj,
                                              frac_units_below_mode)
write_dta(Regulation_data, "DataV2/US_Data/Output/raw_Regulation_ByBlockGroup.dta")

#NEXT: LOOPING OVER ALL OTHER CLUSTERING DEFINITIONS AND CALCULATING demeaned income stringency. Merging to main dataset.
#These are only for robustness-- to check the facts, and select along clustering parameters to match observed data.
for (index in seq_along(e.filelist)) {

  file   <- e.filelist[index]
  suffix <- sub("Regulation_measurements_", "", file)

  Regulation.file <- Regulation[[index]] %>% select(
    State, County, Tract, BlockGroup, CBSA, IncomeStringency,
    UnitDensityRestriction, MedLotSize_minimum_struct,
    singlefamily_mode, duplex_mode, triplex_mode, quadriplex_mode,
    contains("eLotSize"))

  # Replace UDR with median for implausibly large estimates; rescale IncomeStringency accordingly.
  censor_loop <- !is.na(Regulation.file$UnitDensityRestriction) & !is.na(Regulation.file$MedLotSize_minimum_struct) &
                 Regulation.file$UnitDensityRestriction > CleanLotSize * Regulation.file$MedLotSize_minimum_struct

  Regulation.file["UnitDensityRestriction_cl"] <- Regulation.file$UnitDensityRestriction
  Regulation.file$UnitDensityRestriction_cl[censor_loop] <- Regulation.file$MedLotSize_minimum_struct[censor_loop]

  Regulation.file["IncomeStringency_cl"] <- Regulation.file$IncomeStringency
  Regulation.file$IncomeStringency_cl[censor_loop] <- Regulation.file$IncomeStringency[censor_loop] *
    (Regulation.file$MedLotSize_minimum_struct[censor_loop] / Regulation.file$UnitDensityRestriction[censor_loop])

  Regulation.file <- Regulation.file %>% group_by(CBSA) %>%
    mutate(demeaned_stringency = IncomeStringency_cl - mean(IncomeStringency_cl, na.rm = TRUE))

  names(Regulation.file)[names(Regulation.file) == "demeaned_stringency"]       <- paste0("IS",  suffix)
  names(Regulation.file)[names(Regulation.file) == "UnitDensityRestriction_cl"] <- paste0("uDR", suffix)

  #Labeling modes for each type of structure to pass to validation program; used to choose optimal clustering hyperparameters. 
  for (structures in c("singlefamily", "duplex", "triplex", "quadriplex")) {
    mode_col <- paste0(structures, "_mode")
    med_col  <- paste0(structures, "_med_eLotSize")

    #Censoring at CleanLotSize for validation
    new_censor_loop <- !is.na(Regulation.file[[mode_col]]) & !is.na(Regulation.file[[med_col]]) &
                       Regulation.file[[mode_col]] > CleanLotSize * Regulation.file[[med_col]]
    Regulation.file[[mode_col]][new_censor_loop] <- Regulation.file$MedLotSize_minimum_struct[new_censor_loop]

    names(Regulation.file)[names(Regulation.file) == mode_col] <- paste0(mode_col, suffix)
    names(Regulation.file)[names(Regulation.file) == med_col]  <- paste0(med_col,  suffix)
  }

  #cleaning and putting into one data frame
  Regulation.file <- Regulation.file %>% select(-IncomeStringency, -IncomeStringency_cl, -UnitDensityRestriction, -MedLotSize_minimum_struct)
  US_BLOCK <- left_join(US_BLOCK, Regulation.file, by = c("State", "County", "Tract", "BlockGroup", "CBSA"))
}


#Saving datasets in R format for use with other programs.
save(US_BLOCK, file = "DataV2/US_Data/Output/Constructed_Block_V2.Rdata")

#clear memory
remove(list = ls())
