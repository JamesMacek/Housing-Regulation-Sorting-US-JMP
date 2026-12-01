#Loading packages
library(sf)
library(haven)
library(dplyr)
library(readr)
library(collapse)
library(stringr)
library(labelled)
library(rlang)
library(Rfast)
library(ggplot2)
library(matrixStats)

#Date created: Jan 2026
# Validates regulation measurement accuracy against two ground-truth datasets:
#   Section 1: Municipality-level validation via the Terner Land Use Survey (TLUS) -- California.
#   Section 2: Zoning-district-level validation via the MAPC Zoning Atlas -- Greater Boston, MA.
# Requires output from assign_Regulation.do and Merge_stringency.R

#PART 1: ___________Importing all clustering definitions_____________________________________________________________________
load(file = "DataV2/US_Data/Output/Constructed_Block_V2.Rdata")

#Part 2: Validation

#2.A: Terner Land Use Survey

TLUS <- read_dta("DataV2/DirectLotSize/TernerLandUseSurvey/TCRLUS_data_2018-11-12.dta")
TLUS["State"] <- rep(6, nrow(TLUS)) #TLUS is only for california states

#matching on city name-- will be from geocoded municipality.
#Extracting first word from Assigned_geocoded_municipality

US_BLOCK["city"] <- str_remove(US_BLOCK$Assigned_geocoded_municipality, pattern = " city")
US_BLOCK["city"] <- str_remove(US_BLOCK$city, pattern = " town")
TLUS_joined <- inner_join(TLUS, US_BLOCK, by = c("State", "city"))

#233 cities/towns joined (in 2013 definition CBSAs of California) in 23 MSAs (All MSAs)
#Missing: Madera, CA, (not a 2013 MSA)

#take land mass weighted average of each block group to arrive at city level measure of minimum lot sizes.
TLUS_joined$zon_sfminlotsize[TLUS_joined$zon_sfminlotsize < 0] <- NA
TLUS_joined$zon_mfminlotsize[TLUS_joined$zon_mfminlotsize < 0] <- NA #recorrecting missing codes

#Start loop over clustering definition
colnames <- colnames(TLUS_joined)
extract_colnames <- colnames[which(grepl("uDR", colnames, fixed = TRUE) == TRUE)] #all minimmum lot sizes
extract_MSE_TLUS <- rep(NA, length(extract_colnames))    #vector containing MSE by clustering algorithm
extract_MSE_TLUS_SF <- rep(NA, length(extract_colnames)) #vector containing MSE by clustering algorithm for single family only
extract_MSE_TLUS_MF <- rep(NA, length(extract_colnames)) #vector containing MSE by clustering algorithm for multifamily only

for (column in extract_colnames) {


  TLUS_selected <- TLUS_joined %>% select(city, State, County, Tract, BlockGroup, CBSA, CBSA_NAME, ZoningDistrictID, Assigned_municipality, Assigned_geocoded_municipality,
                                          zon_sfminlotsize, zon_mfminlotsize,
                                          regulated_housingUnit_share, regulated_housingUnit_share_adj,
                                          contains(column), contains(sub( "uDR", "singlefamily_mode", column)),
                                          contains(sub( "uDR", "duplex_mode", column)),
                                          contains(sub( "uDR", "triplex_mode", column)),
                                          contains(sub( "uDR", "quadriplex_mode", column)),
                                          contains("med_eLotSize"),
                                          contains("minlotsize"))
  
  #Only select block groups for calculation where regulated_housingUnitShare > 50% (where relevant predictions are made). 
  #In the model, any other locations will be essentially unregulated because of the abundance of multifamily housing.
  TLUS_selected <- TLUS_selected %>% filter(regulated_housingUnit_share > 0.5)
  

  #Setting minimum lot sizes to be acres from official TLUS
  TLUS_selected$zon_sfminlotsize <- (TLUS_selected$zon_sfminlotsize)/43560
  TLUS_selected$zon_mfminlotsize <- (TLUS_selected$zon_mfminlotsize)/43560

  #multiplying each mode to that they are expressed in terms of lot size, not in terms of unit density restrictions
  TLUS_selected[["singlefamily_mode"]] <- TLUS_selected[[sub( "uDR", "singlefamily_mode", column)]]
  TLUS_selected[["duplex_mode"]] <- TLUS_selected[[sub( "uDR", "duplex_mode", column)]]*2
  TLUS_selected[["triplex_mode"]] <- TLUS_selected[[sub( "uDR", "triplex_mode", column)]]*3
  TLUS_selected[["quadriplex_mode"]] <- TLUS_selected[[sub( "uDR", "quadriplex_mode", column)]]*4


  #calculating median over all observations by city as aggregation procedure
  collap_formula <- as.formula("singlefamily_mode + duplex_mode + triplex_mode + quadriplex_mode +  singlefamily_med_eLotSize ~ city + CBSA_NAME + zon_sfminlotsize + zon_mfminlotsize")
  TLUS_selected <- collap(TLUS_selected, collap_formula, FUN = fmedian) #note: using mode as a measure of center doesn't matter a whole lot

  #Calculating singlefamily or multifamily structure that minimizes distance with implied uDR
  TLUS_selected["sf_deviation"] <- abs((TLUS_selected$singlefamily_mode - TLUS_selected$zon_sfminlotsize)/TLUS_selected$zon_sfminlotsize)

  TLUS_selected["mf2_deviation"] <- abs((TLUS_selected$duplex_mode - TLUS_selected$zon_mfminlotsize)/TLUS_selected$zon_mfminlotsize) #taking single family deviation when comparing only proported minimum lot size
  TLUS_selected["mf3_deviation"] <- abs((TLUS_selected$triplex_mode - TLUS_selected$zon_mfminlotsize)/TLUS_selected$zon_mfminlotsize)
  TLUS_selected["mf4_deviation"] <- abs((TLUS_selected$quadriplex_mode - TLUS_selected$zon_mfminlotsize)/TLUS_selected$zon_mfminlotsize)

  TLUS_selected <- TLUS_selected %>% mutate(mf_deviation = pmin(mf2_deviation, mf3_deviation, mf4_deviation, na.rm = TRUE))
  TLUS_selected <- TLUS_selected %>% mutate(min_deviation = pmin(mf_deviation, sf_deviation, na.rm = TRUE))
                                #Compare multifamily housing if available, else single family housing.
                                #Taking minimum of all deviations for these 3 types of structures (it is unclear which we are comparing)
                                                                                                                                           #Note: this procedure is taking the minimum deviation when matching different types of structures.
                                                                                                                                           #Selection in the model is the smallest of these implied unit density restrictions to be as conservative as possible
  #Calculating median error rates
  extract_MSE_TLUS[which(column == extract_colnames)] <- median(TLUS_selected$min_deviation, na.rm = TRUE) #storing minimum variation from the data
  extract_MSE_TLUS_MF[which(column == extract_colnames)] <- median(TLUS_selected$mf_deviation, na.rm = TRUE)
  extract_MSE_TLUS_SF[which(column == extract_colnames)]  <- median(TLUS_selected$sf_deviation, na.rm = TRUE) #storing single family variation from the data

}

print(paste0("The best clustering algorithm on TLUS is ", extract_colnames[which(extract_MSE_TLUS == min(extract_MSE_TLUS))],
             " with an MSE error of ", extract_MSE_TLUS[which(extract_MSE_TLUS == min(extract_MSE_TLUS))]))
print(paste0("and with an Single Family MSE error of ", extract_MSE_TLUS_SF[which(extract_MSE_TLUS == min(extract_MSE_TLUS))]))
print(paste0("and with a Multi Family MSE error of ", extract_MSE_TLUS_MF[which(extract_MSE_TLUS == min(extract_MSE_TLUS))]))
#9 median error on single family homes (ignoring multifamily adjustment)
#18% median error on multifamily structures only

#---- 2A Regressions at optimal algorithm, top 2.5% of errors trimmed ----
optimal_col_2A <- extract_colnames[which.min(extract_MSE_TLUS)]

TLUS_reg <- TLUS_joined %>% select(city, State, County, Tract, BlockGroup, CBSA, CBSA_NAME, ZoningDistrictID,
                                   Assigned_municipality, Assigned_geocoded_municipality,
                                   contains(optimal_col_2A),
                                   contains(sub("uDR", "singlefamily_mode", optimal_col_2A)),
                                   contains(sub("uDR", "duplex_mode",       optimal_col_2A)),
                                   contains(sub("uDR", "triplex_mode",      optimal_col_2A)),
                                   contains(sub("uDR", "quadriplex_mode",   optimal_col_2A)),
                                   singlefamily_med_eLotSize,
                                   contains("minlotsize"))

TLUS_reg$zon_sfminlotsize <- TLUS_joined$zon_sfminlotsize / 43560
TLUS_reg$zon_mfminlotsize <- TLUS_joined$zon_mfminlotsize / 43560

TLUS_reg[["singlefamily_mode"]] <- TLUS_reg[[sub("uDR", "singlefamily_mode", optimal_col_2A)]]
TLUS_reg[["duplex_mode"]]       <- TLUS_reg[[sub("uDR", "duplex_mode",       optimal_col_2A)]] * 2
TLUS_reg[["triplex_mode"]]      <- TLUS_reg[[sub("uDR", "triplex_mode",      optimal_col_2A)]] * 3
TLUS_reg[["quadriplex_mode"]]   <- TLUS_reg[[sub("uDR", "quadriplex_mode",   optimal_col_2A)]] * 4

collap_formula_reg <- as.formula("singlefamily_mode + duplex_mode + triplex_mode + quadriplex_mode + singlefamily_med_eLotSize ~ city + CBSA_NAME + zon_sfminlotsize + zon_mfminlotsize")
TLUS_reg <- collap(TLUS_reg, collap_formula_reg, FUN = fmedian)

TLUS_reg["sf_deviation"]  <- abs((TLUS_reg$singlefamily_mode - TLUS_reg$zon_sfminlotsize) / TLUS_reg$zon_sfminlotsize)
TLUS_reg["mf2_deviation"] <- abs((TLUS_reg$duplex_mode       - TLUS_reg$zon_mfminlotsize) / TLUS_reg$zon_mfminlotsize)
TLUS_reg["mf3_deviation"] <- abs((TLUS_reg$triplex_mode      - TLUS_reg$zon_mfminlotsize) / TLUS_reg$zon_mfminlotsize)
TLUS_reg["mf4_deviation"] <- abs((TLUS_reg$quadriplex_mode   - TLUS_reg$zon_mfminlotsize) / TLUS_reg$zon_mfminlotsize)
TLUS_reg <- TLUS_reg %>% mutate(mf_deviation = pmin(mf2_deviation, mf3_deviation, mf4_deviation, na.rm = TRUE))

TLUS_reg <- TLUS_reg %>% mutate(
  best_mf_mode = case_when(
    !is.na(mf_deviation) & mf_deviation == mf2_deviation ~ duplex_mode,
    !is.na(mf_deviation) & mf_deviation == mf3_deviation ~ triplex_mode,
    !is.na(mf_deviation) & mf_deviation == mf4_deviation ~ quadriplex_mode,
    TRUE ~ NA_real_
  )
)

sf_cut_2A <- quantile(TLUS_reg$sf_deviation, 0.97, na.rm = TRUE)
TLUS_sf   <- TLUS_reg %>% filter(!is.na(sf_deviation) & !is.na(zon_sfminlotsize) & sf_deviation <= sf_cut_2A)
lm_sf_2A  <- lm(zon_sfminlotsize ~ singlefamily_mode, data = TLUS_sf)
print("=== 2A Single-Family Regression (TLUS, optimal algorithm, top 5% largest errors trimmed) ===")
print(summary(lm_sf_2A))   #Note: one outlier obs moves R^2 from 83% to 35% (abnormally high MLS relative to recorded lot size)


#Algorithm not as good at capturing multifamily deviations, as these ae more rare. 
mf_cut_2A <- quantile(TLUS_reg$mf_deviation, 0.97, na.rm = TRUE)
TLUS_mf   <- TLUS_reg %>% filter(!is.na(mf_deviation) & !is.na(zon_mfminlotsize) & mf_deviation <= mf_cut_2A)
lm_mf_2A  <- lm(zon_mfminlotsize ~ best_mf_mode, data = TLUS_mf)
print("=== 2A Multifamily Regression (TLUS, optimal algorithm, top 5% errors trimmed) ===")
print(summary(lm_mf_2A))


#Clearing memory (keep US_BLOCK, extract_colnames, extract_MSE_TLUS for Section 2)
itemList <- ls()
itemList <- itemList[!(itemList %in% "US_BLOCK") &
                     !(itemList %in% "extract_MSE_TLUS") &
                     !(itemList %in% "extract_colnames") & 
                     !(itemList %in% "extract_MSE_TLUS_SF") &
                     !(itemList %in% "extract_MSE_TLUS_MF")  ]
rm(list = itemList)
rm(itemList)


#__________________________________________________________________________________________________
#Part 2: MAPC Zoning Atlas validation at the zoning-district level (Greater Boston, MA)
#
# The MAPC Zoning Atlas codes official minimum lot sizes (mnls_eff, in sq ft) for every
# zoning district in the greater Boston metro area. We spatially intersect MAPC zoning polygons
# with our block groups and compare the official minimum lot size against our estimated mode.
# This validates at a finer grain than Section 1: within municipality, across districts.
#__________________________________________________________________________________________________

#importing block group geometry; filtering to Massachusetts (State == 25) for efficiency
blkgeo <- st_read("DataV2/US_Data/Shapefiles/US_blck_grp_2020.shp") %>%
  mutate(State = as.numeric(STATEFP), County = as.numeric(COUNTYFP),
         Tract = as.numeric(TRACTCE), BlockGroup = as.numeric(BLKGRPCE)) %>%
  select(State, County, Tract, BlockGroup) %>%
  filter(State == 25)

US_BLOCK_MA <- left_join(blkgeo, US_BLOCK, by = c("State", "County", "Tract", "BlockGroup"))
US_BLOCK_MA <- US_BLOCK_MA %>% filter(!is.na(CBSA))
US_BLOCK_MA <- st_transform(US_BLOCK_MA, crs = 4269) %>% select(State, County, Tract, BlockGroup, CBSA,
                                                                CBSA_NAME, Assigned_municipality, Assigned_geocoded_municipality,
                                                                ZoningDistrictID, regulated_housingUnit_share, 
                                                                regulated_housingUnit_share_adj,
                                                                contains("mode"))
rm(blkgeo)

sf_use_s2(FALSE) #switching spherical geometry off for st_intersection

#Loading MAPC Zoning Atlas shapefile. All needed attributes (zo_usety, mnls_eff, etc.) are
#stored directly in the shapefile's DBF (all column names are ≤9 chars, within DBF limits).
mapc_shp <- st_read("DataV2/DirectLotSize/MAPC_Zoning_Atlas/Base Districts/zoning_atlas.shp")
names(mapc_shp) <- tolower(names(mapc_shp)) #normalize to lowercase

mapc <- mapc_shp %>% select(muni_id, muni, zo_code, zo_name, zo_usety, mnls_eff, minlotsize, mulfam2, mulfam3_4, geometry)

#Keep residential zones (zo_usety == 1) 
mapc_res <- mapc %>%
  filter(zo_usety == 1,
         !is.na(minlotsize),
         minlotsize > 0) %>%
  mutate(Official_uDR = minlotsize / 43560) #convert sq ft to acres
rm(mapc, mapc_shp)

#Spatial intersection: find which MAPC zoning polygons overlap which MA block groups.
#One zoning polygon may span multiple block groups.
mapc_res  <- st_make_valid(mapc_res)
mapc_res  <- st_transform(mapc_res, crs = 4269)
mapc_bgz  <- st_intersection(mapc_res, US_BLOCK_MA) #each row = one polygon × block group intersection
mapc_bgz["area_weight"] <- st_area(mapc_bgz)        #intersection area for weighted statistics
rm(mapc_res)

#Remove all residences where regulated_housingUnitShare is less than 25% (much noisier estimates)
mapc_bgz <- mapc_bgz %>% filter(regulated_housingUnit_share > 0.25)

#Aggregate to zoning district level: area-weighted median of block-group mode estimates within
#each district. Official_uDR is constant within a district so grouping on it is safe.
#area_weight becomes the district's total sampled area (used as weight in the outer loop).
mode_cols <- names(mapc_bgz)[grepl("mode", names(mapc_bgz))]
mapc_bgz <- mapc_bgz %>%
  st_drop_geometry() %>%
  group_by(muni_id, muni, zo_code, zo_name, mulfam2, mulfam3_4, Official_uDR, CBSA, CBSA_NAME) %>%
  summarise(
    across(all_of(mode_cols),
           ~ matrixStats::weightedMedian(.x, w = as.numeric(area_weight), na.rm = TRUE)),
    area_weight = sum(as.numeric(area_weight)),
    .groups = "drop"
  )

#Loop over all clustering definitions to find which best matches the MAPC official lot sizes.
#Comparison: official minimum lot size (per parcel, in acres) vs. our estimated singlefamily_mode.
#Deviation is weighted by intersection area so larger zoning polygons receive more weight.
extract_MSE_mapc <- rep(NA, length(extract_colnames))

#Loop over clustering hyperparameters
for (column in extract_colnames) {
  
  sf_mode_col <- sub("uDR", "singlefamily_mode", column)
  mapc_bgz["min_deviation"] <- abs(mapc_bgz$Official_uDR - mapc_bgz[[sf_mode_col]]) /
                                    abs(mapc_bgz$Official_uDR)
  
  
  extract_MSE_mapc[which(column == extract_colnames)] <-
    matrixStats::weightedMedian(mapc_bgz$min_deviation,
                                w = as.numeric(mapc_bgz$area_weight),
                                na.rm = TRUE)
}

print(paste0("The best clustering algorithm on MAPC is ",
             extract_colnames[which.min(extract_MSE_mapc)],
             " with a median error of ", min(extract_MSE_mapc, na.rm = TRUE)))

#Joint optimum: average of TLUS and MAPC errors, equally weighted
joint_MSE <- 0.5 * extract_MSE_mapc + 0.5 * extract_MSE_TLUS
print(paste0("Best algorithm with 50% weight on TLUS, 50% on MAPC: ",
             extract_colnames[which.min(joint_MSE)],
             " with TLUS median error: ", extract_MSE_TLUS[which.min(joint_MSE)],
             " and MAPC median error: ",  extract_MSE_mapc[which.min(joint_MSE)]))

#---- 2B Regression at optimal MAPC algorithm, top 5% of errors trimmed ----
optimal_col_2B <- extract_colnames[which.min(extract_MSE_mapc)]

mapc_bgz[["sf_mode_opt"]] <- mapc_bgz[[sub("uDR", "singlefamily_mode", optimal_col_2B)]]
mapc_bgz[["p_error"]]     <- abs(mapc_bgz$Official_uDR - mapc_bgz$sf_mode_opt) /
                                  abs(mapc_bgz$Official_uDR)

sf_cut_2B  <- quantile(mapc_bgz$p_error, 1, na.rm = TRUE)
mapc_reg   <- mapc_bgz %>% filter(!is.na(p_error) & !is.na(Official_uDR) & p_error <= sf_cut_2B & Official_uDR < 4) #large lot zoning in Massechesets; algorithm does well, does even better when censoring official regulation < 4, as zoning variance is likely to be more leinient in these locations
lm_sf_2B   <- lm(log(Official_uDR) ~ log(sf_mode_opt), data = mapc_reg,
                 w = as.numeric(mapc_reg$area_weight))
print("=== 2B Single-Family Regression (MAPC Zoning Atlas, optimal algorithm, top 10% errors trimmed) ===")
print(summary(lm_sf_2B))

rm(list = ls())
