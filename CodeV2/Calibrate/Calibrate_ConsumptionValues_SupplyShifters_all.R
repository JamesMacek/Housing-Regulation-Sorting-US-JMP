#This file calibrates block group variables for the third calibration strategy, which chooses land to directly match share of households in regulated structures
#Uses 

#Date created: Jan 26th, 2023
library(dplyr)
library(haven)
library(labelled)
library(readr)
library(doParallel) #for parallel computing on calibration.
library(collapse)
library(estimatr)
library(pracma)

#for plotting same relationship with calibration
library(mgcv)
library(ggplot2)
library(gratia)

#Compiling functions for greater speed.
library(compiler) 
#This file calibrates prices in each zone, recovering consumption values and supply shifters.
#This file also calibrates 2008-2012 consumption values to calculate for placebo check.


#Parameter to calibrate preference parameters
calibrate_pref_parameters <- TRUE
calibrate_pref_parameters_seed <- 42
############# Seed to draw calibration process to define random sample on data  ##########



#Starting logs...
sink("DataV2/Counterfactuals/logs/Calibration_preprocess.txt")

for (sample in c("current", "historical")) { #loop over cross sections
  
  ###_________PARAMETERS_________########
  source("CodeV2/Calibrate/Parameters/GlobalParameters.R")

  #Preferred specification for estimation (see Calibrate_amenities module). 
  #Will only be used to calibrate on historical data for placebo.
  BASELINE_SPECIFICATION <- list(pref = "SG", bySkill_to_pass = FALSE)



#Start code here: import relevant files for calibration/counterfactual analysis:
#_______________________________________________________________________________

  BlockGroup <- read_dta("DataV2/US_Data/Output/Constructed_Block_V2.dta") %>% #Block group level variables
                select(State, County, Tract, BlockGroup,
                       rank_density_CBSA, rank_inv_D2CBD, City_housing_density, CBSA_med_house_value) #Some variables we may want to retain for analysis later on. 

  #Importing sample geography
  SmpleGeo <- read_dta("DataV2/US_Data/Output/SampleGeography.dta") %>% select(-CBSA)

  #Regulation file
  Regulation <- read_dta("DataV2/US_Data/Output/Constructed_Block_V2.dta") %>%
    select(State, County, Tract, BlockGroup, CBSA, UnitDensityRestriction_cl, IncomeStringency_cl,
           UnitDensityRestriction_post1940, UnitDensityRestriction_post1970)
  Regulation$UnitDensityRestriction_cl[is.na(Regulation$UnitDensityRestriction_cl) | is.na(Regulation$IncomeStringency_cl) | Regulation$IncomeStringency_cl == 0] <- 0
  #setting NA's to zero that were imputed in Merge_stringency.R (i.e. > cleanLotSize * median)

  #Land value density from raw regulation file
  if (sample == "current") {
    Regulation_V2 <- read_dta("DataV2/US_Data/Output/raw_Regulation_ByBlockGroup.dta") %>% select(State, County, Tract, BlockGroup, LandValueDensity_matched,
                                                                                                  regulated_housingUnit_share,
                                                                                                  regulated_housingUnit_share_adj) %>%
      left_join(read_dta("DataV2/US_Data/Output/Constructed_Block_V2.dta") %>%
                  select(State, County, Tract, BlockGroup, LandValueDensity_post1940, LandValueDensity_post1970),
                by = c("State", "County", "Tract", "BlockGroup"))
                                                    #adjusted regulated_housingUnit_share which takes into account regulated structures below the minimum lot size; for robustness
    
  #If using adjusted regulated housing unit (i.e. treat all lots below minimum as "regulated structures")
  if (adjust_RegulatedHousingUnitShare == TRUE) {
      Regulation_V2  <-  Regulation_V2  %>% mutate(regulated_housingUnit_share = regulated_housingUnit_share_adj) %>% select(-regulated_housingUnit_share_adj)
    }else{
      Regulation_V2  <-  Regulation_V2  %>% select(-regulated_housingUnit_share_adj)
    }
  }
  
  if (sample == "historical") {
    Regulation_V2 <- read_dta("DataV2/US_Data/Output/raw_Regulation_ByBlockGroup.dta") %>% select(State, County, Tract, BlockGroup, LandValueDensity_hist)
  }
  
  #Importing housing prices (note: difference in sample size is what we could construct from CoreLogic transactions + assessment coverage)
  if (sample == "current") {
    HedonicIndex <- read_dta("DataV2/US_Data/Output/FullHedonicIndex_complete.dta") %>% select(-CBSA)
  }
  if (sample == "historical") {
    HedonicIndex <- read_dta("DataV2/US_Data/Output/FullHedonicIndex_complete_historical.dta") %>% select(-CBSA, hedonicPrice_regulated, hedonicPrice_total)
  }
  
  #Housing supply elasticities
  HS_Elasticities <- read_dta("DataV2/US_Data/Output/HS_Elasticities.dta") %>% select(-CBSA, -CBSA_NAME)
  
  #Spending shares for each income type (to choose preference parameters to match demand)
  SpendShare <- read_dta("DataV2/US_Data/Output/HousingSpendshare_ByCity.dta") %>% select(starts_with("Income_spendshare_owner"), -ends_with("1")) #Note: median income spendshare is 0.25-- roughly in line with estimates from other data

  #Storing estimates of target spendshares in a vector
  SpendShares_to_Target <- as.numeric(SpendShare[1, ])

  #LOCAL ABILITY DISTRIBUTIONS.
  if (sample == "current") {
    LocalAbilityDist <- read_dta("DataV2/US_Data/Output/LocalAbilityDistributions.dta") %>% select(State, County, Tract, BlockGroup, starts_with("Population"),
                                                                                                   total_housing_units_cen,
                                                                                                   OwnerOccupier_share)
    
  }
  
  if (sample == "historical") {
    LocalAbilityDist <- read_dta("DataV2/US_Data/Output/LocalAbilityDistributions_historical.dta") %>% select(State, County, Tract, BlockGroup, starts_with("Population"),
                                                                                                              total_housing_units_cen, regulated_housingUnit_share)
  }
  
    
  #Note: differences in block groups are block groups that have households = 0 in 2020 census. 

  #Wages
  if (sample == "current") {
    Wages <- read_dta("DataV2/US_Data/Output/CityProd_individual.dta")
  }
  
  if (sample == "historical") {
    Wages <- read_dta("DataV2/US_Data/Output/CityProd_individual_historical.dta")
    Wages_V2 <- read_dta("DataV2/US_Data/Output/CityProd_individual.dta") %>% select(CBSA, starts_with("ability_grp")) #ability measures of center
  }
  
  #User cost rates from Bishop, Dowling, Kuminoff & Murphy (2025) — see Construct_UserCost_BlockGroup.R
  UserCost_BG <- read_dta("DataV2/US_Data/Output/UserCost_BlockGroup.dta") %>%
    select(State, County, Tract, BlockGroup, user_cost_rate_current, user_cost_rate_hist)

  #Joining this all to master
  Master <- left_join(HedonicIndex, SmpleGeo, by = c("State", "County", "Tract", "BlockGroup"))
  Master <- left_join(Master, BlockGroup, by = c("State", "County", "Tract", "BlockGroup"))
  Master <- left_join(Master, Regulation, by = c("State", "County", "Tract", "BlockGroup"))
  Master <- left_join(Master, Regulation_V2, by = c("State", "County", "Tract", "BlockGroup"))
  Master <- left_join(Master, Wages, by = c("CBSA"))
  if (sample == "historical") {
    Master <- left_join(Master, Wages_V2, by = c("CBSA"))
  }
  Master <- left_join(Master, LocalAbilityDist, by = c("State", "County", "Tract", "BlockGroup"))
  Master <- left_join(Master, HS_Elasticities, by = c("State", "County", "Tract", "BlockGroup"))
  Master <- left_join(Master, UserCost_BG, by = c("State", "County", "Tract", "BlockGroup"))

  rm(HedonicIndex, HS_Elasticities,
   LocalAbilityDist,
   Regulation, Wages, Wages_V2, SpendShare,
   SmpleGeo, BlockGroup, Regulation_V2, UserCost_BG)

  # Vintage density restriction robustness: override UnitDensityRestriction_cl and LandValueDensity_matched
  # with post-1940 or post-1970 vintage equivalents so that all downstream code (Regulation_code,
  # IncomeStringency_model_rents, lambda, land clearing) uses the vintage measures transparently.
  if (sample == "current" && density_restriction_vintage != "baseline") {
    udr_col <- paste0("UnitDensityRestriction_", density_restriction_vintage)
    lvd_col <- paste0("LandValueDensity_", density_restriction_vintage)
    Master$UnitDensityRestriction_cl <- Master[[udr_col]]
    Master$UnitDensityRestriction_cl[is.na(Master$UnitDensityRestriction_cl)] <- 0
    Master$LandValueDensity_matched  <- Master[[lvd_col]]
    Master$LandValueDensity_matched[is.na(Master$LandValueDensity_matched)]   <- 0
    Master$UnitDensityRestriction_cl[Master$LandValueDensity_matched == 0]    <- 0
  }

  #Dropping block groups with zero land mass and zero population (this is the same sample of block groups used in the facts.)
  Master <- Master[Master$total_housing_units_cen > 0 & Master$ALAND > 0 & !is.na(Master$ALAND) & !is.na(Master$total_housing_units_cen),]

  #With measured supply elasticity (either via MSA average or not)
  Master <- Master[!is.na(Master$HS_Elasticity_imputed),]

  #If no coverage measuring share of housing units in regulated structures, remove
  Master <- Master[!is.na(Master$regulated_housingUnit_share),] 

  #Set UnitDensityRestriction == 0 for block groups with no regulated housing units
  Master$UnitDensityRestriction_cl[Master$regulated_housingUnit_share == 0] <- 0

  #Dropping block groups that have no measured pooled wage (see construction-- we drop 3 small CBSAs that are very close by to others.)
  Master <- Master[!is.na(Master$PooledWage),] #only a few hundred block groups dropped

  print(paste0("There are ", nrow(Master), " block groups remaining before calibration of sample ", sample))

  #Arranging data
  Master <- Master %>% arrange(State, County, Tract, BlockGroup)
  Master <- Master %>% select(State, County, Tract, BlockGroup, CBSA, CBSA_NAME, everything())

  #Genering dummies for completely regulated, completely unregulated and mixed block groups
  Master["Regulation_code"] <- rep(NA, nrow(Master))

  Master$Regulation_code[Master$UnitDensityRestriction_cl == 0 | Master$regulated_housingUnit_share == 0] <- 0 #Locations with no person(s) in regulated structures
  Master$Regulation_code[(Master$regulated_housingUnit_share > 0 & Master$regulated_housingUnit_share < 1) & Master$UnitDensityRestriction_cl > 0] <- 1 #Some people in regulated structures
  Master$Regulation_code[(Master$regulated_housingUnit_share == 1) & Master$UnitDensityRestriction_cl > 0] <- 2 #"Totally" regulated

  #Setting regulation == 0 for block groups assigned a regulation code of 0
  Master$UnitDensityRestriction_cl[Master$Regulation_code == 0] <- 0

  #Note: lambda is not defined for zero regulated neighborhoods (it is not separately identifiable from land mass). So set land mass in these block groups == ALAND. (measured land mass of the tract)

  #Creating hedonicPrice variable from hedonic regressions. This will be a parameter in calibration.
  Master["hedonicPrice"] <- rep(NA, nrow(Master))
  Master$hedonicPrice[Master$Regulation_code == 1 | Master$Regulation_code == 2] <- Master$hedonicPrice_regulated[Master$Regulation_code == 1 | Master$Regulation_code == 2]
  Master$hedonicPrice[Master$Regulation_code == 0] <- Master$hedonicPrice_total[Master$Regulation_code == 0]

  #_____________________________________________________________________________________________________________________________________________________________________
  #PART 1 OF CALIBRATION________________________________________________________________________________________________________________________________________________
  #PART 1: Calculating the lambdas that corresponds to the hedonic indices we observe in the data.
  #_____________________________________________________________________________________________________________________________________________________________________


  #1.1: Measure of stringency of regulation = LandValueDensity/acre x Minimum lot size (acres)
  #Normalizing land value density == 0 if UnitDensityRestriction == 0 -- this does NOT matter for unregulated neighborhoods.
  

  #Converting land values to flow costs using block-group-specific user cost rates from
  #Bishop, Dowling, Kuminoff & Murphy (2025). Falls back to Convert_value_to_yr_flow_cost
  #if use_Murphy_et_al_user_cost == FALSE (set in GlobalParameters.R).
  if (sample == "current") {
    Master$LandValueDensity_matched[Master$UnitDensityRestriction_cl == 0] <- 0
    ucr_rate <- if (use_Murphy_et_al_user_cost) Master$user_cost_rate_current else Convert_value_to_yr_flow_cost
    Master["IncomeStringency_model_rents"] <- (Master$UnitDensityRestriction_cl*Master$LandValueDensity_matched)*ucr_rate #Use 2012-2016 average UCR
  }
  if (sample == "historical") {
    Master$LandValueDensity_hist[Master$UnitDensityRestriction_cl == 0 | is.na(Master$LandValueDensity_hist)] <- 0 #replacing missing with no effective regulation for historical sample (subset of current due to more data sparsity)
    ucr_rate <- if (use_Murphy_et_al_user_cost) Master$user_cost_rate_hist else Convert_value_to_yr_flow_cost
    Master["IncomeStringency_model_rents"] <- (Master$UnitDensityRestriction_cl*Master$LandValueDensity_hist)*ucr_rate #Use 2012 average UCR for historical sample
  }
  
  #Reg city level IncomeStringency_model_rents including UCR rate on city prod
  master_test_reg <- collap(Master, PooledWage + IncomeStringency_model_rents ~ CBSA + CBSA_NAME)
  master_test_reg$PooledWage <- (master_test_reg$PooledWage - 1)/sd(master_test_reg$PooledWage)
  print("reg of IncomeStringency on PooledWage (PooledWage standardized")
  print(summary(lm(IncomeStringency_model_rents ~ PooledWage, data = master_test_reg))) #Murphy-et-al User cost rate flattens productivity ~ stringency gradient

  #________________CENSORTING ULTRA STRINGENT NEIGHBORHOODS__________________________

  #Removing ultra rich neighborhoods to make sure they don't drive results.
  print(paste0("There are ", nrow(Master[Master$IncomeStringency_model_rents > regulation_censoring,]), " block groups that will have censored stringency"))
  Master$IncomeStringency_model_rents[Master$IncomeStringency_model_rents > regulation_censoring] <- regulation_censoring #Deleting...
  #We don't want a handful of ultra-stringent neighborhoods influencing our results, 
  #because we also censor the income distribution by using the ACS data. 


  #Normalizing prices so that mean == 1 
  #(note: some block groups dropped after calibration if no solution can be found, so final indices need not be exactly one)
  Master$hedonicPrice <- Master$hedonicPrice/mean(Master$hedonicPrice, na.rm = TRUE)
  #____________________________________________________________________________________

  #Median rent at the minimum lot size is $6500/year (after adjustments from merge_stringency.R -- remove locations with regulated lot size > 2x average lot size)
  print(paste0("The median income stringency (model based) for sample ", sample, " is ", median(Master$IncomeStringency_model_rents)))
  #7,326 after controlling
  print(paste0("The median income stringency (conditional on positive regulation) for sample ", sample, " is ", 
               median(Master[Master$UnitDensityRestriction_cl > 0,]$IncomeStringency_model_rents)))

  #highly skewed
  print(paste0("The mean income stringency for sample ", sample, " is ", mean(Master$IncomeStringency_model_rents)))
  print(paste0("The mean income stringency (conditional on positive regulation) for sample ", sample, " is ",
               mean(Master[Master$UnitDensityRestriction_cl > 0,]$IncomeStringency_model_rents))) #Conditional on a unit density restriction
  
  ######################################### FOR TESTING ALTERNATIVE ASSUMPTIONS ##################################################################################
  
  if (noSkill_heterogeneity == TRUE) {  
  #1. Re-run model with no skill heterogeneity, showing the importance of skill heterogeneity. 

    for (z in 1:7) {
      Master[[paste0("ability_grp", z)]] <- 70000 #Set median to median US income of 70k conditional on living in MSA. 
    } 
  #FINDINGS: Productivity growth after complete deregulation would instead be 1%, 
  # suggesting the importance of income heterogeneity! (With heterogeneity, would be 0.4%, heterogeneity without endo. amenities would be 1%)
  }
  
  ################################################################################################################################################################
  
  #Precalibration; calibrate preference parameters and wN_elast on random sample of block groups
  #Only done on current sample
  if (sample == "current") {
  if (calibrate_pref_parameters == TRUE) {
    
    #Draw random subset of 1500 neighborhoods (block groups; large sample)
    set.seed(calibrate_pref_parameters_seed)
    calib_idx    <- sample(nrow(Master), min(1500, nrow(Master)))
    calib_sample <- Master[calib_idx, ]
    
    Desired_TreatmentFactor <- 0.8 #i.e. 0.8 = 20% reduction in MLS for border discontinuity design

    # ─────────────────────────────────────────────────────────────────────────────
    # PREFERENCE PARAMETER CALIBRATION
    # CLAUDE: EXPLANATION GOES HERE
    # ─────────────────────────────────────────────────────────────────────────────

    source("CodeV2/Calibrate/Parameters/GlobalParameters.R")
    source("CodeV2/Calibrate/Functions/Calibration_Functions_global.R")
    
    #Needs to pass to calibration parameters
    skillVector_calib <- c("Pooled")   # always calibrate in Pooled specification
    skillName_calib   <- c("")
    bySkill_to_pass_c <- FALSE

    income_gap_target  <- 0.16
    n_ss_targets       <- length(SpendShares_to_Target)           # typically 6
    ss_target_idx      <- (8L - n_ss_targets):7L                  # e.g. 2:7

    # ── Parameter grid (5 × 5 × 5 = 125 points) ─────────────────────────────
    beta_grid <- seq(0.070, 0.10, length.out = 4)
    minH_grid <- seq(3500,  4500,  length.out = 4)
    wN_grid   <- seq(5.5,   9.5,  length.out = 4)
    grid_df   <- expand.grid(beta = beta_grid, minH = minH_grid, wN = wN_grid)
    n_grid    <- nrow(grid_df)

    cat(paste0("[Calibration] Starting grid search over ", n_grid,
               " points on ", nrow(calib_sample), " sampled block groups at ",
               Sys.time(), "\n"))

    # ── Parallel evaluation — one worker per grid point ──────────────────────
    ncores_c <- max(1, detectCores() - 1)
    registerDoParallel(ncores_c)

    grid_results <- foreach(
      g              = seq_len(n_grid),
      .errorhandling = "pass",
      .packages      = c("dplyr", "compiler", "pracma", "foreach"),
      .export        = c("calib_sample", "grid_df",
                         "skillVector_calib", "skillName_calib", "bySkill_to_pass_c",
                         "SpendShares_to_Target", "income_gap_target")
    ) %dopar% {

      b_g  <- grid_df$beta[g] #beta
      mh_g <- grid_df$minH[g] #A_Bar
      wn_g <- grid_df$wN[g]   #wN_elasticity (rho)

      # Set up worker environment: source params, override wN_elast, source functions.
      # ExcessDemand / Calibrate_prices capture wN_elast and bySkill_to_pass from
      # the environment where they are *defined* (here: the worker's .GlobalEnv).
      bySkill_to_pass <- bySkill_to_pass_c
      source("CodeV2/Calibrate/Parameters/GlobalParameters.R")
      wN_elast <- wn_g   # override the value set by GlobalParameters.R
      source("CodeV2/Calibrate/Functions/Calibration_Functions_global.R")
      Calibrate_prices <- cmpfun(Calibrate_prices)
      ExcessDemand     <- cmpfun(ExcessDemand)

      demandParams_g <- c(b_g, mh_g)

      # ── (a) Run Calibrate_prices for every sampled block group ───────────
      tmp_calib <- lapply(seq_len(nrow(calib_sample)), function(row) {
        tryCatch(
          Calibrate_prices(calib_sample[row, ],
                             demandParameters = demandParams_g,
                             bySkillVector    = skillVector_calib,
                             bySkillNames     = skillName_calib),
          error = function(e) NULL
        )
      })

      # ── (b) Aggregate housing expenditure share by skill group ───────────────────
      # Numerator  = total housing expenditure by skill group
      # Denominator = total income =  wage × ability_z × total_pop_z by skill group z
      # For Code=1, housing_demand_expenditure is a 2-element vector (reg, unreg);
      # sum both zones. For Code=0/2 it is a scalar.
      
      Spendshare_error <- get_spendshare_error(Master_data = calib_sample,
                                               demandParameters = demandParams_g,
                                               Calibrate_prices_output = tmp_calib) 
      #difference errors on each skill group relative to SpendShares_to_target
      
      ########################################################################################
      # ── (c) Calibrating model to get border discontinuity from Song (2025)
      ########################################################################################
      
      abilityVec <- as.numeric(select(ungroup(Master), starts_with("ability_grp"))[1, ]) #Vector of ability groups
      
      #Create function that solves for new equilibrium in closed border segment assuming MLS cut by some factor
      ExcessDemand_calibrate_wN_elast <- function(prices) { #vector of price in reg/unreg zone
        
        if (any(!is.finite(prices)) || any(prices <= 0)) return(.Machine$double.xmax) #guard against negative prices
        
        #Store ExcessDemand 
        ExcessDemand_store <-  ExcessDemand(price_reg =        prices[1],
                                            price_unreg   =    prices[2],
                                            price_reg2    =    prices[3],
                                            price_unreg2  =    prices[4],
                                            Master_data =      row_data,
                                            bySkillVector =    skillVector_calib,
                                            bySkillNames =     skillName_calib,
                                            demandParameters = demandParams_g,
                                            Populations =      Populations, 
                                            #Pass populations from calibrated file; repeated twice
                                            
                                            calibrate_wN_elast = TRUE,
                                            elast       = eps_i,
                                            lambda      = lambda_i,
                                            UnitDensRestriction = row_data$UnitDensityRestriction_cl,
                                            TreatmentFactor = Desired_TreatmentFactor  #cut MLS in half for this experiment, TreatmentFactor == 0.5
        )
        
        #Calculate excess demand in dollars from each zone
        ed_vec <- c( ExcessDemand_store[[5]][1] - lambda_i*(prices[1]^(1 + eps_i))*(T_r/2),
                     ExcessDemand_store[[5]][2] - lambda_i*(prices[2]^(1 + eps_i))*(T_u/2),
                     ExcessDemand_store[[5]][3] - lambda_i*(prices[3]^(1 + eps_i))*(T_r/2),
                     ExcessDemand_store[[5]][4] - lambda_i*(prices[4]^(1 + eps_i))*(T_u/2) ) #split each zone/neighborhood evenly; so they have half land
        
        #Expenditure demanded      -     expenditure supplied in each zone
        
        result <- sum(ed_vec^2)
        if (!is.finite(result)) return(.Machine$double.xmax)
        return(result) #Return sum of squared deviations from excess demand
        
      }
      
      #Loop over all neighborhoods in sample w/ regulation code 1, find the income gap from a border-discontinuity treatment.
      # Store this in a vector...
      income_gap_row <-  foreach(row = seq_along(tmp_calib),
                                 .combine = "c") %do% {
  
        #Extract calibrated sample row + calibration output for this group
        row_data <- calib_sample[row, ]
        out      <- tmp_calib[[row]]  #Calibration output; contains average income in regulated zone at baseline

        if (is.null(out) || !(row_data$Regulation_code %in% c(1, 2))) {
          if (is.null(out)) {
            return(NA) # BD moment: only predominantly regulated block groups (Song 2025 single-family districts)
          }else{
            return(0)
          }
        }

        #Baseline prices
        P_rA <- row_data$hedonicPrice
        # Code 1: out$price is the solved unregulated price; code 2: no unregulated zone
        P_uA <- if (row_data$Regulation_code == 1) out$price else P_rA

        #Supply side parameters
          Land_value_density <- row_data$IncomeStringency_model_rents / row_data$UnitDensityRestriction_cl #baseline LVD in regulated zone
          eps_i    <- row_data$HS_Elasticity_imputed #HS elast.

          #Lambda identified from unregulated neighborhoods
          lambda_i <- Land_value_density / (P_rA^(eps_i + 1))

          # Code 2 has no unregulated land; code 1 backs it out from housing expenditure in unreg zone
          T_u <- if (row_data$Regulation_code == 1) {
                   out$housing_demand_expenditure[2L] / (lambda_i * P_uA^(eps_i + 1))
                 } else {
                   0
                 }
          T_r <- out$housing_demand_expenditure[1L] / Land_value_density

        # Baseline population as a 7-vector for both codes.
        # Code 1: out$Populations$Pooled is 7x2 (reg | unreg) -> sum across zones
        # Code 2: out$Populations$Pooled is already a 7-vector
        base_pops <- if (row_data$Regulation_code == 1) {
                       rowSums(as.matrix(out$Populations$Pooled))
                     } else {
                       out$Populations$Pooled
                     }

        # ExcessDemand expects a 7x4 population matrix; zones 2 and 4 (unreg) get
        # share = 0 in the Gumbel formula for code 2, so their values are irrelevant
        Populations <- list(Pooled = matrix(base_pops, nrow = 7, ncol = 4))

        # For code 2 (no unregulated zone), the objective is flat in prices[2] and
        # prices[4] -- fix them at P_rA and optimise only over the two regulated prices
        # to avoid degenerate Nelder-Mead behaviour.
        if (row_data$Regulation_code == 2) {
          fn_code2 <- function(p_reg) {
            ExcessDemand_calibrate_wN_elast(c(p_reg[1], P_rA, p_reg[2], P_rA))
          }
          Sln2 <- optim(par = c(P_rA, P_rA), fn = fn_code2)
          Sln  <- list(par = c(Sln2$par[1], P_rA, Sln2$par[2], P_rA))
        } else {
          Sln <- optim(par = c(P_rA, P_uA, P_rA, P_uA),       #initial prices by zone/border segment
                       fn = ExcessDemand_calibrate_wN_elast)   #function returning sum of squared excess demand for each border-segment-zone
        }

        #Calculate border discontinuity income gap: % difference in regulated-zone income
        #between the right (control, original MLS) and left (treated, reduced MLS) sides of the border.
        avg_inc_base    <- sum(row_data$PooledWage * abilityVec * base_pops) / max(sum(base_pops), 1e-300) #neighborhood income

        # Re-evaluate ExcessDemand at fminunc solution to get new populations
        ED_ctfl <- ExcessDemand(price_reg           = Sln$par[1],
                                price_unreg         = Sln$par[2],
                                price_reg2          = Sln$par[3],
                                price_unreg2        = Sln$par[4],
                                Master_data         = row_data,
                                bySkillVector       = skillVector_calib,
                                bySkillNames        = skillName_calib,
                                demandParameters    = demandParams_g,
                                Populations         = Populations,

                                calibrate_wN_elast  = TRUE,
                                elast               = eps_i,
                                lambda              = lambda_i,
                                UnitDensRestriction = row_data$UnitDensityRestriction_cl,
                                TreatmentFactor =     Desired_TreatmentFactor)
        
        #Returning incomes
        pop_right_reg    <- ED_ctfl[[2]]$Pooled[, c(3, 4)]           #Extract population regulated and unregulated zone in second side of border segment
        avg_inc_right    <- sum(row_data$PooledWage * t(matrix(abilityVec, nrow = 2, ncol = 7, byrow = TRUE)) *  pop_right_reg) / max(sum(pop_right_reg), 1e-300)
        pop_left_reg    <- ED_ctfl[[2]]$Pooled[, c(1, 2)]           #Extract population regulated and unregulated zone in second side of border segment
        avg_inc_left    <- sum(row_data$PooledWage * t(matrix(abilityVec, nrow = 2, ncol = 7, byrow = TRUE)) * pop_left_reg) / max(sum(pop_left_reg), 1e-300)


        # % income gap at border: right (less regulated) relative to left (more regulated)
        return((avg_inc_right - avg_inc_left) / avg_inc_base) #positive, left will always have higher income

      } #End loop over sampled block groups
      
      ########################################################################
      # Calculating mean effect on income in regulated zone from changing MLS #
      ########################################################################

      # gap_model: mean % income gap per unit reduction in MLS (normalised by TreatmentFactor - 1 to recover elasticity)
      gap_model <- mean(income_gap_row / (Desired_TreatmentFactor - 1), na.rm = TRUE)
      loss_bd   <- if (is.finite(gap_model)) (gap_model - income_gap_target)^2 else Inf

      # ss_model: mean model housing expenditure share across income types; loss_ss: sum of squared errors
      loss_ss  <- sum(Spendshare_error^2, na.rm = TRUE)
      ss_model <- mean(Spendshare_error + SpendShares_to_Target, na.rm = TRUE)
      
      # ss_by_type: model spending share for each income type (length n_ss_targets)
      ss_by_type <- Spendshare_error + SpendShares_to_Target

      list(beta = b_g, minH = mh_g, wN = wn_g,
           ss_model   = ss_model,   gap_model  = gap_model,
           loss_ss    = loss_ss,    loss_bd    = loss_bd,
           ss_by_type = ss_by_type)

    } #STOP PARALELL PROCESSING

    stopImplicitCluster()
    cat(paste0("[Calibration] Grid search complete at ", Sys.time(), "\n"))

    # ── Collect results ───────────────────────────────────────────────────────
    loss_df <- do.call(rbind, lapply(grid_results, function(r) {
      if (!is.list(r) || is.null(r$loss_ss)) return(NULL)
      row <- data.frame(beta     = r$beta,    minH    = r$minH,    wN      = r$wN,
                        loss_ss  = r$loss_ss, loss_bd = r$loss_bd,
                        ss_model = r$ss_model, gap_model = r$gap_model,
                        stringsAsFactors = FALSE)
      # Store per-income-type model spending shares as ss_type_<k> columns
      for (k in seq_along(r$ss_by_type)) {
        row[[paste0("ss_type_", ss_target_idx[k])]] <- r$ss_by_type[k]
      }
      row
    }))
    loss_df <- loss_df[is.finite(loss_df$loss_ss) & is.finite(loss_df$loss_bd), , drop = FALSE]
    cat(paste0("[Calibration] ", nrow(loss_df), " / ", n_grid,
               " grid points returned finite losses.\n"))

    # Save raw grid results for inspection
    save(loss_df, grid_df, file = "DataV2/Counterfactuals/Calibration_Output/pref_param_grid_results.RData")

    # ── Quadratic surface fit + analytical minimisation ──────────────────────
    # Normalise the two loss components to put them on a common scale
    sd_ss <- sd(loss_df$loss_ss);  sd_bd <- sd(loss_df$loss_bd)
    loss_df$loss_total <- loss_df$loss_ss / max(sd_ss, 1e-15) +
                          loss_df$loss_bd  / max(sd_bd,  1e-15)

    quad_fit <- lm(
      loss_total ~ beta + minH + wN +
        I(beta^2) + I(minH^2) + I(wN^2) +
        I(beta * minH) + I(beta * wN) + I(minH * wN),
      data = loss_df)

    # Solve ∂loss/∂(beta, minH, wN) = 0 → Hessian × θ* = −linear terms
    cf <- coef(quad_fit)
    Hmat <- matrix(c(
      2*cf["I(beta^2)"],       cf["I(beta * minH)"],  cf["I(beta * wN)"],
        cf["I(beta * minH)"], 2*cf["I(minH^2)"],       cf["I(minH * wN)"],
        cf["I(beta * wN)"],     cf["I(minH * wN)"],   2*cf["I(wN^2)"]
    ), nrow = 3L, ncol = 3L)
    gvec <- c(cf["beta"], cf["minH"], cf["wN"])

    opt_params <- tryCatch(solve(Hmat, -gvec), error = function(e) NULL)

    if (!is.null(opt_params) && all(is.finite(opt_params))) {
      opt_beta <- pmax(pmin(opt_params[1L], max(beta_grid)), min(beta_grid))
      opt_minH <- pmax(pmin(opt_params[2L], max(minH_grid)), min(minH_grid))
      opt_wN   <- pmax(pmin(opt_params[3L], max(wN_grid)),   min(wN_grid))
    } else {
      # Fallback: best grid point
      best_idx <- which.min(loss_df$loss_total)
      opt_beta <- loss_df$beta[best_idx]
      opt_minH <- loss_df$minH[best_idx]
      opt_wN   <- loss_df$wN[best_idx]
      cat("[Calibration] Warning: quadratic solver failed; using best grid point.\n")
    }

    # Interpolated model-implied moments at the optimal parameter vector
    ss_fit  <- lm(ss_model  ~ beta + minH + wN + I(beta^2) + I(minH^2) + I(wN^2) +
                    I(beta*minH) + I(beta*wN) + I(minH*wN), data = loss_df)
    gap_fit <- lm(gap_model ~ beta + minH + wN + I(beta^2) + I(minH^2) + I(wN^2) +
                    I(beta*minH) + I(beta*wN) + I(minH*wN), data = loss_df)
    opt_nd       <- data.frame(beta = opt_beta, minH = opt_minH, wN = opt_wN)
    ss_at_opt    <- predict(ss_fit,  newdata = opt_nd)
    gap_at_opt   <- predict(gap_fit, newdata = opt_nd)

    cat(sprintf("[Calibration] Optimal: beta_StGeary=%.5f  min_hReq=%.1f  wN_elast=%.4f\n",
                opt_beta, opt_minH, opt_wN))

    # Interpolate model-implied spending share at optimum for each income type
    ss_type_cols <- paste0("ss_type_", ss_target_idx)
    ss_at_opt_by_type <- sapply(ss_type_cols, function(col) {
      fit <- lm(reformulate(c("beta", "minH", "wN",
                              "I(beta^2)", "I(minH^2)", "I(wN^2)",
                              "I(beta*minH)", "I(beta*wN)", "I(minH*wN)"),
                            response = col), data = loss_df)
      predict(fit, newdata = opt_nd)
    })

    cat("[Calibration] Spending shares at optimum vs. targets:\n")
    cat(sprintf("  Income type %d:  model=%.3f  target=%.3f\n",
                ss_target_idx,
                ss_at_opt_by_type,
                SpendShares_to_Target))
    cat(sprintf("[Calibration] gap_model≈%.3f (target %.2f)\n",
                gap_at_opt, income_gap_target))

    # ── Persist calibrated parameters to GlobalParameters.R ─────────────────
    gp_path  <- "CodeV2/Calibrate/Parameters/GlobalParameters.R"
    gp_lines <- readLines(gp_path)
    gp_lines[grepl("^beta_StGeary <-", gp_lines)] <-
      paste0("beta_StGeary <- ", formatC(opt_beta, format = "f", digits = 6))
    gp_lines[grepl("^min_hReq <-",     gp_lines)] <-
      paste0("min_hReq <- ",     formatC(opt_minH, format = "f", digits = 4))
    gp_lines[grepl("^wN_elast <-",     gp_lines)] <-
      paste0("wN_elast <- ",     formatC(opt_wN,   format = "f", digits = 4))
    writeLines(gp_lines, gp_path)
    cat("[Calibration] GlobalParameters.R updated with calibrated values.\n")

  }
  } #End precalibration procedure

  #############################################################################################################
  ############################ START CALIBRATION HERE #########################################################
  #############################################################################################################
  
  #Importing function to solve for block group level prices, housing expenditure shares, etc.
  #Loop over all possible model calibrations we want to see...

  for (bySkill_to_pass in c(FALSE, TRUE)) { #BySkill or Pooled
    for (pref in c("SG", "CD")) { #New demand model only works with StoneGeary
    
      #reloading parameters and function, compiling functions for additional speed
      source("CodeV2/Calibrate/Parameters/GlobalParameters.R") #Harmonized list of parameters
      source("CodeV2/Calibrate/Functions/Calibration_Functions_global.R")
      Calibrate_prices <- cmpfun(Calibrate_prices)
      ExcessDemand <- cmpfun(ExcessDemand)
      
      
      #Check if historical sample and baseline specification, else continue
      if (sample == "historical" & (BASELINE_SPECIFICATION$pref != pref | BASELINE_SPECIFICATION$bySkill_to_pass != bySkill_to_pass)) {
        next #continue on loop if historical AND not baseline specification
      }
      
      #Setup skill names to pass to functions
      if (bySkill_to_pass == TRUE) {
      
        skillVector <-  c("College", "NoCollege")
        skillName <- c("College_", "NoCollege_") 

      }else{
      
        skillVector <- c("Pooled")
        skillName <- c("")
  
      }
      
      #Setting up preference parameters
      if (pref == "CD"){ #if cobb-douglas preferences
      
        demandParameters_to_pass <- c(beta, 0) #min_hReq = 0  => Cobb-Douglas
        rm(min_hReq, beta_StGeary)
      
      }else{ #if stone geary preferences, pass new preference parameter
        demandParameters_to_pass <- c(beta_StGeary, min_hReq)
      }

      #START CALIBRATION _____________________________________________

      #Registering doParallel
      ncores  <- detectCores() - 1

      #Setting up number of cores (we want to conserve ram as this program is reasonably ram intensive)
      registerDoParallel(ncores)

      #Running dopar loop to solve for all variables
      print(paste0("Calibrating model bySkill=", bySkill_to_pass, " ", pref, " at ", Sys.time()))
      tmp <- foreach(row = 1:nrow(Master),
                     .errorhandling = "pass", .packages = c("dplyr")) %dopar% {

                       #FOREACH output
                       return(   Calibrate_prices(Master[row,],
                                                  demandParameters = demandParameters_to_pass,
                                                  bySkillVector = skillVector,
                                                  bySkillNames = skillName)    )

                     }
      print(paste0("Calibrated model bySkill=", bySkill_to_pass, " ", pref, " at ", Sys.time()))  

      #closing cluster
      stopImplicitCluster()
  
      #Saving temp object as checkpoint (previous object takes about two hours to run on 10 cores)
      save(tmp, file = "DataV2/Counterfactuals/Calibration_Output/SupplyShifter_sln.RData")


      #Putting all these objects into the master data frame for use with other objects...
      Excess_demand_index <- rep(NA, nrow(Master))
      price_reg <- rep(NA, nrow(Master))
      lambda <- rep(NA, nrow(Master))
      consumptionValIndex <- list()
      PopulationAlloc <- list()
      hSpendShares <- list()

      houseExp_regulated <- rep(NA, nrow(Master))
      houseExp_unregulated <- rep(NA, nrow(Master))
    
      
      #Initializing vectors for storage
      AdjPop <- list()
      for (skill in skillVector) {
        for (incomeType in 1:7) {
          consumptionValIndex[[skill]][[incomeType]] <- rep(NA, length(tmp))

          PopulationAlloc[[skill]][[incomeType]] <- list(rep(NA, length(tmp)),
                                                         rep(NA, length(tmp)))
          hSpendShares[[skill]][[incomeType]] <- list(rep(NA, length(tmp)),
                                                      rep(NA, length(tmp)))
          AdjPop[[skill]][[incomeType]] <- rep(NA, length(tmp))
        }
      }
      
      #Reg code vector (faster)
      Reg_code <- Master$Regulation_code
      
      #Storing list objects in vector for before storing in data frame (this is a lot faster than putting it directly in)
      for (row in 1:length(tmp)) { #Loop over all block groups
        if (is.numeric(tmp[[row]][[1]][1])) {
    
          Excess_demand_index[row] <- tmp[[row]]$ExcessDemand
          price_reg[row] <- tmp[[row]]$price
    
          houseExp_regulated[row] <- tmp[[row]]$housing_demand_expenditure[1]
          houseExp_unregulated[row] <- tmp[[row]]$housing_demand_expenditure[2]
        
          for (skill in skillVector) {  
            for (incomeType in 1:7) {
            
              consumptionValIndex[[skill]][[incomeType]][row] <- tmp[[row]]$consumption_Index[[skill]][incomeType]
              
              if (Reg_code[row] == 1) { #If partially regulated, disaggregate by zone
                  for (zone in c(1, 2)) {
                    PopulationAlloc[[skill]][[incomeType]][[zone]][row] <- tmp[[row]][["Populations"]][[skill]][incomeType, zone]
                    hSpendShares[[skill]][[incomeType]][[zone]][row] <- tmp[[row]][["housingExpenditureShare"]][[skill]][incomeType, zone]
                  }
                  AdjPop[[skill]][[incomeType]][row] <- tmp[[row]][["Populations"]][[skill]][incomeType, 1] +
                                                        tmp[[row]][["Populations"]][[skill]][incomeType, 2]
              }else{
                  for (zone in c(1, 2)) {
                    hSpendShares[[skill]][[incomeType]][[zone]][row] <- tmp[[row]][["housingExpenditureShare"]][[skill]][incomeType] #spend shares same across zones
                  }
                  AdjPop[[skill]][[incomeType]][row] <- tmp[[row]][["Populations"]][[skill]][incomeType]
              }
              
              
              
              
            }
          }
    
        }
      }
   
    
    #Creating output of master dataset to save
    Master_out <- Master
    
     
    #Regulated housing price
    Master_out["price_regulated"] <- Master_out$hedonicPrice #measured hedonic price for regulated structures only
    Master_out["price_unregulated"] <- price_reg #regulated price solution. 
   
    #If completely regulated/unregulated
    Master_out$price_unregulated[Master_out$Regulation_code == 2 | Master_out$Regulation_code == 0] <- Master_out$price_regulated[Master_out$Regulation_code == 2 | Master_out$Regulation_code == 0] #setting reg=unreg price if no within-block-group variation in regulation

    #Excess demand index at current solutions
    Master_out["ExcessDemand"] <- Excess_demand_index

    #checking maximum deviation from equilibrium
    print(paste0("The max excess demand (reg share) is ", max(abs(Master_out$ExcessDemand), na.rm = TRUE))) #pretty close.
 
    #Putting consumption values in data frame, + zonal population and spending share allocations
    for (skill in skillVector) {
      for (incomeType in 1:7) {
         Master_out[paste0("consumption_Val_", skillName[which(skill == skillVector)], incomeType)] <- consumptionValIndex[[skill]][[incomeType]]
         
         for (zone in c(1, 2)) {
           Master_out[paste0("hSpendShare_", skillName[which(skill == skillVector)], incomeType, "_z", zone)] <- hSpendShares[[skill]][[incomeType]][[zone]]
           Master_out[paste0("Population_type_", skillName[which(skill == skillVector)], incomeType, "_z", zone)] <- PopulationAlloc[[skill]][[incomeType]][[zone]]
           
         }
  
       }
    }
  
    #Syncing aggregate Population_type columns with cascade-adjusted totals from the solver.
    #For code == 1: total = sum of zonal allocations (reflects within-solver cascade at solution price).
    #For code == 0/2: total = returned Populations vector (reflects single-zone cascade at hedonicPrice).
    for (skill in skillVector) {
      for (incomeType in 1:7) {
        agg_col <- paste0("Population_type_", skillName[which(skill == skillVector)], incomeType)
        Master_out[[agg_col]] <- AdjPop[[skill]][[incomeType]]
      }
    }

    #Calculating lambda
     Master_out["lambda"] <- rep(NA, nrow(Master_out))
  
     #If regulation_code == 1 or 2, calculate lambda the traditional way (to target the measured land value per acre)
     Master_out$lambda[Master_out$Regulation_code == 1 | Master_out$Regulation_code == 2] <- (Master_out$IncomeStringency_model_rents[Master_out$Regulation_code == 1 | Master_out$Regulation_code == 2]/Master_out$UnitDensityRestriction_cl[Master_out$Regulation_code == 1 | Master_out$Regulation_code == 2])/
                                                                                             (Master_out$price_regulated[Master_out$Regulation_code == 1 | Master_out$Regulation_code == 2]^(Master_out$HS_Elasticity_imputed[Master_out$Regulation_code == 1 | Master_out$Regulation_code == 2] + 1))

     #Otherwise, assume land mass == ALAND and calculate lambda (for these regions this is a normalization and thus has NO impact on counterfactuals. This is because land mass and productivity per unit of land serve identical functions)
     Master_out$lambda[Master_out$Regulation_code == 0] <- houseExp_regulated[Master_out$Regulation_code == 0]/(Master_out$ALAND[Master_out$Regulation_code == 0]*(Master_out$price_regulated[Master_out$Regulation_code == 0]^(Master_out$HS_Elasticity_imputed[Master_out$Regulation_code == 0] + 1)))

     #Now, solving for land to clear housing markets
     Master_out["land_regulated"] <- rep(NA, nrow(Master_out))
     Master_out["land_unregulated"] <- rep(NA, nrow(Master_out))

     #if Regulation_code == 0, set ALAND = land (as a normalization!!)
     Master_out$land_unregulated[Master_out$Regulation_code == 0] <- Master_out$ALAND[Master_out$Regulation_code == 0] 
     Master_out$land_regulated[Master_out$Regulation_code == 0] <- 0 #zero land for this regulation code

     #If Regulation_code == 1 or 2, calculate regulated land the normal way (to clear housing markets) (this is the ratio between total housing spending and value per acre)
     Master_out$land_regulated[Master_out$Regulation_code == 1 | Master_out$Regulation_code == 2] <- houseExp_regulated[Master_out$Regulation_code == 1 | Master_out$Regulation_code == 2]/
                                                                                                     (Master_out$IncomeStringency_model_rents[Master_out$Regulation_code == 1 | Master_out$Regulation_code == 2]/Master_out$UnitDensityRestriction_cl[Master_out$Regulation_code == 1 | Master_out$Regulation_code == 2])

     #If Regulation code == 1, calculate unregulated land to clear housing markets (assuming no variation in lambda within block groups)
     Master_out$land_unregulated[Master_out$Regulation_code == 1] <-  houseExp_unregulated[Master_out$Regulation_code == 1]/
                                                                      (Master_out$lambda[Master_out$Regulation_code == 1]*(Master_out$price_unregulated[Master_out$Regulation_code == 1])^(Master_out$HS_Elasticity_imputed[Master_out$Regulation_code == 1] + 1))

  
     #If Regulation code == 2, unregulated land is zero.
     Master_out$land_unregulated[Master_out$Regulation_code == 2] <- 0

     #Removing block groups with infinite pricing (most block groups have extremely reasonable relative prices). This is due to numerical error (it is a number beyond maximum processed by R)
     #Also removing block groups where solutions could not be found
     print(paste0("removed ", nrow(Master_out) - nrow(Master_out[is.finite(Master_out$price_unregulated) & is.finite(Master_out$lambda) & Master_out$lambda > 0 & is.finite(Master_out$land_regulated) & is.finite(Master_out$land_unregulated), ])  ," due to no supply side sln"))
     Master_out <- Master_out[is.finite(Master_out$price_unregulated) & is.finite(Master_out$lambda) & Master_out$lambda > 0 & is.finite(Master_out$land_regulated) & is.finite(Master_out$land_unregulated), ]
   
     #and instances where we do not find a sln with small excess demand
     Master_out <- Master_out[Master_out$ExcessDemand < 0.01,]
   
     #Print number of block groups in final sample
     print(paste0("There are ", nrow(Master_out), " block groups remaining in the final (final) sample on this iteration."))

     #Drop calibration output columns irrelevant to the current skill specification before saving.
     #When pooled (bySkill_to_pass == FALSE): drop College/NoCollege variants of consumption_Val,
     #hSpendShare, and Population_type columns.
     #When by-skill (bySkill_to_pass == TRUE): drop the pooled (digit-only) variants of the same.
     if (bySkill_to_pass == FALSE) {
       Master_out <- Master_out %>%
         select(-matches("^(consumption_Val|hSpendShare|Population_type)_(College|NoCollege)_"))
     } else {
       Master_out <- Master_out %>%
         select(-matches("^consumption_Val_\\d"),
                -matches("^hSpendShare_\\d"),
                -matches("^Population_type_\\d"))
     }

     #Saving for use with other programs
     if (sample == "current") {
      write_dta(Master_out, paste0("DataV2/Counterfactuals/Master_post_calibration_bySkill", bySkill_to_pass, "_pref_", pref, ".dta"))
     }

     if (sample == "historical") {
      write_dta(Master_out, paste0("DataV2/Counterfactuals/Master_post_calibration_historical.dta"))
     }
  
    }
  }

  rm(list = ls())

} #end loop over samples


sink(NULL)


