#This file constructs a version of the shift-share instrument used in Davis, Gregory and Hartley (2024) used to predict neighborhood income.
#Requires Prepare_Slope_Raster.R. 

library(dplyr)
library(haven)
library(sf)
library(lfe) #FE regression, high dimensional fixed effects 
library(rlang)

#1. Import cross-sectional ACS data, which contains the income bins we will use for the construction of this instrument.
#   In addition, import share of slopes above 15 Degrees (as in Saiz 2010) to construct shares
  ACS <- read.csv("DataV2/US_Data/NHGIS/nhgis_20205_blck_grp.csv") %>% rename(State =      STATEA,
                                                                              County =     COUNTYA,
                                                                              Tract =      TRACTA,
                                                                              BlockGroup = BLKGRPA)
  #Load census block group total population counts
  Cens <- read.csv("DataV2/US_Data/NHGIS/nhgis_2020_blck_grp.csv") %>% rename(State =      STATEA,
                                                                              County =     COUNTYA,
                                                                              Tract =      TRACTA,
                                                                              BlockGroup = BLKGRPA) %>% select(State, County, Tract, BlockGroup,   
                                                                                                            U7B001)
  #Join to sample geography, select income distribution bins 
  ACS <- right_join(ACS, read_dta("DataV2/US_Data/Output/SampleGeography.dta"),
                    by = c("State", "County", "Tract", "BlockGroup")) %>% select("State", "County", "Tract", "BlockGroup",
                                                                               "CBSA", "CBSA_NAME", starts_with("AMR7E"))
  ACS <- left_join(ACS, Cens, by = c("State", "County", "Tract", "BlockGroup"))
  rm(Cens)

  #Generating fractional bins in the same way we do for the model
  ACS <- ACS %>% mutate(Pooled_Income_share_1 =  (AMR7E002 + AMR7E003 + AMR7E004 + AMR7E005)/AMR7E001,
                        Pooled_Income_share_2  = (AMR7E006 + AMR7E007 + AMR7E008 + AMR7E009)/AMR7E001,
                        Pooled_Income_share_3 =  (AMR7E011 + AMR7E012)/AMR7E001,
                        Pooled_Income_share_4 =  (AMR7E013)/AMR7E001,
                        Pooled_Income_share_5 =  (AMR7E014 + AMR7E015)/AMR7E001,
                        Pooled_Income_share_6 =  (AMR7E016)/AMR7E001,
                        Pooled_Income_share_7 =  (AMR7E017)/AMR7E001)

  #Rescale by population counts
    for (income_bin in 1:7) {
    
        ACS[[paste0("Pooled_Income_bin_", income_bin)]] <- ACS[[paste0("Pooled_Income_share_", income_bin)]]*ACS$U7B001
  
    }
  
   ACS <- ACS %>% select(State, County, Tract, BlockGroup, CBSA, CBSA_NAME, starts_with("Pooled"))
   
  
  #load topography variables, merging
  Topography <- readRDS("DataV2/US_Data/Instrument/Slope_Extracted.RDS") %>% st_drop_geometry() %>% select(State,
                                                                                                           County, Tract, 
                                                                                                           BlockGroup,
                                                                                                           starts_with("Avg"),
                                                                                                           starts_with("Sd"),
                                                                                                           starts_with("fr")) %>%
                mutate(State = as.numeric(State), County = as.numeric(County),
                       Tract = as.numeric(Tract), BlockGroup = as.numeric(BlockGroup))            
    
  ACS <- left_join(ACS, Topography, by = c("State", "County", "Tract", "BlockGroup"))
  rm(Topography)
  
  #Remove missings and NaNs
  ACS <- ACS %>% filter(!is.na(Pooled_Income_bin_1) & !is.na(Avg_Slope) & !is.na(Sd_Elev)) 
  
  
######################################################################
# 2. Generating Prediction machine: choice probabilities for all types
#    in each metro area using only topographic variables
######################################################################
  
  #generate choice probabilities by type for each neighborhood by metro
  for (income_bin in 1:7) {
    
    ACS <- ACS %>% group_by(CBSA) %>% 
    
    mutate(!!sym(paste0("Choice_prob_bin_", income_bin)) := !!sym(paste0("Pooled_Income_bin_", income_bin))/sum(!!sym(paste0("Pooled_Income_bin_", income_bin))) )
                                                                              #take populations, divide by total populations in city for that type
  
  
  #Run regression with topographic variables and MSA fixed effects, predict choice probabilities and save as data
    ACS_nonmissing <- ACS[ACS[paste0("Choice_prob_bin_", income_bin)] > 0, ] %>% group_by(CBSA) %>% mutate(GroupCount = n()) %>% filter(GroupCount > 1)
    
    #store estimates
    est_store <- felm( formula = as.formula(paste0("log(Choice_prob_bin_", income_bin, ") ~ Avg_Slope + Avg_Elev + Sd_Elev + frSteepSlope_15pct + as.factor(CBSA_NAME)" )),
                       data = ACS_nonmissing)  
          #Note: must condition data on where choice probabilities are strictly positive; 
          # This is the "granularity" issue in discrete choice estimation. Note that this granularity issue is not a problem
          # for constructing the instrument because we predict average income using predicted income bins, which "smooths" things out.
    print(summary(est_store)) 
    
    coefs <- coef(est_store) #store coefficients
    
    #also print estimate on projected model
    print(summary(felm(formula = as.formula(paste0("log(Choice_prob_bin_", income_bin, ") ~ Avg_Slope + Avg_Elev + Sd_Elev + frSteepSlope_15pct | as.factor(CBSA_NAME)" )),
                       data = ACS_nonmissing) 
                  
                  ))
    
    #####################################
    #Generate predicted probabilities using model with estimated fixed effects, extrapolate to entire sample including where we observe zero counts
    ####################################
    
    # Generate model matrix for the entire dataset
    full_model_matrix <- model.matrix(
                                      as.formula(paste0("~ Avg_Slope + Avg_Elev + Sd_Elev + frSteepSlope_15pct + as.factor(CBSA_NAME)")),
                                      data = ACS
    )
    
    #Generate predictions
    common_cols <- intersect(names(coefs), colnames(full_model_matrix))
    ACS[paste0("pred_Choice_prob_bin_", income_bin)] <- exp(as.vector(full_model_matrix[, common_cols] %*% coefs[common_cols])) #generate log predictions, take exp for entire sample
    
    
    #Diagnostics:
    print("Correlation between within-city choice probabilities on entire sample")
    print(summary(   lm(formula = as.formula(paste0("pred_Choice_prob_bin_", income_bin, " ~ Choice_prob_bin_", income_bin)),
                        data = ACS)    ))
    
  }
  
   rm(ACS_nonmissing, full_model_matrix)
      
  ######################################################################
  # 3. Generate predicted income shares using this predicted choice probabilities 
  ######################################################################
  
  for (income_bin in 1:7) {
    
    #Get metro level actual choice probabilities by type  
    ACS <- ACS %>% group_by(CBSA) %>% mutate(cityPop := sum(!!sym(paste0("Pooled_Income_bin_", income_bin)))) %>% ungroup() %>%
                                      mutate(!!sym(paste0("City_choice_prob_bin_", income_bin)) := cityPop/sum(!!sym(paste0("Pooled_Income_bin_", income_bin))))
    
    
  }
  
  
  # Get neighborhood shares using standard formula (Equation 8 in text) using metro level choice probabilities and neighborhood level predicted probabilities
  for (income_bin in 1:7) {
    
    #Metro choice shares * pred_Choice_prob_bin_ ...
    ACS[paste0("pred_Income_bin_", income_bin)] <- ACS[[paste0("City_choice_prob_bin_", income_bin)]]*ACS[[paste0("pred_Choice_prob_bin_", income_bin)]]
    
    #NA's should be mapped to zero predicted probabilities (is this what is driving massive variation???)
    ACS[[paste0("pred_Income_bin_", income_bin)]][is.na(ACS[[paste0("pred_Income_bin_", income_bin)]])] <- 0
    
    
  }
  
  #Finally, predict neighborhood income using measures of center for each income bin
  #Loading measures of center for each income group 
  center_wages <- read_dta("DataV2/US_Data/Output/CityProd_individual.dta") %>% select(CBSA, starts_with("ability_grp")) 
  
  #Sum up shares x center wages to get predicted average income
  ACS <- left_join(ACS, center_wages, by = "CBSA")
  
  #Getting total predicted number of people in neighborhood
  ACS["predicted_nhood_pop"] <- rep(0, nrow(ACS))
  
  for (income_bin in 1:7) {
    
    #Total population of given type
    ACS[paste0("Total_pop_bin_", income_bin)] <- sum(ACS[[paste0("Pooled_Income_bin_", income_bin)]])
    
    #Culmulative sum given predicted populations 
    ACS$predicted_nhood_pop <- ACS$predicted_nhood_pop + ACS[[paste0("Total_pop_bin_", income_bin)]]*ACS[[paste0("pred_Income_bin_", income_bin)]]
    
  }
  
  #once you have total predicted neighborhood populations, get the neighborhood level shares
  ACS["DGH_instrument_AverageIncome"] <- rep(0, nrow(ACS))
  
  for (income_bin in 1:7) {
   
     ACS[paste0("pred_neighborhood_shares_bin_", income_bin)] <- ACS[[paste0("Total_pop_bin_", income_bin)]]*ACS[[paste0("pred_Income_bin_", income_bin)]]/ACS$predicted_nhood_pop
     
     ACS$DGH_instrument_AverageIncome <- ACS$DGH_instrument_AverageIncome + ACS[[paste0("pred_neighborhood_shares_bin_", income_bin)]]*
                                                                            ACS[[paste0("ability_grp", income_bin)]]
  }
  
  
  #Selecting and saving final dataset
  ACS <- ACS %>% select(State, County, Tract, BlockGroup, CBSA, DGH_instrument_AverageIncome, starts_with("Avg"),
                                                                                              starts_with("Sd"),
                                                                                              starts_with("fr") ) 
  #Saving for use with other programs
  write_dta(ACS, "DataV2/US_Data/Instrument/DGH_pred_income_instrument.dta")
  
  rm(list = ls())
  
  