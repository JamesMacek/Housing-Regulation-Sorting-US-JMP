###_________MAIN PARAMETERS_________########

#BASELINE (After running precalibration module on Calibrate_ConsumptionValues_SupplyShifters.R)
wN_elast <- 5.5000

#BASELINE
rho = wN_elast #neighborhood migration elasticity = wN_elast 
rho_se = 1.2   #(Standard error from Baum-Snow and Han (2025) estimate of 8.5 to check robustness of estimates given parameter uncertainty


#Robustness, differing migration elasticities
theta =       list("Pooled" =    4.15,       # Hornbeck and Moretti, 2024 ReStat (pooled estimate across education types)         
                   "College" =   5.2,
                   "NoCollege" = 3.2)        # Differing estimates of the within vs across city migration elasticity 



#assumed beta if assuming homothetic preferences
beta = 0.2 #Aggregate spending share under no regulation (to be used in purely homothetic model)

#Preference parameters (After running precalibration module on Calibrate_ConsumptionValues_SupplyShifters.R)
beta_StGeary <- 0.091978
min_hReq <- 3853.1365

#Elasticity of substitution from the skills-based version of the model
sigma <- 1.3 #Card (2003)


#################################################################################################
#________________________________OTHER CALIBRATION/DATA BASED ASSUMED PARAMETERS_______________##
#################################################################################################

# Stringency parameters
regulation_censoring <- 100000 #parameter by which to censor regulation for all neighborhoods that are more stringent
                               #since we also observe censored income distributions. 
                               #Corresponds to yearly payments made to consume a house on a minimal lot

#Convert housing wealth to flow cost. Lower values imply smaller regulatory stringency.
Convert_value_to_yr_flow_cost <-    0.0418  #Nationwide median user cost rates 

#Use Murphy_et_al user costs varying at PUMA level
use_Murphy_et_al_user_cost <-       FALSE #For robustness

#Use adjusted regulated housing unit shares -- assume all lots below minimal lot constitute "unregulated structures"
adjust_RegulatedHousingUnitShare <- FALSE

# Robustness: which vintage of lot sizes to use for density restrictions.
# "baseline" : current all-years modal lot size (main specification)
# "post1940"  : modal lot size computed from post-1940 structures only
# "post1970"  : modal lot size computed from post-1970 structures only
density_restriction_vintage <- "baseline"


#No skill heterogeneity
noSkill_heterogeneity <- FALSE #set this to have every type's income the same at the median bin. 

#DEFAULT FOR PUBLICATION: no murphy et al user cost variation, baseline vintage, no adjustment of RegulatedHousingUnitShares; skill heterogeneity == FALSE 
# Set these to different vals for robustness.

