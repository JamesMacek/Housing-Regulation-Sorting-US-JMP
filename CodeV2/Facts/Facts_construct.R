#PACKAGES
library(sf)
library(haven)         #Reading stata.dta files 
library(dplyr)
library(readr)
library(collapse)
library(stringr)
library(labelled)
library(estimatr)
library(fixest)        #feols: IV (2SLS) + OLS with KP-F diagnostics
library(modelsummary)  #publication-quality regression tables (tinytable backend)
library(tinytable)     #group_tt() for column headers; save_tt() for .tex/.html output
library(here)          #for maps api
library(purrr)         #for openStreetMap
library(viridis)       #for colors

#Plotting
library(ggplot2)
library(patchwork) #combining plots

#gam package (generalized additive models) for Facts
library(mgcv)
library(gratia) #for helping to plot these

options(scipen = 5) #limit scientific

#Date created: August 26th, 2022
#requires output from a whole host of programs-- namely Merge_stringency.R and NaNDA_Construct.R

#LOGS:

#_______PARAMETERS & FUNCTIONS_________________________________________________________________________________
source("CodeV2/Facts/Parameters/Facts_parameters.R")
source("CodeV2/Facts/Functions/Facts_functions.R")
source("CodeV2/Counterfactual/Functions/OpenStreetMapping_Functions.R")
#______________________________________________________________________________________________________________

#importing data
load(file = "DataV2/US_Data/Output/CBSA_med_house_price.Rdata")
load(file = "DataV2/US_Data/Output/Constructed_Block_V2.Rdata")

#Converting density to square miles...
US_BLOCK$Housing_density <- US_BLOCK$Housing_density*640

# Merge city-level variance of log wages onto US_CBSA_2010_c for use in city-level regressions.
# Var_LogWage_Pooled (and _hist) are estimated from individual-level Mincer regressions in
# Construct_CityWages.do and already live in US_BLOCK (constant within CBSA).
wage_var_cbsa <- US_BLOCK %>%
  dplyr::select(CBSA, Var_LogWage_Pooled, Var_LogWage_Pooled_hist) %>%
  dplyr::distinct(CBSA, .keep_all = TRUE)
US_CBSA_2010_c <- left_join(US_CBSA_2010_c, wage_var_cbsa, by = "CBSA")
rm(wage_var_cbsa)

#Quantiles of city distributions on various statistics for robustness
for (qtile in c("", "_dens", "_pop", "_wage")) {
  load(file = paste0("DataV2/US_Data/Output/CBSA_quantiles", qtile, ".Rdata"))
}

#Formulas to use for regressions
controls <-   "demeaned_median_bage + demeaned_household_size + demeaned_car_share + demeaned_family_share + dm_car_transport_share +
               dm_public_transport_share + demeaned_avg_travel_time + demeaned_white_share +
               demeaned_perf_arts_dens + demeaned_spec_sports_dens +
               demeaned_casino_dens + demeaned_rec_act_dens + demeaned_prop_park_area_tract +
               demeaned_count_tri_facilities + demeaned_stops_per_sqmile + demeaned_frestaurant_dens +
               demeaned_fastfood_dens + demeaned_coffee_dens + demeaned_bar_dens +
               demeaned_perennial_snow + demeaned_deciduous_forest + demeaned_evergreen_forest +
               demeaned_mixed_forest + demeaned_shrubs + demeaned_herbaceous + demeaned_woody_wetlands +
               demeaned_herbaceous_wetlands + rank_inv_D2CBD + Var_LogWage_Pooled" #baseline set of controls

#BASELINE FORMULAS for GAM models
excluded_controls_income_formula <- as.formula('demeaned_log_Income ~ s(rank_density_CBSA, k = 1, bs = "cr") + rank_inv_D2CBD')
included_controls_income_formula <- as.formula(paste('demeaned_log_Income ~ s(rank_density_CBSA, k = 1, bs = "cr") + ', controls, sep = " ")) 
excluded_controls_stringency_formula <- as.formula('demeaned_stringency ~ s(rank_density_CBSA, k = 1, bs = "cr") + rank_inv_D2CBD')
included_controls_stringency_formula <- as.formula(paste('demeaned_stringency ~ s(rank_density_CBSA, k = 1, bs = "cr") + ', controls, sep = " ")) 

#Additional variables for analysis
US_BLOCK["log_Average_income"] <- log(US_BLOCK$Average_income)
US_BLOCK <- US_BLOCK %>% group_by(CBSA) %>% mutate(demeaned_LandValueDensity = (LandValueDensity_matched - mean(LandValueDensity_matched, na.rm = TRUE))/1000000) #in millions

#Baseline Sample definitions of superstar cities based on productivity
top <- US_BLOCK[US_BLOCK$PooledWage > as.numeric(quantile_CBSA_wage["75.0%"]),]
bot <- US_BLOCK[US_BLOCK$PooledWage < as.numeric(quantile_CBSA_wage["75.0%"]),]

baselineSampleNames =  list("Superstar" = "Top 25% \n Productive Cities",
                            "nonSuperstar" = "All other cities") #Passes to flexibleEstimation function 
                                        
#_____________________________________________________________________________________________
#Fact1: "Stronger income sorting on density in dense (large) cities "
#_____________________________________________________________________________________________
 
#Baseline regression of income on density, 
Income.plot <- flexibleEstimation(Dataframe_list = list("Superstar" = top,
                                                        "nonSuperstar" = bot),
                                  formula = excluded_controls_income_formula,
                                  SampleNames = baselineSampleNames  ) +
                    xlab("Density quantiles (Block Group level)") +
                    ylab("Log Average Income (demeaned by MSA)") +  
                    theme_gray(base_size = 15) & theme(legend.position = "bottom", plot.title = element_text(hjust = 0.5))
ggsave("DataV2/US_Data/Output/income.png", plot = Income.plot, 
        width = 24, height = 15, units = "cm")


#Residualized versions of these plots...
Income_resid.plot <- flexibleEstimation(Dataframe_list = list("Superstar" = top,
                                                               "nonSuperstar" = bot),
                                        formula = included_controls_income_formula,
                                        SampleNames = baselineSampleNames ) +
  xlab("Density quantiles (Block Group level)") +
  ylab("Log Average Income \n (demeaned by MSA, residualized by controls)") +  
  theme_gray(base_size = 15) & theme(legend.position = "bottom", plot.title = element_text(hjust = 0.5))
ggsave("DataV2/US_Data/Output/income_residualized.png", plot = Income_resid.plot, 
       width = 24, height = 15, units = "cm")

#Combining residualized plots for paper
(Income.plot + ggtitle("Panel A")) + (Income_resid.plot + ggtitle("Panel B")) + 
  plot_layout(guides = "collect") & theme(legend.position = "bottom", plot.title = element_text(hjust = 0.5))
ggsave("DataV2/US_Data/Output/income_combined.png", width = 24, height = 15, units = "cm")


#_______CHECKING LINEAR REGRESSION RESULTS DIRECTLY____________________________________________
#Using a linear regression to check relative slopes in income
linear_income_formula <- as.formula(paste('demeaned_log_Income ~ rank_density_CBSA'))
print(summary(lm_robust(formula = linear_income_formula, data = top)))
print(summary(lm_robust(formula = linear_income_formula, data = bot)))

linear_income_formula <- as.formula(paste('demeaned_log_Income ~ rank_density_CBSA + ', controls, sep = " "))
print(summary(lm_robust(formula = linear_income_formula, data = top)))
print(summary(lm_robust(formula = linear_income_formula, data = bot)))

#_________________________________________________________________________________
# Fact2: "This variation is explained by the prices of minimal lots"
#_________________________________________________________________________________

Stringency.plot <- flexibleEstimation(Dataframe_list = list("Superstar" = top,
                                                            "nonSuperstar" = bot),
                                      formula = excluded_controls_stringency_formula,
                                      SampleNames = baselineSampleNames   ) +
                  xlab("Density quantiles (Block Group level)") +
                  ylab("Regulatory Stringency (demeaned by MSA)") + 
                  theme_gray(base_size = 15) & theme(legend.position = "bottom", plot.title = element_text(hjust = 0.5))
ggsave("DataV2/US_Data/Output/income_stringency.png", plot = Stringency.plot, width = 24, height = 15, units = "cm")
  
  
Stringency_resid.plot <- flexibleEstimation(Dataframe_list = list("Superstar" = top,
                                                                  "nonSuperstar" = bot),
                                            formula = included_controls_stringency_formula,
                                            SampleNames = baselineSampleNames   ) +
                         xlab("Density quantiles (Block Group level)") +
                         ylab(paste0("Regulatory Stringency", " \n ", "(demeaned by MSA, residualized by controls)")) & 
                         theme(legend.position = "bottom", plot.title = element_text(hjust = 0.5))
ggsave("DataV2/US_Data/Output/income_stringency_residualized.png", plot = Stringency_resid.plot, width = 24, height = 15, units = "cm")

  #Decomposing variation into three components:
  
  #1) Physical density restriction (units/acre)
    excluded_controls_density_formula <- as.formula('demeaned_densrestriction ~ s(rank_density_CBSA, k = 5, bs = "cr") + rank_inv_D2CBD')
    
    flexibleEstimation(Dataframe_list = list("Superstar" = top,
                                             "nonSuperstar" = bot),
                       formula = excluded_controls_density_formula,
                       SampleNames = baselineSampleNames   ) +
      xlab("Ranked housing unit density (Block Group level)") +
      ylab("Density Restriction (Acres/Unit) (demeaned by MSA)") + theme_gray(base_size = 15) & 
      theme(legend.position = "bottom", plot.title = element_text(hjust = 0.5))
ggsave("DataV2/US_Data/Output/income_stringency_physLotSize.png", width = 24, height = 15, units = "cm")
  
  #2) Land Values

    excluded_controls_density_formula <- as.formula('demeaned_LandValueDensity ~ s(rank_density_CBSA, k = 5, bs = "cr") + rank_inv_D2CBD')
    flexibleEstimation(Dataframe_list = list("Superstar" = top,
                                           "nonSuperstar" = bot),
                       formula = excluded_controls_density_formula,
                       SampleNames = baselineSampleNames   ) +
    xlab("Ranked housing unit density (Block Group level)") +
    ylab("Land value ($1m/acre) (demeaned by MSA)") + theme_gray(base_size = 15) & 
    theme(legend.position = "bottom", plot.title = element_text(hjust = 0.5))
  ggsave("DataV2/US_Data/Output/income_stringency_LandValues.png", width = 24, height = 15, units = "cm")

  #3) Regulated housing unit shares
  
    excluded_controls_density_formula <- as.formula('demeaned_regulated_housing_share ~ s(rank_density_CBSA, k = 5, bs = "cr") + rank_inv_D2CBD')
    flexibleEstimation(Dataframe_list = list("Superstar" = top,
                                             "nonSuperstar" = bot),
                       formula = excluded_controls_density_formula,
                       SampleNames = baselineSampleNames   ) +
      xlab("Ranked housing unit density (Block Group level)") +
      ylab("Share of housing units in Regulated Structures (demeaned by MSA)") + theme_gray(base_size = 15) & 
      theme(legend.position = "bottom", plot.title = element_text(hjust = 0.5))
  ggsave("DataV2/US_Data/Output/income_stringency_RegUnitShare.png", width = 24, height = 15, units = "cm")
  
    
#______________________________________________________________________________________________
# Replicating negative income sorting on density plots allowing for average intercept to differ
#______________________________________________________________________________________________

#Plotting these residualized plots, storing...
      flexibleEstimation(Dataframe_list = list("Superstar" = top,
                                         "nonSuperstar" = bot),
                         formula = excluded_controls_income_formula,
                         SampleNames = baselineSampleNames,
                         interceptDifference = "log_Average_income") + 
                        xlab("Ranked housing unit density (Block Group level)") +
                        ylab(paste0("Log Average Income", "\n", "(demeaned by MSA, intercept varies by sample)")) +
                        theme_gray(base_size = 15) &
                        theme(legend.position = "bottom", plot.title = element_text(hjust = 0.5))
ggsave("DataV2/US_Data/Output/income_int.png", width = 24, height = 15, units = "cm")


#______________________________________________________________________________________________
# Regressions allowing for average intercept to vary: Demeaned stringency
#______________________________________________________________________________________________
Stringency_intercept.plot <- flexibleEstimation(Dataframe_list = list("Superstar" = top,
                                                                      "nonSuperstar" = bot),
                                                formula = excluded_controls_stringency_formula,
                                                SampleNames = baselineSampleNames,
                                                interceptDifference = "IncomeStringency_cl") + 
                             xlab("Density quantiles (Block Group level)") +
        labs(y = paste0("Regulatory Stringency", "\n", "(demeaned by MSA, mean varies by sample)")) +
        ggtitle("Panel B") + theme_gray(base_size = 15)

#Combined plot for paper
Stringency.plot + ggtitle("Panel A") + Stringency_intercept.plot + plot_layout(guides = "collect") &
                  theme(legend.position = "bottom", plot.title = element_text(hjust = 0.5))
ggsave("DataV2/US_Data/Output/incomestringency_combined.png", width = 24, height = 15, units = "cm")

#Four-panel combined figure: income sorting (A, B) + stringency sorting (C, D)
(Income.plot + ggtitle("Panel A")) + (Stringency_intercept.plot + ggtitle("Panel B")) +
  plot_layout(ncol = 2, guides = "collect") & theme(legend.position = "bottom", plot.title = element_text(hjust = 0.5))
ggsave("DataV2/US_Data/Output/facts_combined.png", width = 24, height = 15, units = "cm")


#________________RAW REGRESSIONS OF INCOME ON STRINGENCY________________________
print("Raw regressions of income on stringency (linear specification")
print(summary(lm( Average_income ~ IncomeStringency_cl, data = US_BLOCK))) #almost uncorrelated, but driven by ultra stringent locations

print("Raw regression removing outlier neighborhoods where minimal lot costs more than 2.5 million a year (only 0.5% of sample with outliers removed from the model)")
print(summary(lm( Average_income ~ IncomeStringency_cl, data = US_BLOCK[US_BLOCK$IncomeStringency_cl < 2500000,])))
#removes 1000 block groups only, correlation jumps up substantially; these are outliers. R^2 40% reported in text. 
#Correlation even higher in logs (44%) (after removing ~ 20k block groups assigned zero regulatory stringency by cleaning process)


#Correlation with individual components of the index
print(summary(lm( Average_income ~ UnitDensityRestriction_cl, data = US_BLOCK[US_BLOCK$IncomeStringency_cl < 2500000 & 
                                                                              US_BLOCK$LandValueDensity_matched < 100000000,])))
print(summary(lm( Average_income ~ UnitDensityRestriction_cl*regulated_housingUnit_share, data = US_BLOCK[US_BLOCK$IncomeStringency_cl < 2500000 & 
                                                                                                          US_BLOCK$LandValueDensity_matched < 100000000,])))
print(summary(lm( Average_income ~ LandValueDensity_matched, data = US_BLOCK[US_BLOCK$IncomeStringency_cl < 2500000 & 
                                                                             US_BLOCK$LandValueDensity_matched < 100000000,])))
print(summary(lm( Average_income ~ LandValueDensity_matched*UnitDensityRestriction_cl*regulated_housingUnit_share, 
                  data = US_BLOCK[US_BLOCK$IncomeStringency_cl < 2500000 & 
                  US_BLOCK$LandValueDensity_matched < 100000000,])))

# Conclusion: Interaction term explains essentially 95% of the cross-sectional variation in neighborhood income relative
# to linear model where all pairwise combinations of interactions + additional variables. Reported in the text. 
# Suggests interacted measure of regulation extremely powerful. 


rm(top, bot)
#__________________________________________________________________________________



  
  ##################################################################################################################################
  # Other Robustness: Measure income density gradients, regress on productivity in cross section and change in
  # Stringency density gradient. Also calculate age density gradient! 
  ##################################################################################################################################

  
  US_CBSA_2010_c["Income_dens_gradient"] <- rep(NA, nrow(US_CBSA_2010_c))
  US_CBSA_2010_c["Income_dens_gradient_hist"] <- rep(NA, nrow(US_CBSA_2010_c))
  US_CBSA_2010_c["Stringency_dens_gradient"] <- rep(NA, nrow(US_CBSA_2010_c))
  US_CBSA_2010_c["Stringency_dens_gradient_hist"] <- rep(NA, nrow(US_CBSA_2010_c))
  US_CBSA_2010_c["Age_dens_gradient"] <- rep(NA, nrow(US_CBSA_2010_c))
  US_CBSA_2010_c["Age_dens_gradient_hist"] <- rep(NA, nrow(US_CBSA_2010_c))
  
  
  for (CBSA in sort(unique(US_BLOCK$CBSA_NAME))) {
    
    #Restrict sample to where stringency measures can be calculated...
    if (any(!is.na(US_BLOCK[US_BLOCK$CBSA_NAME == CBSA,]$demeaned_stringency)) & any(!is.na(US_BLOCK[US_BLOCK$CBSA_NAME == CBSA,]$demeaned_stringency_hist))) {
   
   #Current gradient
   US_CBSA_2010_c$Income_dens_gradient[US_CBSA_2010_c$CBSA_NAME == CBSA] <-
     lm(demeaned_log_Income ~ rank_density_CBSA + rank_inv_D2CBD, data = US_BLOCK[US_BLOCK$CBSA_NAME == CBSA,])$coefficients["rank_density_CBSA"]
   
   US_CBSA_2010_c$Stringency_dens_gradient[US_CBSA_2010_c$CBSA_NAME == CBSA] <-
     lm(demeaned_stringency ~ rank_density_CBSA + rank_inv_D2CBD, data = US_BLOCK[US_BLOCK$CBSA_NAME == CBSA,])$coefficients["rank_density_CBSA"]
   
   US_CBSA_2010_c$Age_dens_gradient[US_CBSA_2010_c$CBSA_NAME == CBSA] <-
     lm(demeaned_avg_age ~ rank_density_CBSA + rank_inv_D2CBD, data = US_BLOCK[US_BLOCK$CBSA_NAME == CBSA,])$coefficients["rank_density_CBSA"]
   
   #Historical gradient
   US_CBSA_2010_c$Income_dens_gradient_hist[US_CBSA_2010_c$CBSA_NAME == CBSA] <-
     lm(demeaned_log_Income_hist ~ rank_density_CBSA_hist + rank_inv_D2CBD, data = US_BLOCK[US_BLOCK$CBSA_NAME == CBSA,])$coefficients["rank_density_CBSA_hist"]
   
   US_CBSA_2010_c$Stringency_dens_gradient_hist[US_CBSA_2010_c$CBSA_NAME == CBSA] <-
     lm(demeaned_stringency_hist ~ rank_density_CBSA_hist + rank_inv_D2CBD, data = US_BLOCK[US_BLOCK$CBSA_NAME == CBSA,])$coefficients["rank_density_CBSA_hist"]
   
   US_CBSA_2010_c$Age_dens_gradient_hist[US_CBSA_2010_c$CBSA_NAME == CBSA] <-
     lm(demeaned_avg_age_hist ~ rank_density_CBSA_hist + rank_inv_D2CBD, data = US_BLOCK[US_BLOCK$CBSA_NAME == CBSA,])$coefficients["rank_density_CBSA_hist"]
   
    } 
   
  }
  
  #Difference in gradients over time
  US_CBSA_2010_c$delta_income_dens_gradient    <- US_CBSA_2010_c$Income_dens_gradient    - US_CBSA_2010_c$Income_dens_gradient_hist #change in income density gradient (signed)
  US_CBSA_2010_c$delta_stringency_dens_gradient <- US_CBSA_2010_c$Stringency_dens_gradient - US_CBSA_2010_c$Stringency_dens_gradient_hist
  US_CBSA_2010_c$delta_age_dens_gradient        <- US_CBSA_2010_c$Age_dens_gradient        - US_CBSA_2010_c$Age_dens_gradient_hist
  US_CBSA_2010_c$delta_Var_LogWage_Pooled       <- US_CBSA_2010_c$Var_LogWage_Pooled       - US_CBSA_2010_c$Var_LogWage_Pooled_hist
  
  #Regression -- unit wage increase associated with -1.25 differences in income-density gradient. Pretty large!
  print(summary(lm_robust(formula = Income_dens_gradient ~ PooledWage, data = US_CBSA_2010_c)))
  
  #See if density gradients co-move, OLS of
  print(summary(lm_robust(formula = delta_income_dens_gradient ~ scale(delta_stringency_dens_gradient), 
                          data = US_CBSA_2010_c)))
              #Co-move upward accoridng to OLS, p value = 0.0009 according to OLS
              # 1sd change in stringency density gradient implies -0.04 change to income density gradient (i.e. 4% drop in difference between low and high dens neighborhoods)

  ##################################################################################################################################
  # IV: Change in repeat sales index ~ delta_income_dens_gradient | Bartik_emp_growth_age
  #
  # Identification argument:
  #   The Bartik age shock predicts which cities received city-wide labour demand shocks, based on national trends for delayed retirement
  #   Cities that grew the most were cities that were initially young.
  #   Requires controlling for change in age gradient as control variable; conditioning on mechanical sorting effects.  
  #   
  #
  #   First stage:  log_price_growth ~ Bartik_emp_growth_age
  #   Reduced form: delta_income_dens_gradient           ~ Bartik_emp_growth_age
  #   IV (2SLS):    delta_income_dens_gradient           ~ log_price_growth | Bartik_emp_growth_age
  ##################################################################################################################################
  
  #Load Bartik shocks (year == 2020 row carries the 2010-2020 growth shock, lagged shares anchored at 2010)
  Bartik_shocks <- read_dta("DataV2/US_Data/LODES/Bartik_shocks.dta") %>%
    filter(year == 2020) %>%
    select(CBSA, Actual_emp_growth_age, Bartik_emp_growth_age) %>%
    mutate(CBSA = as.character(CBSA))
  
  US_CBSA_IV <- US_CBSA_2010_c %>%
    mutate(CBSA = as.character(CBSA)) %>%
    left_join(Bartik_shocks, by = "CBSA")

  # --- Merge in repeat sales price growth index (CBSA-level, from repeatSales_city_level.R) ---
  rs_index <- readRDS("DataV2/US_Data/Output/repeatSales_city_level.Rda") %>%
    select(CBSA, log_price_growth) %>%
    mutate(CBSA = as.character(CBSA))

  US_CBSA_IV <- US_CBSA_IV %>%
    left_join(rs_index, by = "CBSA")

  rm(rs_index)

  # --- Working sample: non-missing on all key variables ---
  US_CBSA_IV <- US_CBSA_IV %>%
    filter(!is.na(log_price_growth)            &
           !is.na(delta_income_dens_gradient)  &
           !is.na(Bartik_emp_growth_age)       &
           !is.na(delta_Var_LogWage_Pooled)) #final variable only drops 3 very small MSAs; no affect on results 

  cat("IV sample size:", nrow(US_CBSA_IV), "CBSAs\n")

  # Standardize all key variables so coefficients are in SD units
  # (makes first-stage F and betas directly comparable; remove scale() for raw units)
  US_CBSA_IV <- US_CBSA_IV %>%
    mutate(
      z_Bartik_age       = scale(Bartik_emp_growth_age),        # instrument   # outcome
      z_log_price_growth = scale(log_price_growth)              # endogenous regressor
    )



  ##################################################################################################################################
  # IV (2SLS) and OLS via fixest::feols
  #
  # feols IV syntax:  y ~ exog_controls | endog ~ instrument
  # KP-F = Kleibergen-Paap Wald rk F statistic (robust first-stage F in the just-identified case).
  # Reported via fitstat(..., "ivf") and echoed in the etable footer.
  # Stock-Yogo 10% maximal IV size critical value: 16.38 (one endogenous variable).
  ##################################################################################################################################

  # --- IV models ---
  iv_base     <- feols(delta_income_dens_gradient ~ 1                       | z_log_price_growth ~ z_Bartik_age,
                       data = US_CBSA_IV, weights = ~City_housing_pop, vcov = "hetero")
  iv_controls <- feols(delta_income_dens_gradient ~ delta_age_dens_gradient + delta_Var_LogWage_Pooled + City_housing_pop + CBSA_med_house_value | z_log_price_growth ~ z_Bartik_age,
                       data = US_CBSA_IV, weights = ~City_housing_pop, vcov = "hetero")

  # First-stage diagnostics (automatically extracted from feols IV object)
  cat("\n--- IV (no controls) ---\n");             print(summary(iv_base))
  cat("\n--- IV (with controls) ---\n"); print(summary(iv_controls))

  # KP-F statistic
  kpf_base     <- fitstat(iv_base,     "kpr")[[1]]$stat
  kpf_controls <- fitstat(iv_controls, "kpr")[[1]]$stat
  cat("\nKP-F (no controls):           ", round(kpf_base,     2), "\n")
  cat("KP-F (with controls): ", round(kpf_controls, 2), "\n")

  # --- OLS models (for comparison — reveals direction and magnitude of endogeneity bias) ---
  ols_base     <- feols(delta_income_dens_gradient ~ z_log_price_growth,
                        data = US_CBSA_IV, weights = ~City_housing_pop, vcov = "hetero")
  ols_controls <- feols(delta_income_dens_gradient ~ z_log_price_growth + delta_age_dens_gradient + delta_Var_LogWage_Pooled + City_housing_pop + CBSA_med_house_value,
                        data = US_CBSA_IV, weights = ~City_housing_pop, vcov = "hetero")

  ##################################################################################################################################
  # REGRESSION TABLE
  # Panel A (top):    Second-stage / OLS coefficients — 4 columns
  # Panel B (middle): First-stage coefficients — IV columns only, OLS cells blank
  # Footer:           N, R², KP-F statistic
  # Built directly as LaTeX (talltblr) to match target table style exactly.
  ##################################################################################################################################

  # Helper: extract formatted "coef***" and "(se)" strings from a coeftable row
  fmt_coefse <- function(ct, varname, digits = 3) {
    b     <- ct[varname, "Estimate"]
    se    <- ct[varname, "Std. Error"]
    p     <- ct[varname, "Pr(>|t|)"]
    stars <- dplyr::case_when(p < 0.01 ~ "***", p < 0.05 ~ "**", p < 0.1 ~ "*", TRUE ~ "")
    list(coef = paste0(formatC(b,  format = "f", digits = digits), stars),
         se   = paste0("(", formatC(se, format = "f", digits = digits), ")"))
  }

  # Extract coefficient tables (second stage for IV, OLS for ols_*)
  ct_ols_base <- coeftable(ols_base)
  ct_ols_ctrl <- coeftable(ols_controls)
  ct_iv_base  <- coeftable(iv_base)
  ct_iv_ctrl  <- coeftable(iv_controls)

  # Panel A: price-growth coefficient (OLS raw name; IV exposes "fit_" prefix)
  pg_o1 <- fmt_coefse(ct_ols_base, "z_log_price_growth")
  pg_o2 <- fmt_coefse(ct_ols_ctrl, "z_log_price_growth")
  pg_i3 <- fmt_coefse(ct_iv_base,  "fit_z_log_price_growth")
  pg_i4 <- fmt_coefse(ct_iv_ctrl,  "fit_z_log_price_growth")

  # Panel A: age-density gradient (only in controls specs)
  ag_o2 <- fmt_coefse(ct_ols_ctrl, "delta_age_dens_gradient")
  ag_i4 <- fmt_coefse(ct_iv_ctrl,  "delta_age_dens_gradient")

  # Panel A: change in variance of log wages (only in controls specs)
  vw_o2 <- fmt_coefse(ct_ols_ctrl, "delta_Var_LogWage_Pooled")
  vw_i4 <- fmt_coefse(ct_iv_ctrl,  "delta_Var_LogWage_Pooled")

  # GoF
  nobs_val <- nobs(ols_base)
  r2_1 <- formatC(as.numeric(r2(ols_base)["r2"]),     format = "f", digits = 3)
  r2_2 <- formatC(as.numeric(r2(ols_controls)["r2"]), format = "f", digits = 3)

  # Panel B: first-stage coefficients
  fs_ct_base <- coeftable(iv_base$iv_first_stage[[1]])
  fs_ct_ctrl <- coeftable(iv_controls$iv_first_stage[[1]])

  bt_3  <- fmt_coefse(fs_ct_base, "z_Bartik_age")
  bt_4  <- fmt_coefse(fs_ct_ctrl, "z_Bartik_age")
  fa_4  <- fmt_coefse(fs_ct_ctrl, "delta_age_dens_gradient")
  fvw_4 <- fmt_coefse(fs_ct_ctrl, "delta_Var_LogWage_Pooled")

  kpf3 <- round(kpf_base,     2)
  kpf4 <- round(kpf_controls, 2)

  # Build LaTeX table directly
  tex_lines <- c(
    "\\begin{talltblr}[         %% tabularray outer open",
    "note{}={\\scriptsize * p $<$ 0.1, ** p $<$ 0.05, *** p $<$ 0.01}]                     %% tabularray outer close",
    "{                     %% tabularray inner open",
    "colspec={Q[]Q[]Q[]Q[]Q[]},",
    "hline{2}={5}{solid, black, 0.05em},",
    "hline{2}={2,4}{solid, black, 0.05em, l=-0.5},",
    "hline{2}={3}{solid, black, 0.05em, r=-0.5},",
    "hline{1}={1-5}{solid, black, 0.1em},",
    "column{3,5}={}{halign=c},",
    "cell{1}{1}={}{halign=c},",
    "cell{1}{2}={c=2}{halign=c},",
    "cell{1}{4}={c=2}{halign=c},",
    "cell{2-16}{1}={}{halign=l},",
    "cell{2-16}{2}={}{halign=c},",
    "cell{2-16}{4}={}{halign=c},",
    "}                     %% tabularray inner close",
    "& OLS &  & IV &  \\\\",
    "\\midrule\\textit{Panel A: IV} & (1) & (2) & (3) & (4) \\\\",
    "Dep. Var: $\\Delta$ Inc. Density Gradient & & & & \\\\",
    "& & & & \\\\",
    paste0("$\\Delta \\log P_{c}$ (standardized)& ", pg_o1$coef, " & ", pg_o2$coef, " & ", pg_i3$coef, " & ", pg_i4$coef, " \\\\"),
    paste0(" & ", pg_o1$se, " & ", pg_o2$se, " & ", pg_i3$se, " & ", pg_i4$se, " \\\\"),
    paste0("$\\Delta$ Age-density gradient &  & ", ag_o2$coef, " &  & ", ag_i4$coef, " \\\\"),
    paste0("&  & ", ag_o2$se, " &  & ", ag_i4$se, " \\\\"),
    paste0("$\\Delta$ Var(log wages) &  & ", vw_o2$coef, " &  & ", vw_i4$coef, " \\\\"),
    paste0("&  & ", vw_o2$se, " &  & ", vw_i4$se, " \\\\"),
    paste0("N & ", nobs_val, " & ", nobs_val, " & ", nobs_val, " & ", nobs_val, " \\\\"),
    paste0("$R^{2}$ & ", r2_1, " & ", r2_2, " & - & - \\\\"),
    "\\midrule\\textit{Panel B: First Stage} &  &  &  &  \\\\",
    "Dep. Var: $\\Delta \\log P_{c}$ (standardized) & & & & \\\\",
    "& & & & \\\\",
    paste0("\\quad Shift-share age shock &  &  & ", bt_3$coef, " & ", bt_4$coef, " \\\\"),
    paste0("&  &  & ", bt_3$se, " & ", bt_4$se, " \\\\"),
    paste0("\\quad $\\Delta$ Age-density gradient &  &  &  & ", fa_4$coef, " \\\\"),
    paste0("&  &  &  & ", fa_4$se, " \\\\"),
    paste0("\\quad $\\Delta$ Var(log wages) &  &  &  & ", fvw_4$coef, " \\\\"),
    paste0("&  &  &  & ", fvw_4$se, " \\\\"),
    paste0("\\midrule Kleibergen-Paap First Stage F-statistic &  &  & ", kpf3, " & ", kpf4, " \\\\"),
    "\\end{talltblr}",
    ""
  )

  writeLines(tex_lines, "DataV2/US_Data/Output/Facts_Causal_Regression_Table.tex")
  cat("Table saved to DataV2/US_Data/Output/Facts_Causal_Regression_Table.tex\n")


  ##################################################################################################################################
  # ROBUSTNESS: Income density gradient without conditioning on CBD distance rankings
  #
  # The baseline gradient (Income_dens_gradient) is the slope on rank_density_CBSA from a within-city
  # regression that includes rank_inv_D2CBD as a control. Here we re-estimate the same gradient
  # omitting rank_inv_D2CBD entirely, so the slope captures unconditional sorting on density.
  # We then run the identical OLS/IV pipeline on this alternative outcome.
  ##################################################################################################################################

  US_CBSA_2010_c["Income_dens_gradient_noD2CBD"]      <- rep(NA, nrow(US_CBSA_2010_c))
  US_CBSA_2010_c["Income_dens_gradient_hist_noD2CBD"] <- rep(NA, nrow(US_CBSA_2010_c))

  for (CBSA in sort(unique(US_BLOCK$CBSA_NAME))) {
    if (any(!is.na(US_BLOCK[US_BLOCK$CBSA_NAME == CBSA,]$demeaned_stringency)) &
        any(!is.na(US_BLOCK[US_BLOCK$CBSA_NAME == CBSA,]$demeaned_stringency_hist))) {

      US_CBSA_2010_c$Income_dens_gradient_noD2CBD[US_CBSA_2010_c$CBSA_NAME == CBSA] <-
        lm(demeaned_log_Income ~ rank_density_CBSA, data = US_BLOCK[US_BLOCK$CBSA_NAME == CBSA,])$coefficients["rank_density_CBSA"]

      US_CBSA_2010_c$Income_dens_gradient_hist_noD2CBD[US_CBSA_2010_c$CBSA_NAME == CBSA] <-
        lm(demeaned_log_Income_hist ~ rank_density_CBSA_hist, data = US_BLOCK[US_BLOCK$CBSA_NAME == CBSA,])$coefficients["rank_density_CBSA_hist"]
    }
  }

  US_CBSA_2010_c$delta_income_dens_gradient_noD2CBD <-
    US_CBSA_2010_c$Income_dens_gradient_noD2CBD - US_CBSA_2010_c$Income_dens_gradient_hist_noD2CBD

  # Merge into IV sample
  US_CBSA_IV <- US_CBSA_IV %>%
    left_join(
      US_CBSA_2010_c %>%
        mutate(CBSA = as.character(CBSA)) %>%
        select(CBSA, delta_income_dens_gradient_noD2CBD),
      by = "CBSA"
    )

  US_CBSA_IV_rob <- US_CBSA_IV %>%
    filter(!is.na(delta_income_dens_gradient_noD2CBD))

  cat("Robustness IV sample size:", nrow(US_CBSA_IV_rob), "CBSAs\n")

  # OLS
  ols_base_rob     <- feols(delta_income_dens_gradient_noD2CBD ~ z_log_price_growth,
                            data = US_CBSA_IV_rob, weights = ~City_housing_pop, vcov = "hetero")
  ols_controls_rob <- feols(delta_income_dens_gradient_noD2CBD ~ z_log_price_growth +
                              delta_age_dens_gradient + delta_Var_LogWage_Pooled +
                              City_housing_pop + CBSA_med_house_value,
                            data = US_CBSA_IV_rob, weights = ~City_housing_pop, vcov = "hetero")

  # IV
  iv_base_rob     <- feols(delta_income_dens_gradient_noD2CBD ~ 1 |
                             z_log_price_growth ~ z_Bartik_age,
                           data = US_CBSA_IV_rob, weights = ~City_housing_pop, vcov = "hetero")
  iv_controls_rob <- feols(delta_income_dens_gradient_noD2CBD ~
                             delta_age_dens_gradient + delta_Var_LogWage_Pooled +
                             City_housing_pop + CBSA_med_house_value |
                             z_log_price_growth ~ z_Bartik_age,
                           data = US_CBSA_IV_rob, weights = ~City_housing_pop, vcov = "hetero")

  cat("\n--- ROBUSTNESS IV (no controls, no CBD conditioning) ---\n"); print(summary(iv_base_rob))
  cat("\n--- ROBUSTNESS IV (with controls, no CBD conditioning) ---\n"); print(summary(iv_controls_rob))

  kpf_base_rob     <- fitstat(iv_base_rob,     "kpr")[[1]]$stat
  kpf_controls_rob <- fitstat(iv_controls_rob, "kpr")[[1]]$stat
  cat("\nKP-F robustness (no controls):", round(kpf_base_rob, 2), "\n")
  cat("KP-F robustness (with controls):", round(kpf_controls_rob, 2), "\n")

  # --- Build robustness LaTeX table ---
  ct_ols_base_rob <- coeftable(ols_base_rob)
  ct_ols_ctrl_rob <- coeftable(ols_controls_rob)
  ct_iv_base_rob  <- coeftable(iv_base_rob)
  ct_iv_ctrl_rob  <- coeftable(iv_controls_rob)

  pg_o1r <- fmt_coefse(ct_ols_base_rob, "z_log_price_growth")
  pg_o2r <- fmt_coefse(ct_ols_ctrl_rob, "z_log_price_growth")
  pg_i3r <- fmt_coefse(ct_iv_base_rob,  "fit_z_log_price_growth")
  pg_i4r <- fmt_coefse(ct_iv_ctrl_rob,  "fit_z_log_price_growth")

  ag_o2r <- fmt_coefse(ct_ols_ctrl_rob, "delta_age_dens_gradient")
  ag_i4r <- fmt_coefse(ct_iv_ctrl_rob,  "delta_age_dens_gradient")

  vw_o2r <- fmt_coefse(ct_ols_ctrl_rob, "delta_Var_LogWage_Pooled")
  vw_i4r <- fmt_coefse(ct_iv_ctrl_rob,  "delta_Var_LogWage_Pooled")

  nobs_rob <- nobs(ols_base_rob)
  r2_1r <- formatC(as.numeric(r2(ols_base_rob)["r2"]),     format = "f", digits = 3)
  r2_2r <- formatC(as.numeric(r2(ols_controls_rob)["r2"]), format = "f", digits = 3)

  fs_ct_base_rob <- coeftable(iv_base_rob$iv_first_stage[[1]])
  fs_ct_ctrl_rob <- coeftable(iv_controls_rob$iv_first_stage[[1]])

  bt_3r  <- fmt_coefse(fs_ct_base_rob, "z_Bartik_age")
  bt_4r  <- fmt_coefse(fs_ct_ctrl_rob, "z_Bartik_age")
  fa_4r  <- fmt_coefse(fs_ct_ctrl_rob, "delta_age_dens_gradient")
  fvw_4r <- fmt_coefse(fs_ct_ctrl_rob, "delta_Var_LogWage_Pooled")

  kpf3r <- round(kpf_base_rob,     2)
  kpf4r <- round(kpf_controls_rob, 2)

  tex_lines_rob <- c(
    "\\begin{talltblr}[         %% tabularray outer open",
    "note{}={\\scriptsize * p $<$ 0.1, ** p $<$ 0.05, *** p $<$ 0.01}]                     %% tabularray outer close",
    "{                     %% tabularray inner open",
    "colspec={Q[]Q[]Q[]Q[]Q[]},",
    "hline{2}={5}{solid, black, 0.05em},",
    "hline{2}={2,4}{solid, black, 0.05em, l=-0.5},",
    "hline{2}={3}{solid, black, 0.05em, r=-0.5},",
    "hline{1}={1-5}{solid, black, 0.1em},",
    "column{3,5}={}{halign=c},",
    "cell{1}{1}={}{halign=c},",
    "cell{1}{2}={c=2}{halign=c},",
    "cell{1}{4}={c=2}{halign=c},",
    "cell{2-16}{1}={}{halign=l},",
    "cell{2-16}{2}={}{halign=c},",
    "cell{2-16}{4}={}{halign=c},",
    "}                     %% tabularray inner close",
    "& OLS &  & IV &  \\\\",
    "\\midrule\\textit{Panel A: IV} & (1) & (2) & (3) & (4) \\\\",
    "Dep. Var: $\\Delta$ Inc. Density Gradient (no CBD conditioning) & & & & \\\\",
    "& & & & \\\\",
    paste0("$\\Delta \\log P_{c}$ (standardized)& ", pg_o1r$coef, " & ", pg_o2r$coef, " & ", pg_i3r$coef, " & ", pg_i4r$coef, " \\\\"),
    paste0(" & ", pg_o1r$se, " & ", pg_o2r$se, " & ", pg_i3r$se, " & ", pg_i4r$se, " \\\\"),
    paste0("$\\Delta$ Age-density gradient &  & ", ag_o2r$coef, " &  & ", ag_i4r$coef, " \\\\"),
    paste0("&  & ", ag_o2r$se, " &  & ", ag_i4r$se, " \\\\"),
    paste0("$\\Delta$ Var(log wages) &  & ", vw_o2r$coef, " &  & ", vw_i4r$coef, " \\\\"),
    paste0("&  & ", vw_o2r$se, " &  & ", vw_i4r$se, " \\\\"),
    paste0("N & ", nobs_rob, " & ", nobs_rob, " & ", nobs_rob, " & ", nobs_rob, " \\\\"),
    paste0("$R^{2}$ & ", r2_1r, " & ", r2_2r, " & - & - \\\\"),
    "\\midrule\\textit{Panel B: First Stage} &  &  &  &  \\\\",
    "Dep. Var: $\\Delta \\log P_{c}$ (standardized) & & & & \\\\",
    "& & & & \\\\",
    paste0("\\quad Shift-share age shock &  &  & ", bt_3r$coef, " & ", bt_4r$coef, " \\\\"),
    paste0("&  &  & ", bt_3r$se, " & ", bt_4r$se, " \\\\"),
    paste0("\\quad $\\Delta$ Age-density gradient &  &  &  & ", fa_4r$coef, " \\\\"),
    paste0("&  &  &  & ", fa_4r$se, " \\\\"),
    paste0("\\quad $\\Delta$ Var(log wages) &  &  &  & ", fvw_4r$coef, " \\\\"),
    paste0("&  &  &  & ", fvw_4r$se, " \\\\"),
    paste0("\\midrule Kleibergen-Paap First Stage F-statistic &  &  & ", kpf3r, " & ", kpf4r, " \\\\"),
    "\\end{talltblr}",
    ""
  )

  writeLines(tex_lines_rob, "DataV2/US_Data/Output/Facts_Causal_Regression_Table_noD2CBD.tex")
  cat("Robustness table saved to DataV2/US_Data/Output/Facts_Causal_Regression_Table_noD2CBD.tex\n")



#End file here.
rm(list = ls())
