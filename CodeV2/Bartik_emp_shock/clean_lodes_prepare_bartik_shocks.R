#This file cleans the data to prepare the construction of Bartik shocks. 
# Automatically downloads LODES datasets

library(dplyr)
library(lehdr) #LODES dataset download + automatic aggregation
library(stringr)
library(sf)
library(collapse)
library(haven)

stateVector <- c("AL", "AZ", "AR", "CA", "CO",
                 "CT", "DE", "FL", "GA", "ID", "IL",
                 "IN", "IA", "KS", "KY", "LA", "ME", "MD", 
                 "MI", "MN", "MO", "MT", "NE", "NV", "NH",
                 "NJ", "NM", "NY", "NC", "ND", "OH", "OK", "OR",
                 "PA", "RI", "SC", "SD", "TN", "TX", "UT", 
                 "VT", "VA", "WA", "WV", "WI", "WY")

#NOTE: LODES DOES NOT COVER MA/MS for all sample periods, SO WE CANNOT INCLUDE BOSTON/JACKSON. Also cannot include DC (washington metro will exclude dc)

#Getting our wac characteristic data (all at 2010 census block geography)
LODES <- list()

#Years to get these emp shocks
yearList <- c(2010, 2020) #9-year bartik shocks (only 10 year decadal period period we got for firm size variables)
                          #Can also do pre-covid -- i.e. 2009-2019, does not matter; but slightly weaker instruments 


#DOWNLOAD LODES
for (year_loop in yearList) { #use pre-covid years. Can also do lagged employment shares
  
  
LODES[[paste0(year_loop)]] <- grab_lodes(state = stateVector,
                                         year = year_loop,
                                         version = "LODES8", #use LODES8 definitions, more populated 
                                         lodes_type = c("wac"),
                                         agg_geo = "county",
                                         download_dir = "data/US_Data/LODES/raw",
                                         job_type = "JT02", #take all private jobs only; seems more correlated
                                         use_cache = TRUE)
}


#Matching counties to 2013 MSA shapefile...
  county_shp <- st_read("data/shapefiles/US_blck_grp_2012.shp") %>% select(STATEFP, COUNTYFP) %>% 
                                                                    group_by(STATEFP, COUNTYFP) %>% summarise() %>% 
                                                                    st_as_sf() %>% st_centroid() #collapses to county level centriods
  
  metro_shp <- st_read("data/shapefiles/cb_2013_us_cbsa_500k.shp") %>% filter(LSAD == "M1") %>% select(CBSAFP, NAME) %>% 
               st_transform(st_crs(county_shp)) %>% rename(CBSA_NAME = NAME, CBSA = CBSAFP)
  
  #Crosswalk
  county_to_metro <- st_join(metro_shp, county_shp)
  rm(metro_shp, county_shp)

  county_to_metro["w_county"] <- paste0(county_to_metro$STATEFP, county_to_metro$COUNTYFP) #joint state/county code
  
  #Matching and appending to one df
  LODES_f_df <- data.frame()
  for (year_loop in yearList) {
    
    county_to_metro_joined <- left_join(county_to_metro, LODES[[paste0(year_loop)]], by = c("w_county")) %>% st_drop_geometry()
    LODES_f_df <- bind_rows(LODES_f_df, county_to_metro_joined)
    
  }
  
  
  #Renaming + Summing all variables to CBSA level with collapse
  
  LODES_f_df <- LODES_f_df %>% mutate(         #INDUSTRY (aggregate to natural resources, manufacturing and services)
                                               work_emp_naics_resource = CNS01 + CNS02 + CNS03,
                                               work_emp_naics_manuf = CNS05,
                                               work_emp_naics_services = CNS06 + CNS07 + CNS08 + CNS09 + CNS10 + CNS11 + 
                                                                         CNS12 + CNS13 + CNS14 + CNS15 + CNS16 + CNS17 + CNS18 +
                                                                         CNS19,
                                               
                                               
                                               #Age distribution bartik
                                               work_emp_age_29 = CA01,
                                               work_emp_age_54 = CA02,
                                               work_emp_age_55_plus = CA03
                                               
                                               
                                               ) %>% select(CBSA, CBSA_NAME, year, starts_with("work"))
  
  LODES_f_df <- collap(LODES_f_df, ~ CBSA + CBSA_NAME + year, FUN = fsum) %>% filter(!is.na(work_emp_naics_resource)) #371 MSAs for which we have data
  
  
  #Desired bartiks to check
  desiredStyles <- c("naics", "age")

  ################################################################################################################################
  #  Creating bartik employment shocks; 
  #  preliminary calc 2009 industry shares, calculate national growth rates leaving out individual city; exclude construction sector
  ################################################################################################################################
  
  #1. drop naics 53, naics 23 as they pertain to housing market sector? (Doesn't do much)
  LODES_f_df <- LODES_f_df %>% arrange(CBSA, year) #arranging data frame
  
  
  
  #do age bartik
  for (BartikStyle in desiredStyles) { #naics, edu and fsize
    
    #Codebooks
    
    if (BartikStyle == "naics") {
      
      codebook = c("resource", "manuf", "services") #exclude public administration when doing industry to be consistent with firm size demand for private jobs
    }
    
    if (BartikStyle == "edu") {
      
      codebook = c("lhs", "hs", "sc", "college")
      
    }
    
    
    if (BartikStyle == "race") {
      
      codebook = c("white", "black", "native", "asian", "h", "double")
      
    }
    
    if (BartikStyle == "cost") {
      
      codebook = c("1250", "3333", "3333_plus")
      
    }
    
    if (BartikStyle == "age") {
      
      codebook = c("29", "54", "55_plus")
      
    } 
    
    
    
    #2. Calculate national employment growth for each sector leaving out individual city's contribution 
    
    for (industry in codebook) {
  
     LODES_f_df <- LODES_f_df %>% group_by(year) %>% mutate(!!sym(paste0("national_emp_leaveout_", BartikStyle, "_", industry)) := 
                                                              sum(!!sym(paste0("work_emp_", BartikStyle, "_", industry))) - !!sym(paste0("work_emp_", BartikStyle, "_", industry)))
                                                          
     LODES_f_df <- LODES_f_df %>% group_by(CBSA) %>% mutate(!!sym(paste0("nat_emp_gr_LO_", BartikStyle, "_", industry)) := 
                                                            !!sym(paste0("national_emp_leaveout_", BartikStyle, "_", industry))/lag(!!sym(paste0("national_emp_leaveout_", BartikStyle, "_", industry))) - 1) 
    
    }
  
  #3. Construct (lagged) industry employment shares for 2019
  
  #Create total employment (only need to do this once)
      
      LODES_f_df[paste0("total_employment_", BartikStyle)] <- rep(0, nrow(LODES_f_df))
        
      for (industry in codebook) {
    
        LODES_f_df[[paste0("total_employment_", BartikStyle)]] <- LODES_f_df[[paste0("total_employment_", BartikStyle)]] + 
                                                                  LODES_f_df[[paste0("work_emp_", BartikStyle, "_", industry)]]
    
      }
      
  
  
  #Create employment shares
  for (industry in codebook) {
    
    LODES_f_df[[paste0("emp_share_", BartikStyle, "_", industry)]] <- LODES_f_df[[paste0("work_emp_", BartikStyle, "_", industry)]]/LODES_f_df[[paste0("total_employment_", BartikStyle)]]
    
    #Lagged employment shares
    LODES_f_df <- LODES_f_df %>% group_by(CBSA) %>% mutate(!!sym(paste0("lag_emp_share_", BartikStyle, "_", industry)) := lag(!!sym(paste0("emp_share_", BartikStyle, "_", industry))) )
    
  }
  
  

  #4. Construct Bartik employment growth shocks
  
  LODES_f_df[paste0("Bartik_emp_growth_", BartikStyle)] <- rep(0, nrow(LODES_f_df))
  
  for (industry in codebook) {
    
    LODES_f_df[[paste0("Bartik_emp_growth_", BartikStyle)]] <- LODES_f_df[[paste0("Bartik_emp_growth_", BartikStyle)]] + 
                                                              (1 + LODES_f_df[[paste0("nat_emp_gr_LO_", BartikStyle, "_", industry)]])*LODES_f_df[[paste0("lag_emp_share_", BartikStyle, "_", industry)]] 
    
    
  }
  
  #Subtracting 1
  LODES_f_df[[paste0("Bartik_emp_growth_", BartikStyle)]] <- LODES_f_df[[paste0("Bartik_emp_growth_", BartikStyle)]] - 1
  
  
  
  } #end loop over styles
  
  
  #5. Construct city level actual employment growth estimated from each class
  
  for (BartikStyle in desiredStyles) { #naics, edu and fsize
    LODES_f_df <- LODES_f_df %>% group_by(CBSA) %>% mutate( !!sym(paste0("Actual_emp_growth_", BartikStyle)) := 
                                                            !!sym(paste0("total_employment_", BartikStyle))/lag(!!sym(paste0("total_employment_", BartikStyle))) - 1)
  }
  
  #Cleaning up data frame and saving
  LODES_f_df <- LODES_f_df %>% select(CBSA, CBSA_NAME, year, starts_with("Actual_emp_growth"), 
                                                             starts_with("Bartik"),
                                                             starts_with("nat_emp_gr_leaveout_"),
                                                             starts_with("lag_emp_share_"))
  
  
  
  #Saving as CSV
  write_dta(LODES_f_df, "DataV2/US_Data/LODES/Bartik_shocks.dta")
  
  rm(list = ls())
  

