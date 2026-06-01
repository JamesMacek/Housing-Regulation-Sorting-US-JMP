#PACKAGES
library(haven) #Reading stata.dta files 
library(dplyr)
library(readr)
library(collapse)
library(ggplot2)

#Raster library
library(raster)
library(sf)
library(terra)         #for extract
library(exactextractr) #raster extract file

#Parrallel computing
library(doParallel) #Parallelize for loops

#Date created: September 27th 2022
#Constructs slope rasters for merge and construction with both instruments

##############
# Parameters:
slope_cutoff_pct <- 15 #i.e. 15% 
slope_cutoff_deg <-atan(slope_cutoff_pct / 100) * (180 / pi) #slopes to degrees for raster, EDNA reports slopes in degrees

#set to any number except 1 to run full program, set to 1 to test calculation on 100 randomly chosen block groups
test <- 0 

##############

#Import any adf file from the slope folder. 40GB is the total size of the raster. Both slope and elevation files 
slopes <-    raster("DataV2/US_Data/Instrument/ElevationMaps/us_slope/slope/w001001.adf")       
elevation <- raster("DataV2/US_Data/Instrument/ElevationMaps/us_orig_dem/orig_dem/w001001.adf") #to calculate view Score 

#Import shapefile for census tracts (we do one by one)
#Importing CBSA data
US_CBSA <- st_read("DataV2/US_Data/Shapefiles/cb_2013_us_cbsa_500k.shp") #2013 definitions from the US census bureau, better to use
US_CBSA <- US_CBSA[US_CBSA$LSAD == "M1",]
US_CBSA <- US_CBSA %>% rename(CBSA = CBSAFP)

US_BLOCK <- st_read("DataV2/US_Data/Shapefiles/US_blck_grp_2020.shp") #From IPUMS NHGIS website, our census BLOCK definitions

#Merging BLOCKs on centriods
US_BLOCK_CENTROID <- st_centroid(US_BLOCK)
US_BLOCK_CENTROID <- st_transform(US_BLOCK_CENTROID, 4269)

US_BLOCK["Temp"] <- as.integer(st_intersects(US_BLOCK_CENTROID, US_CBSA))
US_CBSA <- mutate(US_CBSA, Temp = row_number()) #Temp index used to join MSA names with matched centroids. 

Temp_tojoin <- US_CBSA %>% dplyr::select(Temp, NAME, CBSA) 
Temp_tojoin <- as.data.frame(Temp_tojoin) #converting for left_join
Temp_tojoin <- Temp_tojoin[, !colnames(Temp_tojoin) %in% "geometry"] #deleting geometry data from sf object to join 
US_BLOCK <- left_join(US_BLOCK, Temp_tojoin, by = "Temp")

#renaming
US_BLOCK <- US_BLOCK %>% rename(CBSA_NAME = NAME,
                                State = STATEFP,
                                County = COUNTYFP,
                                Tract = TRACTCE,
                                BlockGroup = BLKGRPCE) %>% dplyr::select(-Temp)

#Dropping BLOCKs not in used CBSA
US_BLOCK <- US_BLOCK[!is.na(US_BLOCK$CBSA),]

#Dropping Non-mainland states: Alaska (2), Hawaii (15), Puerto Rico (72), US Virgin Islands (already NOT IN SAMPLE)
US_BLOCK <- US_BLOCK[!(US_BLOCK$State == "15" | US_BLOCK$State == "72" | US_BLOCK$State == "02"),]
rm(US_BLOCK_CENTROID, Temp_tojoin, US_CBSA)

#Putting US_BLOCK in same projection as slope raster
US_BLOCK <- st_transform(US_BLOCK, st_crs(slopes))



#_______EXTRACTING FEATURES FROM RASTER___________
#Initiating doParallel 
n.cores <- min(detectCores() - 1, 10) #11 threads (cores?) on my main machine.
my.cluster <- makeCluster(n.cores, type = "PSOCK") #needs to allow firewall.

#registering cluster
registerDoParallel(cl = my.cluster)

#checking to see if this is registered
getDoParRegistered() #TRUE.
getDoParWorkers()

#Function to extract raster for each block group individually
Extract <- function(raster, polygonDF, i, #i are rows to be looped over with for parrallel computing,
                    FUN = "mean") {       #FUN passes function to calculate, default mean 
  
  
  output <- exactextractr::exact_extract(raster, polygonDF[i, ], fun  = FUN) #pass FUN into this object
  return(output)
  
}

#Function to extract share of steep slopes; (needs to have values, converage_fractions argument to be interpreted by exactextractR)
frSteepSlopes <- function(values, coverage_fractions) { 
   
                total_area <- sum(coverage_fractions, na.rm = TRUE)
                steep_area <- sum(coverage_fractions[values > slope_cutoff_deg], na.rm = TRUE) #note: slope_cutoff_deg in memory
                if (total_area == 0) return(NA)  # avoid divide-by-zero
                return(steep_area / total_area)
                
}




#Testing function
Extract(raster = slopes, polygonDF = US_BLOCK, i = 1) #getting average slopes

#Testing standard deviation                                 
Extract(raster = elevation, polygonDF = US_BLOCK, i = 1, FUN = "stdev")

#Testing land share > 15 degree slopes (or whatever slope_cutoff_pct is in memory)
Extract(raster = slopes, polygonDF = US_BLOCK, i = 1, FUN = frSteepSlopes) 


#Initiate parrallelized for loop

print(Sys.time())

#Calculate average slopes
US_BLOCK["Avg_Slope"] <- foreach (row = 1:nrow(US_BLOCK), .combine = 'c') %dopar% {
  Extract(raster = slopes, polygonDF = US_BLOCK,
                i = row)
  
}

#June 10th: 
#Include measure that controls for the net views associated with a block group -- 
# i.e. by how much elevation changes within a block group
# signifying how far into the horizon one can view if within that horizon.  

#Calculate mean elevation 
US_BLOCK["Avg_Elev"] <- foreach (row = 1:nrow(US_BLOCK), .combine = 'c') %dopar% {
                        
                          Extract(raster = elevation, polygonDF = US_BLOCK,
                                  i = row)
}

#Views (Standard deviation of elevation)
US_BLOCK["Sd_Elev"] <- foreach (row = 1:nrow(US_BLOCK), .combine = 'c') %dopar% {
  
                             Extract(raster = elevation, polygonDF = US_BLOCK,
                                     i = row, FUN = "stdev")
  
}

# June 18th: Add share of slopes > 15% 
US_BLOCK[paste0("frSteepSlope_", slope_cutoff_pct, "pct")] <- 
  
  foreach (row = 1:nrow(US_BLOCK), .combine = 'c') %dopar% {
    
                   Extract(raster = slopes, polygonDF = US_BLOCK,
                           i = row, FUN = frSteepSlopes)
    
}




print(Sys.time()) #1000 slopes extracted in <15 seconds. #Extrapolating to ~ 45 minutes for entire dataset on one core. 
#Only a handful of observations do not have extracted information from the data. 


#Writing and storing as R object
saveRDS(US_BLOCK, "DataV2/US_Data/Instrument/Slope_Extracted.RDS") #(with polygons included)


rm(list = ls())
stopImplicitCluster()