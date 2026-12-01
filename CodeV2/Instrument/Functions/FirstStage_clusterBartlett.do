cap log close
log using "DataV2/US_Data/Instrument/FirstStage_BartlettCluster_log.txt", text replace

*This file runs first stage regressions using the Bartlett kernel for all controls. 


local replace replace


*_______CONTROL SET 1:________
	acreg log_Average_Income instrument_Avg_Slope_spec_`Pref_spec' Average_Slope_control Avg_Slope  `control_set_1', spatial latitude(Lat) longitude(Lon) dist($dist_cutoff) pfe1(eCBSA_NAME) bartlett correctr2 
local KP = round(`e(widstat)', 0.1)
local KP = string(`KP', "%4.1f")
	outreg2 using "DataV2/US_Data/Instrument/FirstStageBartlettCluster", `replace' tex(pretty) label nocon dec(4) nor2 ///
addtext(Specification, FirstStage, Donut, `instrumentString', Base Controls, No, Amen/Topo Controls, No, Density Control, No) drop(`control_set_1')

local replace

*_______CONTROL SET 2:________
	acreg log_Average_Income instrument_Avg_Slope_spec_`Pref_spec' Average_Slope_control Avg_Slope  `control_set_2', spatial latitude(Lat) longitude(Lon) dist($dist_cutoff) pfe1(eCBSA_NAME) bartlett correctr2  
local KP = round(`e(widstat)', 0.1)
local KP = string(`KP', "%4.1f")
	outreg2 using "DataV2/US_Data/Instrument/FirstStageBartlettCluster", `replace' tex(pretty) label nocon dec(4) nor2 ///
addtext(Specification, FirstStage, Donut, `instrumentString', Base Controls, Yes, Amen/Topo Controls, No, Density Control, No) drop(`control_set_2')

local replace

*_______CONTROL SET 3:________
	acreg log_Average_Income instrument_Avg_Slope_spec_`Pref_spec' Average_Slope_control Avg_Slope  `control_set_3', spatial latitude(Lat) longitude(Lon) dist($dist_cutoff) pfe1(eCBSA_NAME) bartlett correctr2  
local KP = round(`e(widstat)', 0.1)
local KP = string(`KP', "%4.1f")
	outreg2 using "DataV2/US_Data/Instrument/FirstStageBartlettCluster", `replace' tex(pretty) label nocon dec(4) nor2 ///
addtext(Specification, FirstStage, Donut, `instrumentString', Base Controls, Yes, Amen/Topo Controls, Yes, Density Control, No) drop(`control_set_3')

local replace 

*_______CONTROL SET 4:________
	acreg log_Average_Income instrument_Avg_Slope_spec_`Pref_spec' Average_Slope_control Avg_Slope  `control_set_4', spatial latitude(Lat) longitude(Lon) dist($dist_cutoff) pfe1(eCBSA_NAME) bartlett correctr2  
local KP = round(`e(widstat)', 0.1)
local KP = string(`KP', "%4.1f")
	outreg2 using "DataV2/US_Data/Instrument/FirstStageBartlettCluster", `replace' tex(pretty) label nocon dec(4) nor2 ///
addtext(Specification, FirstStage, Donut, `instrumentString', Base Controls, Yes, Amen/Topo Controls, Yes, Density Control, Yes) drop(`control_set_4')



*************************************************************************************************
* FIRST STAGE ROBUSTNESS (using MSA clustering for speed)
*************************************************************************************************
local replace replace

*Slope donut_FS_robust variable for table
gen Slope_Donut_FS_robust = .
cap la var Slope_Donut_FS_robust "Slope Donut"


*1) different donuts at baseline specification
forvalues i = 1/6 { 
    
	 
	if `i' == 1 {
		local donutString "1-2km"
	}
	if `i' == 2 {
		local donutString "2-4km"
	}
	if `i' == 3 {
		local donutString "5-10km"
	}
	if `i' == 4 {
		local donutString "10-16km"
	}
	if `i' == 5 {
		local donutString "16-25km"
	}
	if `i' == 6 {
		local donutString "25-35km"
	}

	*BASELINE SPECIFICATION
	
	*__________Replacing slopes for this donut, both control and instrument________________
	replace Average_Slope_control = control_Avg_Slope_spec_`i'
	replace Slope_Donut_FS_robust = instrument_Avg_Slope_spec_`i'
	*_______________________________________________________________________________________
	
	
	*************************
	*   FIRST STAGE
	*************************
	ivreghdfe log_Average_Income Slope_Donut_FS_robust Average_Slope_control Avg_Slope  `baseline_controls', absorb(i.eCBSA_NAME) cluster(eCBSA_NAME) partial(`baseline_controls') sfirst

	outreg2 using "DataV2/US_Data/Instrument/FirstStageMSAClusterRobust", `replace' tex(pretty) label nocon dec(4) nor2 ///
addtext(Specification, IV, Donut, `donutString', Base Controls, `baseControls_indicator', Amen/Topo Controls, `AmenTopo_Controls_indicator', Density Control, `DensityControl_indicator', Cluster, MSA) 
	
	**************************************
	*    FIRST STAGE ON HEDONIC PRICES
	**************************************
	ivreghdfe hedonicPrice Slope_Donut_FS_robust Average_Slope_control Avg_Slope  `baseline_controls', absorb(i.eCBSA_NAME) cluster(eCBSA_NAME) partial(`baseline_controls') sfirst
	
	outreg2 using "DataV2/US_Data/Instrument/Price_FirstStageMSAClusterRobust", `replace' tex(pretty) label nocon dec(4) nor2 ///
addtext(Specification, IV, Donut, `donutString', Base Controls, `baseControls_indicator', Amen/Topo Controls, `AmenTopo_Controls_indicator', Density Control, `DensityControl_indicator', Cluster, MSA) 


	if `i' != 6 {
		local replace
	}

}

*GOING BACK TO BASELINE VARIABLE
replace Average_Slope_control = control_Avg_Slope_spec_`Pref_spec'
cap drop Slope_Donut_FS_robust

*ENDING FILE
log close
