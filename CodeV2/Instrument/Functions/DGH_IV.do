*Please do run_DGH_IV_estimation.do. This is not a standalone program. 

*Starting logs
cap log close
log using "DataV2/US_Data/Instrument/DGHIV_MSACluster_log.txt", text replace

local replace replace

*_______OLS, NO CONTROLS______
ivreghdfe log_Amenity log_Average_Income Avg_Slope  `control_set_1' if !missing(log_DGH_instrument_AverageIncome), absorb(i.eCBSA_NAME) cluster(Countyid) partial(`control_set_1') sfirst

outreg2 using "DataV2/US_Data/Instrument/DGHIV", `replace' tex(pretty) label nocon dec(4) nor2 ///
addtext(Specification, OLS, Base Controls, No, Amen/Topo Controls, No, Density Control, No, KP-FStat, . , Cluster, MSA) 
local replace


*_______CONTROL SET 1:________
*Main spec
ivreghdfe log_Amenity Avg_Slope  `control_set_1' (log_Average_Income = log_DGH_instrument_AverageIncome), absorb(i.eCBSA_NAME) cluster(Countyid) partial(`control_set_1') sfirst
local KP = round(`e(widstat)', 0.01)
local KP = string(`KP', "%4.1f")
outreg2 using "DataV2/US_Data/Instrument/DGHIV", `replace' tex(pretty) label nocon dec(4) nor2 ///
addtext(Specification, IV, Base Controls, No, Amen/Topo Controls, No, Density Control, No, KP-FStat, `KP', Cluster, MSA) 
local replace

*First stage
local replace replace 
ivreghdfe log_Average_Income log_DGH_instrument_AverageIncome Avg_Elev frSteepSlope_15pc  Avg_Slope Sd_Elev `control_set_1' if missing(log_Amenity) == 0, absorb(i.eCBSA_NAME) cluster(Countyid) partial(`control_set_1') sfirst resid
outreg2 using "DataV2/US_Data/Instrument/DGHFirstStage", `replace' tex(pretty) label nocon dec(4) nor2 ///
addtext(Specification, IV, Base Controls, No, Amen/Topo Controls, No, Density Control, No, KP-FStat, `KP', Cluster, MSA) 

local replace

*_______CONTROL SET 2:________
*Main spec
ivreghdfe log_Amenity Avg_Slope  `control_set_2' (log_Average_Income = log_DGH_instrument_AverageIncome), absorb(i.eCBSA_NAME) cluster(Countyid) partial(`control_set_2') sfirst
local KP = round(`e(widstat)', 0.01)
local KP = string(`KP', "%4.1f")
outreg2 using "DataV2/US_Data/Instrument/DGHIV", `replace' tex(pretty) label nocon dec(4) nor2 ///
addtext(Specification, IV, Base Controls, Yes, Amen/Topo Controls, No, Density Control, No, KP-FStat, `KP', Cluster, MSA) 
local replace

*First stage
ivreghdfe log_Average_Income Avg_Slope  log_DGH_instrument_AverageIncome  `control_set_2' if missing(log_Amenity) == 0, absorb(i.eCBSA_NAME) cluster(Countyid) partial(`control_set_2') sfirst
outreg2 using "DataV2/US_Data/Instrument/DGHFirstStage", `replace' tex(pretty) label nocon dec(4) nor2 ///
addtext(Specification, IV, Base Controls, Yes, Amen/Topo Controls, No, Density Control, No, KP-FStat, `KP', Cluster, MSA) 
local replace

*______CONTROL SET 3:____________
*Coefficient virtually identical as last.
ivreghdfe log_Amenity Avg_Slope   `control_set_3' (log_Average_Income = log_DGH_instrument_AverageIncome), absorb(i.eCBSA_NAME) cluster(Countyid) partial(`control_set_3') sfirst
local KP = round(`e(widstat)', 0.01)
local KP = string(`KP', "%4.1f")
outreg2 using "DataV2/US_Data/Instrument/DGHIV", `replace' tex(pretty) label nocon dec(4) nor2 ///
addtext(Specification, IV, Base Controls, Yes, Amen/Topo Controls, Yes, Density Control, No, KP-FStat, `KP', Cluster, MSA) 
local replace

ivreghdfe log_Average_Income Avg_Slope  log_DGH_instrument_AverageIncome  `control_set_3' if missing(log_Amenity) == 0, absorb(i.eCBSA_NAME) cluster(Countyid) partial(`control_set_3') sfirst
outreg2 using "DataV2/US_Data/Instrument/DGHFirstStage", `replace' tex(pretty) label nocon dec(4) nor2 ///
addtext(Specification, IV, Base Controls, Yes, Amen/Topo Controls, Yes, Density Control, No, KP-FStat, `KP', Cluster, MSA) 
local replace

*______CONTROL SET 4:____________
ivreghdfe log_Amenity Avg_Slope   `control_set_4' (log_Average_Income = log_DGH_instrument_AverageIncome), absorb(i.eCBSA_NAME) cluster(Countyid) partial(`control_set_4') sfirst
local KP = round(`e(widstat)', 0.01)
local KP = string(`KP', "%4.1f")
outreg2 using "DataV2/US_Data/Instrument/DGHIV", `replace' tex(pretty) label nocon dec(4) nor2 ///
addtext(Specification, IV, Base Controls, Yes, Amen/Topo Controls, Yes, Density Control, Yes, KP-FStat, `KP', Cluster, MSA) 
local replace

ivreghdfe log_Average_Income Avg_Slope  log_DGH_instrument_AverageIncome  `control_set_4' if missing(log_Amenity) == 0, absorb(i.eCBSA_NAME) cluster(Countyid) partial(`control_set_4') sfirst
outreg2 using "DataV2/US_Data/Instrument/DGHFirstStage", `replace' tex(pretty) label nocon dec(4) nor2 ///
addtext(Specification, IV, Base Controls, Yes, Amen/Topo Controls, Yes, Density Control, Yes, KP-FStat, `KP', Cluster, MSA) 
local replace
*_________________________________

local replace replace



foreach t in l m h {
	*IV
	ivreghdfe log_Amenity_`t'type Avg_Slope   `baseline_controls' (log_Average_Income = log_DGH_instrument_AverageIncome), absorb(i.eCBSA_NAME) cluster(Countyid) partial(`baseline_controls') sfirst

	outreg2 using "DataV2/US_Data/Instrument/DGHIV_byIncomeType", `replace' tex(pretty) label nocon dec(4) nor2 ///
addtext(Specification, IV, Base Controls, `baseControls_indicator', Amen/Topo Controls, `AmenTopo_Controls_indicator', Density Control, `DensityControl_indicator') 
local replace


}

local replace replace

foreach t in l m h {
		*OLS by income type on same sample
	ivreghdfe log_Amenity_`t'type log_Average_Income Avg_Slope  `baseline_controls' if !missing(log_DGH_instrument_AverageIncome), absorb(i.eCBSA_NAME) cluster(Countyid) partial(`baseline_controls')
	
	
	outreg2 using "DataV2/US_Data/Instrument/DGHOLS_byIncomeType", `replace' tex(pretty) label nocon dec(4) nor2 ///
addtext(Specification, OLS, Base Controls, `baseControls_indicator', Amen/Topo Controls, `AmenTopo_Controls_indicator', Density Control, `DensityControl_indicator') 
local replace
}

local replace replace 


cap log close