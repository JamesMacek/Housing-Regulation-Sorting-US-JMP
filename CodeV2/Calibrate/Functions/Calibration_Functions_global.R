
#Getting prices for regulated and unregulated structures + consumption values to clear markets.
#The following function has three arguments:
#______________________________________________________________________________________________
#1 ) Row of master data to calibrate
#2 ) Demand parameters for StoneGeary specification, which nests identical Cobb-Douglas preferences
#3 ) List of skill objects and names, which determine whether we are calibrating bySkill or not.
#______________________________________________________________________________________________

#First, function that calibrates excess demand given prices in unregulated zone.
#Populations is passed in directly (pre-processed externally) so that this function is
#smooth and continuous within any fixed deletion state -- enabling uniroot to work correctly.
  ExcessDemand <- function(price_unreg, Master_data,
                           demandParameters, bySkillVector,
                           bySkillNames,
                           Populations,
                           
                           
                           
                           #Thest parameters are only used for calibrating wN_elast == treatment effect gleamed from
                           #construction a treatment similar to a border discontinuity design.
                           calibrate_wN_elast = FALSE,
                           price_reg = NA,
                           price_reg2 = NA,
                           price_unreg2 = NA, 
                           elast = NA,
                           lambda = NA,
                           UnitDensRestriction = NA,
                           TreatmentFactor     = NA) #Split neighborhoods, how much to change UnitDensRestriction?
     {
    
    if (calibrate_wN_elast != TRUE & calibrate_wN_elast != FALSE) {
      stop("calibrate_wN_elast must be either true or false")
    }

    #_______________________________SET PARAMETERS_____________________________
    #Create pricing data frame
    if (calibrate_wN_elast == FALSE | is.na(price_reg)) {
      price <- matrix(c(Master_data$hedonicPrice, price_unreg), nrow = 7, ncol = 2, byrow = TRUE)
      colnum = 2 #Number of neighborhoods chosen 
    }
    
    if (calibrate_wN_elast == TRUE & !is.na(price_reg)) {
      price <- matrix(c(price_reg, price_unreg, price_reg2, price_unreg2), nrow = 7, ncol = 4, byrow = TRUE)
      colnum = 4 #Number of neighborhoods chosen 
    }
    
    #Creating measure of R_{i}
    if (calibrate_wN_elast == FALSE | is.na(price_reg)) {
      housing_stringency <- matrix(c(Master_data$IncomeStringency_model_rents, 0), nrow = 7, ncol = 2, byrow = TRUE)
    }
    
    if (calibrate_wN_elast == TRUE & !is.na(price_reg)) {
      housing_stringency <- matrix(c(lambda*(price_reg^(1 + elast))*UnitDensRestriction, 0, 
                                     lambda*(price_reg2^(1 + elast))*UnitDensRestriction*TreatmentFactor, 0),
                                   nrow = 7, ncol = 4, byrow = TRUE) #formula for R_{i} in regulated zone, for either sides of border neighborhood
    }
    
    #Baseline regulated housing unit shares
    regulated_unit_shares <- matrix(c(Master_data$regulated_housingUnit_share,
                                      1 - Master_data$regulated_housingUnit_share), nrow = 7, ncol = colnum,
                                    byrow = TRUE)
    if (calibrate_wN_elast == TRUE & !is.na(price_reg)) {
      regulated_unit_shares <- regulated_unit_shares/2 #If calibrating to border discontinuity, split into 2 equal sized sub-groups
    }
    
    
    #Ability_vector.
    abilityVector <- matrix(as.numeric(select(ungroup(Master_data), starts_with("ability_grp"))[1, ]), nrow = 7, ncol = colnum)


    #_______________________________START SOLUTION HERE__________________________________________
    spendShares    <- list()
    stringencyCode <- list()

    for (skill in bySkillVector) {
      stringencyCode[[skill]] <- matrix(NA, 7, colnum)
    }

    for (skill in bySkillVector) {

      spendShares[[skill]] <- pmax(
                                   (1 - demandParameters[1])*pmin( (price*demandParameters[2])/(Master_data[[paste0(skill, "Wage")]]*abilityVector) , 1) + demandParameters[1],
                                   pmin( housing_stringency/(Master_data[[paste0(skill, "Wage")]]*abilityVector) , 1)
                                   ) #Create 7x2 matrix of spending shares absent regulation

      stringencyCode[[skill]][spendShares[[skill]] == 1] <- 3
      
      #if constrained by regulation, set code to 2
      stringencyCode[[skill]][ (spendShares[[skill]] < 1) &
                               ( (housing_stringency/(Master_data[[paste0(skill, "Wage")]]*abilityVector)) >
                               (1 - demandParameters[1])*(price*demandParameters[2])/(Master_data[[paste0(skill, "Wage")]]*abilityVector) + demandParameters[1]) ] <- 2
      #if unconstrained, set code to 1: 
      stringencyCode[[skill]][ (spendShares[[skill]] < 1) &
                                 ( (housing_stringency/(Master_data[[paste0(skill, "Wage")]]*abilityVector)) <=
                                     (1 - demandParameters[1])*(price*demandParameters[2])/(Master_data[[paste0(skill, "Wage")]]*abilityVector) + demandParameters[1]) ] <- 1

    }

    betaFactor <- ((1-demandParameters[1])^(1-demandParameters[1]))*((demandParameters[1])^(demandParameters[1]))

    consValue <- list()
    
    #Solving for consumption index at current prices...
    for (skill in bySkillVector) {

      consValue[[skill]] <-   ((Master_data[[paste0(skill, "Wage")]]*abilityVector - demandParameters[2]*price)/(price^demandParameters[1]))*
                                      #distortion factor       
                                ( ifelse(stringencyCode[[skill]] == 3, 0, 0) +
                                    ifelse(stringencyCode[[skill]] == 2, (((Master_data[[paste0(skill, "Wage")]]*abilityVector - housing_stringency)/(Master_data[[paste0(skill, "Wage")]]*abilityVector - demandParameters[2]*price))^(1-demandParameters[1]))*
                                                                         (((housing_stringency - price*demandParameters[2])/(Master_data[[paste0(skill, "Wage")]]*abilityVector - demandParameters[2]*price))^(demandParameters[1]))/betaFactor, 0) +
                                    ifelse(stringencyCode[[skill]] == 1, 1, 0) )

    }

    #Adjusting consValue by exp(V / ability) to keep computation of large numbers tractable.
    #Has no impact on counterfactual outcomes if wN_elast is large enough (Gumbel shocks).
    consValue_adjusted <- list()
    for (skill in bySkillVector) {
      consValue_adjusted[[skill]] <- exp(consValue[[skill]] / abilityVector)
    }
    
    #Population allocations given consumption values calculated....
    Population_allocations <- list()

    for (skill in bySkillVector) {
      row_denom <- matrix(pmax(rowSums(consValue_adjusted[[skill]]^(wN_elast) * regulated_unit_shares), 1e-300), nrow = 7, ncol = colnum)
      Population_allocations[[skill]] <- ((consValue_adjusted[[skill]]^(wN_elast) * regulated_unit_shares) / row_denom) *
                                             Populations[[skill]]
    }
    
    #Creating aggregate consumption index
    consIndex <- list()

    for (skill in bySkillVector) {
      consIndex[[skill]] <- log(rowSums(consValue_adjusted[[skill]]^(wN_elast) * regulated_unit_shares)^(1/wN_elast))
    }
    
    #Housing demand expenditure in each zone at current prices (this can be used to solve for land in each neighborhood)
    housing_demand_exp <- rep(0, colnum)

    for (skill in bySkillVector) {
      housing_demand_exp <- housing_demand_exp +
                            colSums(spendShares[[skill]]*Master_data[[paste0(skill, "Wage")]]*abilityVector*Population_allocations[[skill]])
    }

    pop_Reg   <- 0
    pop_Total <- 0

    for (skill in bySkillVector) {
      pop_Reg   <- pop_Reg   + sum(Population_allocations[[skill]][, 1])
      pop_Total <- pop_Total + sum(Population_allocations[[skill]])
    }

    model_regulated_share  <- pop_Reg / pop_Total
    ExcessDemand_regulated <- model_regulated_share - regulated_unit_shares[1]

    return(list(ExcessDemand_regulated, Population_allocations, consValue, consIndex, housing_demand_exp, spendShares))

  }




  #____________________________________________________________________________________________________

  #FUNCTION: CALIBRATE PRICES:
  Calibrate_prices <- function(Master_data, demandParameters,
                               bySkillVector, bySkillNames) {


    #CASE 1: PARTIALLY REGULATED

    if (Master_data$Regulation_code == 1) {

      reg_price  <- Master_data$hedonicPrice
      abilityVec <- as.numeric(select(ungroup(Master_data), starts_with("ability_grp"))[1, ])

      #___________INITIALIZE POPULATIONS FROM DATA___________
      Populations_current <- list()
      for (skill in bySkillVector) {
        if (bySkill_to_pass == TRUE) {
          Populations_current[[skill]] <- matrix(as.numeric(select(ungroup(Master_data),
                                                    contains(paste0("Population_type_", bySkillNames[which(skill == bySkillVector)])))[1, ]),
                                                 nrow = 7, ncol = 2)
        } else {
          Populations_current[[skill]] <- matrix(as.numeric(select(ungroup(Master_data),
                                                    starts_with("Population_type_"),
                                                    -contains("College"))[1, ]),
                                                 nrow = 7, ncol = 2)
        }
      }

      #___________SOLVER___________
      ToSolve <- function(p) {
        as.numeric(ExcessDemand(price_unreg      = p,
                                Master_data      = Master_data,
                                demandParameters = demandParameters,
                                bySkillVector    = bySkillVector,
                                bySkillNames     = bySkillNames,
                                Populations      = Populations_current)[[1]])
      }

      sln <- uniroot(f = ToSolve, interval = c(reg_price, 1.2*reg_price),
                     extendInt = "yes", maxiter = 100)

      price_sln <- sln$root
      ED_obj    <- ExcessDemand(price_unreg      = price_sln,
                                 Master_data      = Master_data,
                                 demandParameters = demandParameters,
                                 bySkillVector    = bySkillVector,
                                 bySkillNames     = bySkillNames,
                                 Populations      = Populations_current)

      return(list(price                     = price_sln,
                  consumption_Index         = ED_obj[[4]],
                  housing_demand_expenditure = ED_obj[[5]],
                  Populations               = ED_obj[[2]],
                  ExcessDemand              = ED_obj[[1]],
                  RegulationCode            = Master_data$Regulation_code,
                  housingExpenditureShare   = ED_obj[[6]],
                  Geo = c(Master_data$State[1], Master_data$County[1],
                          Master_data$Tract[1],  Master_data$BlockGroup[1])))
    }


    #CASE 2: Fully or Not Fully Regulated
    if (Master_data$Regulation_code == 0 | Master_data$Regulation_code == 2) {

      housing_stringency <- rep(Master_data$IncomeStringency_model_rents, 7)
      price              <- rep(Master_data$hedonicPrice, 7)
      abilityVector      <- as.numeric(select(ungroup(Master_data), starts_with("ability_grp"))[1, ])

      Populations <- list()
      for (skill in bySkillVector) {
        if (bySkill_to_pass == TRUE) {
          Populations[[skill]] <- as.numeric(select(ungroup(Master_data),
                                                    contains(paste0("Population_type_", bySkillNames[which(skill == bySkillVector)])))[1, ])
        }
        if (bySkill_to_pass == FALSE) {
          Populations[[skill]] <- as.numeric(select(ungroup(Master_data),
                                                    starts_with("Population_type_"),
                                                    -contains("College"))[1, ])
        }
      }

      spendShares    <- list()
      stringencyCode <- list()

      for (skill in bySkillVector) {

        spendShares[[skill]] <- pmax(
                                      (1 - demandParameters[1])*pmin( (price*demandParameters[2])/(Master_data[[paste0(skill, "Wage")]]*abilityVector) , 1) + demandParameters[1],
                                      pmin( housing_stringency/(Master_data[[paste0(skill, "Wage")]]*abilityVector) , 1)
                                      )
        stringencyCode[[skill]][spendShares[[skill]] == 1] <- 3
        stringencyCode[[skill]][ (spendShares[[skill]] < 1) &
                                   ( (housing_stringency/(Master_data[[paste0(skill, "Wage")]]*abilityVector)) >
                                       (1 - demandParameters[1])*(price*demandParameters[2])/(Master_data[[paste0(skill, "Wage")]]*abilityVector) + demandParameters[1]) ] <- 2
        stringencyCode[[skill]][ (spendShares[[skill]] < 1) &
                                   ( (housing_stringency/(Master_data[[paste0(skill, "Wage")]]*abilityVector)) <=
                                       (1 - demandParameters[1])*(price*demandParameters[2])/(Master_data[[paste0(skill, "Wage")]]*abilityVector) + demandParameters[1]) ] <- 1

      }

      betaFactor <- ((1-demandParameters[1])^(1-demandParameters[1]))*((demandParameters[1])^(demandParameters[1]))

      consValue <- list()

      for (skill in bySkillVector) {

        consValue[[skill]] <-   ((Master_data[[paste0(skill, "Wage")]]*abilityVector - demandParameters[2]*price)/(price^demandParameters[1]))*
                                 ( ifelse(stringencyCode[[skill]] == 3, 0, 0) +
                                   ifelse(stringencyCode[[skill]] == 2, (((Master_data[[paste0(skill, "Wage")]]*abilityVector - housing_stringency)/(Master_data[[paste0(skill, "Wage")]]*abilityVector - demandParameters[2]*price))^(1-demandParameters[1]))*
                                                                        (((housing_stringency - price*demandParameters[2])/(Master_data[[paste0(skill, "Wage")]]*abilityVector - demandParameters[2]*price))^(demandParameters[1]))/betaFactor, 0) +
                                   ifelse(stringencyCode[[skill]] == 1, 1, 0) )

      }

      consIndex <- list()
      for (skill in bySkillVector) {
        consIndex[[skill]] <- consValue[[skill]] / abilityVector
      }

      housing_demand_exp <- 0

      for (skill in bySkillVector) {
        housing_demand_exp <- housing_demand_exp + sum(spendShares[[skill]]*Master_data[[paste0(skill, "Wage")]]*abilityVector*Populations[[skill]])
      }

      return(list(price                     = Master_data$hedonicPrice[1],
                  consumption_Index         = consIndex,
                  housing_demand_expenditure = housing_demand_exp,
                  Populations               = Populations,
                  ExcessDemand              = 0,
                  RegulationCode            = Master_data$Regulation_code,
                  housingExpenditureShare   = spendShares,
                  Geo = c(Master_data$State[1], Master_data$County[1],
                          Master_data$Tract[1],  Master_data$BlockGroup[1])))

    }#End case 2

  }

  
  
  #Function: Get spending share error
  get_spendshare_error <- function(Master_data, demandParameters, Calibrate_prices_output) {
    
    range <- 1:nrow(Master_data)
    
    tmp <- Calibrate_prices_output
    
    #Extracting spending shares in easy-to-use list
    SpendShares <- list()
    
    for (incomeType in 1:7) {
      
      SpendShares[[incomeType]] <- list()
      for (zone in c(1, 2)) {
        SpendShares[[incomeType]][[zone]] <- rep(NA, nrow(Master_data))
        
        for (row in range) { #loop over each row in sample to get spending shares
          
          if (tmp[[row]]$RegulationCode == 1 & !is.na(tmp[[row]]$RegulationCode)) {
            
            SpendShares[[incomeType]][[zone]][row] <- tmp[[row]]$housingExpenditureShare$Pooled[incomeType, zone]
            
          }
          
          if (tmp[[row]]$RegulationCode != 1 & !is.na(tmp[[row]]$RegulationCode)) {
            SpendShares[[incomeType]][[zone]][row] <- tmp[[row]]$housingExpenditureShare$Pooled[incomeType]
            
          }
          
        }
      }
    }
    
    
    Populations <- list()
    
    for (incomeType in 1:7) {
      Populations[[incomeType]] <- list()
      for (zone in c(1, 2)) {
        Populations[[incomeType]][[zone]] <- rep(NA, nrow(Master_data))
        
        for (row in range) { #loop over each row in sample to get spending shares
          
          if (tmp[[row]]$RegulationCode == 1) {
            
            Populations[[incomeType]][[zone]][row] <- tmp[[row]]$Populations$Pooled[incomeType, zone]
            
          }else{
            Populations[[incomeType]][[zone]][row] <- (1/2)*Master_data[[paste0("Population_type_", incomeType)]][row] #1/2 -- population split evenly across "zones" (there are no zones)
            
          }
          
        }
      }
    }
    
    
    
    #Taking object and calculating spending share on housing by income type
    Housing_spending <- rep(0, 7)
    Total_income <- rep(0, 7)
    
    for (incomeType in 1:7) {
      for (zone in c(1, 2)) {
        
        Housing_spending[incomeType] <- Housing_spending[incomeType] + sum(Master_data$PooledWage*Master_data[[paste0("ability_grp", incomeType)]]*
                                                                             SpendShares[[incomeType]][[zone]]*Populations[[incomeType]][[zone]]) #Sum of all housing payments 
        
        Total_income[incomeType] <- Total_income[incomeType] + sum(Master_data$PooledWage*Master_data[[paste0("ability_grp", incomeType)]]*Populations[[incomeType]][[zone]])
        
      }
    }
    
    
    Ag_spendshare <- Housing_spending/Total_income
    return(Ag_spendshare - SpendShares_to_Target)
    
    
  }

  