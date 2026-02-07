# Initialize empty lists to store results

suin_results_institutional <- vector("list", length = 2) 
tt_results_institutional <- vector("list", length = 2)
SUIN_ny_institutional<- vector("list", length = 2)
solutions_institutional <- vector("list", length = 2) 


for(i in seq_along(outcomes)) {
  
  print(paste ("outcomes",i))
  
  outcome <- outcomes[i]
  
  if(outcome == "out_d") {
    cols <- c(4,5,6,7,13,10)
  } else {
    cols <- c(4,5,6,7,12,10)  
  }
  
  
  
  
  # Truth Table Analysis  
  
  if(outcome == "out_d") {
    
    suin_results_institutional[[i]] <- superSubset(data = institutional,  
                                          outcome = outcome, 
                                          relation = "nec",
                                          conditions = conds,
                                          incl.cut = 0.9)
    
    SUIN_ny_institutional[[i]] <- superSubset(data = institutional, 
                                outcome = "~out_d",
                                conditions = conds,
                                relation = "necessity",
                                incl.cut = .8,
                                depth = 1)
    
    tt <- truthTable(data = institutional[cols],
                     outcome = out_d,
                     conditions = conds,  
                     incl.cut = .8,
                     #pri.cut = .8,
                     complete = F,
                     show.cases = F, 
                     dcc = F)
    
    
    tt_results_institutional[[i]] <- tt
    
    
    
    # Other analysis code
    sol_conservative <- minimize(tt, details = TRUE,  
                                 show.cases=TRUE, row.dom=TRUE)
    
    sol_parsimonious <- minimize(tt, details=TRUE, 
                                 show.cases=TRUE, row.dom=TRUE,  
                                 all.sol=FALSE, include = "?")
    
    
    sol_contra <- findRows(obj = tt, type = 2)
    
    sol_enhanced <- minimize(tt, details = TRUE, show.cases = TRUE,
                             include = "?", exclude = sol_contra)
    
    sol_intermediate <- minimize(tt, details = TRUE, include = "?",   show.cases = TRUE,
                                 dir.exp = c(2,1,1,1,1),  #3,
                                 exclude = sol_contra)
    
    
    solutions_institutional[[i]] <- list(
      conservative = sol_conservative,
      parsimonious = sol_parsimonious,  
      enhanced = sol_enhanced,
      intermediate = sol_intermediate)
    
  } else {
    
    
    # SUIN Analysis
    
    suin_results_institutional[[i]] <- superSubset(data = institutional,  
                                     outcome = outcome, 
                                     relation = "nec",
                                     conditions = conds,
                                     incl.cut = 0.9)
    
    print(length(suin_results_institutional))
    
    SUIN_ny_institutional[[i]] <- superSubset(data = institutional, 
                                              outcome = "~out_cal",
                                              conditions = conds,
                                              relation = "necessity",
                                              incl.cut = .8,
                                              depth = 1)
    
    tt <- truthTable(data = institutional[cols],
                     outcome = out_cal,
                     conditions = conds,  
                     incl.cut = .8,
                    # pri.cut = .8,
                     complete = F,
                     show.cases = F, 
                     dcc = F)
    
    
    tt_results_institutional[[i]] <- tt
    print(length(tt_results_institutional))
    
    # Other analysis code
    sol_conservative <- minimize(tt, details = TRUE,  
                                 show.cases=TRUE, row.dom=TRUE)
    
    sol_parsimonious <- minimize(tt, details=TRUE, 
                                 show.cases=TRUE, row.dom=TRUE,  
                                 all.sol=FALSE, include = "?")
    
    
    sol_contra <- findRows(obj = tt, type = 2)
    
    sol_enhanced <- minimize(tt, details = TRUE, show.cases = TRUE,
                             include = "?", exclude = sol_contra)
    
    sol_intermediate <- minimize(tt, details = TRUE, include = "?",   show.cases = TRUE,
                                 dir.exp = c(2,1,1,1,1),  #3,
                                 exclude = sol_contra)
    
    
    solutions_institutional[[i]]<- list(
      conservative = sol_conservative,
      parsimonious = sol_parsimonious,  
      enhanced = sol_enhanced,
      intermediate = sol_intermediate)
    print(length(solutions_institutional))
  }
}


# 
# 
# 
# # Access results
# suin_results_institutional
# 
# tt_results_institutional
# 
# solutions_institutional
# 
