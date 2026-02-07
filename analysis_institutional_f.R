
##


suin_results_institutional_fuzzy_d <- superSubset(data = institutional,  
                                        outcome = "out_d",
                                        relation = "nec",
                                        conditions = conds_f,
                                        cov.cut = .6,
                                        
                                        incl.cut = incl.criteria.nec)


SUIN_ny_institutional_fuzzy_d <- superSubset(data = institutional, 
                                   outcome = "~out_d",
                                   conditions = conds_f,
                                   relation = "necessity",
                                   incl.cut = incl.criteria.nec,
                                   cov.cut = .6,
                                   
                                   depth = 1)

tt_d <- truthTable(data = institutional[cols],
                   outcome = out_d,
                   conditions = conds_f,  
                   incl.cut = incl.criteria,
                   complete = FALSE,
                   show.cases = FALSE, 
                   dcc = FALSE)


sol_conservative_d_inst <- minimize(tt_d, details = TRUE,  
                               show.cases=TRUE, row.dom=TRUE)

sol_parsimonious_d_inst <- minimize(tt_d, details=TRUE, 
                               show.cases=TRUE, row.dom=TRUE,  
                               all.sol=FALSE, include = "?")

sol_contra_d_inst <- findRows(obj = tt_d, type = 2)

sol_enhnaced_d_inst <- minimize(tt_d, details = TRUE, show.cases = TRUE,
                           include = "?", exclude = sol_contra_d_inst)

sol_intermediate_d_inst <- minimize(tt_d, details = TRUE, include = "?",   show.cases = TRUE,
                               dir.exp = c(1,1,1,1,1),  #3,
                               exclude = sol_contra_d_inst)


solutions_institutional_out_d <- list(
  conservative = sol_conservative_d_inst,
  parsimonious = sol_parsimonious_d_inst,  
  enhinstitutionaled = sol_enhnaced_d_inst,
  intermediate = sol_intermediate_d_inst)


sol_conservative_d_inst

sol_parsimonious_d_inst

sol_parsimonious_d_inst

sol_enhnaced_d_inst

sol_intermediate_d_inst

###

suin_results_institutional_fuzzy_cal <- superSubset(data = institutional,  
                                          outcome = "out_cal",
                                          relation = "nec",
                                          conditions = conds_f,
                                          cov.cut = .6,
                                          
                                          incl.cut = incl.criteria.nec)


SUIN_ny_institutional_fuzzy_cal <- superSubset(data = institutional, 
                                     outcome = "~out_cal",
                                     conditions = conds_f,
                                     relation = "necessity",
                                     incl.cut = incl.criteria.nec,
                                     cov.cut = .6,
                                     
                                     depth = 1)

tt_cal <- truthTable(data = institutional[cols1],
                     outcome = out_cal,
                     conditions = conds_f,  
                     incl.cut = incl.criteria,
                     complete = FALSE,
                     show.cases = FALSE, 
                     dcc = FALSE)


sol_conservative_cal_inst <- minimize(tt_cal, details = TRUE,  
                                 show.cases=TRUE, row.dom=TRUE)

sol_parsimonious_cal_inst <- minimize(tt_cal, details=TRUE, 
                                 show.cases=TRUE, row.dom=TRUE,  
                                 all.sol=FALSE, include = "?")

sol_contra_cal_inst <- findRows(obj = tt_cal, type = 2)

sol_enhnaced_cal_inst <- minimize(tt_cal, details = TRUE, show.cases = TRUE,
                             include = "?", exclude = sol_contra_cal_inst)

sol_intermediate_cal_inst <- minimize(tt_cal, details = TRUE, include = "?",   show.cases = TRUE,
                                 dir.exp = c(1,1,1,1,1),  #3,
                                 exclude = sol_contra_cal_inst)


solutions_institutional_out_cal <- list(
  conservative = sol_conservative_cal_inst,
  parsimonious = sol_parsimonious_cal_inst,  
  enhinstitutionaled = sol_enhnaced_cal_inst,
  intermediate = sol_intermediate_cal_inst)


sol_conservative_cal_inst

sol_parsimonious_cal_inst
sol_enhnaced_cal_inst
sol_intermediate_cal_inst
