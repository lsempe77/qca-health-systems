##


suin_results_anc_fuzzy_d <- superSubset(data = anc,  
                                         outcome = "out_d",
                                         relation = "nec",
                                         conditions = conds_f,
                                        cov.cut = .6,
                                        
                                         incl.cut = incl.criteria.nec)


SUIN_ny_anc_fuzzy_d <- superSubset(data = anc, 
                                    outcome = "~out_d",
                                    conditions = conds_f,
                                    relation = "necessity",
                                    incl.cut = incl.criteria.nec,
                                   cov.cut = .6,
                                   
                                    depth = 1)

tt_d <- truthTable(data = anc[cols],
                   outcome = out_d,
                   conditions = conds_f,  
                   incl.cut = incl.criteria,
                   complete = FALSE,
                   show.cases = FALSE, 
                   dcc = FALSE)


sol_conservative_d_anc <- minimize(tt_d, details = TRUE,  
                               show.cases=TRUE, row.dom=TRUE)

sol_parsimonious_d_anc <- minimize(tt_d, details=TRUE, 
                               show.cases=TRUE, row.dom=TRUE,  
                               all.sol=FALSE, include = "?")

sol_contra_d_anc <- findRows(obj = tt_d, type = 2)

sol_enhanced_d_anc <- minimize(tt_d, details = TRUE, show.cases = TRUE,
                           include = "?", exclude = sol_contra_d_anc)

sol_intermediate_d <- minimize(tt_d, details = TRUE, include = "?",   show.cases = TRUE,
                               dir.exp = c(1,1,1,1,1),  #3,
                               exclude = sol_contra_d_anc)


solutions_anc_out_d_anc <- list(
  conservative = sol_conservative_d_anc,
  parsimonious = sol_parsimonious_d_anc,  
  enhanced = sol_enhanced_d_anc,
  intermediate = sol_intermediate_d_anc)

###

suin_results_anc_fuzzy_cal <- superSubset(data = anc,  
                                           outcome = "out_cal",
                                           relation = "nec",
                                           conditions = conds_f,
                                          cov.cut = .6,
                                           incl.cut = incl.criteria.nec)


SUIN_ny_anc_fuzzy_cal <- superSubset(data = anc, 
                                      outcome = "~out_cal",
                                      conditions = conds_f,
                                      relation = "necessity",       
                                     cov.cut = .6,
                                      incl.cut = incl.criteria.nec,
                                      depth = 1)

tt_cal <- truthTable(data = anc[cols1],
                     outcome = out_cal,
                     conditions = conds_f,  
                     incl.cut = incl.criteria,
                     complete = FALSE,
                     show.cases = FALSE, 
                     dcc = FALSE)


sol_conservative_cal_anc <- minimize(tt_cal, details = TRUE,  
                                 show.cases=TRUE, row.dom=TRUE)

sol_parsimonious_cal_anc <- minimize(tt_cal, details=TRUE, 
                                 show.cases=TRUE, row.dom=TRUE,  
                                 all.sol=FALSE, include = "?")

sol_contra_cal_anc <- findRows(obj = tt_cal, type = 2)

sol_enhanced_cal_anc <- minimize(tt_cal, details = TRUE, show.cases = TRUE,
                             include = "?", exclude = sol_contra_cal_anc)

sol_intermediate_cal_anc <- minimize(tt_cal, details = TRUE, include = "?",   show.cases = TRUE,
                                 dir.exp = c(1,1,1,1,1),  #3,
                                 exclude = sol_contra_cal_anc)


solutions_anc_out_cal <- list(
  conservative = sol_conservative_cal_anc,
  parsimonious = sol_parsimonious_cal_anc,  
  enhanced = sol_enhanced_cal_anc,
  intermediate = sol_intermediate_cal_anc)

sol_conservative_cal_anc
sol_parsimonious_cal_anc
sol_enhanced_cal_anc
