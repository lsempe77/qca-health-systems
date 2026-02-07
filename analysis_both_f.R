
conds_f <- c("purch_fuzzy","hw_pay_crisp","facility_crisp","target_fuzzy","ind_fuzzy")

outcomes <- c("out_d", "out_cal")

incl.criteria <- 0.75

incl.criteria.nec <- .9

cols <- c(4,5,6,7,8,11)

cols1 <- c(4,5,6,7,8,10)



##


suin_results_both_fuzzy_d <- superSubset(data = both,  
                                         outcome = "out_d",
                                         relation = "nec",
                                         conditions = conds_f,
                                         cov.cut = .6,
                                         incl.cut = incl.criteria.nec)


SUIN_ny_both_fuzzy_d <- superSubset(data = both, 
                                    outcome = "~out_d",
                                    conditions = conds_f,
                                    relation = "necessity",
                                    incl.cut = incl.criteria.nec,
                                    cov.cut = .6,
                                    depth = 1)

tt_d <- truthTable(data = both[cols],
                 outcome = out_d,
                 conditions = conds_f,  
                 incl.cut = incl.criteria,
                 complete = FALSE,
                 show.cases = FALSE, 
                 dcc = FALSE)


tt_d

sol_conservative_d_both <- minimize(tt_d, details = TRUE,  
                               show.cases=TRUE, row.dom=TRUE)

sol_parsimonious_d_both <- minimize(tt_d, details=TRUE, 
                                 show.cases=TRUE, row.dom=TRUE,  
                                 all.sol=FALSE, include = "?")

sol_contra_d_both <- findRows(obj = tt_d, type = 2)

sol_enhanced_d_both <- minimize(tt_d, details = TRUE, show.cases = TRUE,
                             include = "?", exclude = sol_contra_d_both)

sol_intermediate_d_both <- minimize(tt_d, details = TRUE, include = "?",   show.cases = TRUE,
                                 dir.exp = c(1,1,1,1,0),  #3,
                                 exclude = sol_contra_d_both)
 

solutions_both_out_d_both <- list(
  conservative = sol_conservative_d_both,
  parsimonious = sol_parsimonious_d_both,  
  enhanced = sol_enhanced_d_both,
  intermediate = sol_intermediate_d_both)


sol_conservative_d_both

sol_parsimonious_d_both

sol_enhanced_d_both

sol_intermediate_d_both

###

suin_results_both_fuzzy_cal <- superSubset(data = both,  
                                         outcome = "out_cal",
                                         relation = "nec",
                                         conditions = conds_f,
                                         cov.cut = .6,
                                         
                                         incl.cut = incl.criteria.nec)


SUIN_ny_both_fuzzy_cal <- superSubset(data = both, 
                                    outcome = "~out_cal",
                                    conditions = conds_f,
                                    relation = "necessity",
                                    cov.cut = .6,
                                    
                                    incl.cut = incl.criteria.nec,
                                    depth = 1)

tt_cal <- truthTable(data = both[cols1],
                   outcome = out_cal,
                   conditions = conds_f,  
                   incl.cut = incl.criteria,
                   complete = FALSE,
                   show.cases = FALSE, 
                   dcc = FALSE)


tt_cal

sol_conservative_cal_both <- minimize(tt_cal, details = TRUE,  
                             show.cases=TRUE, row.dom=TRUE)

sol_parsimonious_cal_both <- minimize(tt_cal, details=TRUE, 
                             show.cases=TRUE, row.dom=TRUE,  
                             all.sol=FALSE, include = "?")

sol_contra_cal_both <- findRows(obj = tt_cal, type = 2)

sol_enhanced_cal_both <- minimize(tt_cal, details = TRUE, show.cases = TRUE,
                         include = "?", exclude = sol_contra_cal_both)

sol_intermediate_cal_both <- minimize(tt_cal, details = TRUE, include = "?",   show.cases = TRUE,
                             dir.exp = c(1,1,1,1,0),  #3,
                             exclude = sol_contra_cal_both)


solutions_both_out_cal <- list(
  conservative = sol_conservative_cal_both,
  parsimonious = sol_parsimonious_cal_both,  
  enhanced = sol_enhanced_cal_both,
  intermediate = sol_intermediate_cal_both)

sol_conservative_cal_both

sol_parsimonious_cal_both

sol_enhanced_cal_both

sol_intermediate_cal_both
