
outcomes <- c("out_d", "out_cal")

conds <- c("type","purch","hw_pay","facility","target","ind")

conds <- c("purch","hw_pay","facility","target","ind")



# Initialize empty lists to store results

suin_results_both <- vector("list", length = 2) 
SUIN_ny<- vector("list", length = 2) 
tt_results_both <- vector("list", length = 2)
solutions_both <- vector("list", length = 2) 

inc.cut <- .75
cov.cut <- 0
ron.cut <- 0



for (i in seq_along(outcomes)) {
  tryCatch(
    {
      print(paste("outcomes", i))
      
      outcome <- outcomes[i]
      
      if (outcome == "out_d") {
        cols <- c(4, 5, 6, 7, 13, 10)
      } else {
        cols <- c(4, 5, 6, 7, 12, 10)
      }
      
      # Truth Table Analysis
      
      if (outcome == "out_d") {
        suin_results_both[[i]] <- superSubset(
          data = both,
          outcome = outcome,
          relation = "nec",
          conditions = conds,
          incl.cut = inc.cut,
          cov.cut = cov.cut,
          ron.cut = ron.cut
        )
        
        SUIN_ny[[i]] <- superSubset(
          data = both,
          outcome = "~out_d",
          conditions = conds,
          relation = "necessity",
          incl.cut = inc.cut,
          depth = 1,
          cov.cut = cov.cut,
          ron.cut = ron.cut
        )
        
        tt <- truthTable(
          data = both[cols],
          outcome = out_d,
          conditions = conds,
          incl.cut = inc.cut,
          complete = F,
          show.cases = F,
          dcc = F
        )
        
        tt_results_both[[i]] <- tt
        
        # Other analysis code
        sol_conservative <- minimize(tt, details = TRUE, show.cases = TRUE, row.dom = TRUE)
        
        sol_parsimonious <- minimize(tt, details = TRUE, show.cases = TRUE, row.dom = TRUE, all.sol = FALSE, include = "?")
        
        sol_contra <- findRows(obj = tt, type = 2)
        
        sol_enhanced <- minimize(tt, details = TRUE, show.cases = TRUE, include = "?", exclude = sol_contra)
        
        sol_intermediate <- minimize(tt, details = TRUE, include = "?", show.cases = TRUE, dir.exp = c(2, 1, 1, 1, 1), exclude = sol_contra)
        
        solutions_both[[i]] <- list(
          conservative = sol_conservative,
          parsimonious = sol_parsimonious,
          enhanced = sol_enhanced,
          intermediate = sol_intermediate
        )
      } else {
        # SUIN Analysis
        
        suin_results_both[[i]] <- superSubset(
          data = both,
          outcome = outcome,
          relation = "nec",
          conditions = conds,
          incl.cut = inc.cut,
          cov.cut = cov.cut,
          ron.cut = ron.cut
        )
        
        SUIN_ny[[i]] <- superSubset(
          data = both,
          outcome = "~out_cal",
          conditions = conds,
          relation = "necessity",
          incl.cut = inc.cut,
          depth = 1
        )
        
        print(length(suin_results_both))
        
        tt <- truthTable(
          data = both[cols],
          outcome = out_cal,
          conditions = conds,
          incl.cut = inc.cut,
          complete = F,
          show.cases = F,
          dcc = F
        )
        
        tt_results_both[[i]] <- tt
        
        print(length(tt_results_both))
        
        # Other analysis code
        sol_conservative <- minimize(tt, details = TRUE, show.cases = TRUE, row.dom = TRUE)
        
        sol_parsimonious <- minimize(tt, details = TRUE, show.cases = TRUE, row.dom = TRUE, all.sol = FALSE, include = "?")
        
        sol_contra <- findRows(obj = tt, type = 2)
        
        sol_enhanced <- minimize(tt, details = TRUE, show.cases = TRUE, include = "?", exclude = sol_contra)
        
        sol_intermediate <- minimize(tt, details = TRUE, include = "?", show.cases = TRUE, dir.exp = c(2, 1, 1, 1, 1), exclude = sol_contra)
        
        solutions_both[[i]] <- list(
          conservative = sol_conservative,
          parsimonious = sol_parsimonious,
          enhanced = sol_enhanced,
          intermediate = sol_intermediate
        )
        print(length(solutions_both))
      }
    },
    error = function(e) {
      cat("Error occurred for iteration", i, ":", conditionMessage(e), "\n")
      # Optionally, return a value to continue the loop if needed
    }
  )
}


tt <- truthTable(
  data = both[cols],
  outcome = "~out_d",
  conditions = conds,
  incl.cut = inc.cut,
  complete = F,
  show.cases = F,
  dcc = F
)

# Access results
# 

suin_results_both[[1]]
# 
# 
SUIN_ny[[1]]
#


#
tt_results_both[[1]]
# 
# 
solutions_both[[1]]

