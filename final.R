inc.cut <- .9
ron.cut <- 0.6


suin_results_both <- superSubset(
  data = both,
  outcome = out_d,
  relation = "nec",
  conditions = conds,
  incl.cut = inc.cut,
  #cov.cut = cov.cut,
  #ron.cut = ron.cut
)


SUIN_ny <- superSubset(
  data = both,
  outcome = "~out_d",
  conditions = conds,
  relation = "necessity",
  incl.cut = inc.cut,
  depth = 1,
  #ron.cut = ron.cut
)

tt <- truthTable(data = both,
                 outcome = out_d,
                 conditions = conds,  
                 incl.cut = inc.cut,
                 complete = F,
                 show.cases = F, 
                 categorical = T,
                 dcc = F)

tt



sol_conservative <- minimize(tt, details = TRUE, show.cases = TRUE, row.dom = TRUE)

sol_parsimonious <- minimize(tt, details = TRUE, show.cases = TRUE, row.dom = TRUE, all.sol = FALSE, include = "?")

sol_contra <- findRows(obj = tt, type = 2)

sol_enhanced <- minimize(tt, details = TRUE, show.cases = TRUE, include = "?", exclude = sol_contra)

sol_intermediate <- minimize(tt, details = TRUE, include = "?", show.cases = TRUE,
                             dir.exp = c(3,2, 1, 1, 1, 1), exclude = sol_contra)

##

tt_ny <- truthTable(data = both,
                    outcome = ~out_d,
                    conditions = conds,  
                    incl.cut = inc.cut,
                    sort.by = c("OUT","incl"),
                    complete = F,
                    show.cases = F, 
                    categorical = T,
                    dcc = F)

tt_ny

sol_conservative_ny <- minimize(tt_ny, details = TRUE, show.cases = TRUE, row.dom = TRUE)

sol_parsimonious_ny <- minimize(tt_ny, details = TRUE, show.cases = TRUE, row.dom = TRUE, all.sol = FALSE, include = "?")

sol_contra_ny <- findRows(obj = tt_ny, type = 2)

sol_enhanced_ny <- minimize(tt_ny, details = TRUE, show.cases = TRUE, include = "?", exclude = sol_contra)

sol_intermediate_ny <- minimize(tt, details = TRUE, include = "?", show.cases = TRUE,
                             dir.exp = c(0,0, 0,0, 0, 0), exclude = sol_contra)

SSR<-intersect(rownames(tt$tt)[tt$tt$OUT==1],rownames(tt_ny$tt)[tt_ny$tt$OUT==1])

SSR

