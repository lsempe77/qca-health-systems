## Intermediate QCA - Antwerp
## Carsten Q. Schneider
## Nena Oana


############################################### ###
### Day 1: ENHANCED STANDARD ANALYSIS ----
################################################ ###


####
# Paykani, Toktam, Rafiey, Hassan, Sajjadi, Homeira (2018)
# A fuzzy set qualitative comparative analysis of 131 countries: 
# Which configuration of the structural conditions can explain health better?
####

# Outcome: 
# High life expectancy
# Low life expectancy

# Conditions:

# High quality education
# Good governance
# Affluent health system
# High income inequality
# High wealth


rm(list = ls())

library(SetMethods)
library(QCA)

# Set your working directory

# Import "Paykani_etal_18_fuzzy.csv" data set 

PAK <- read.csv("scripts/ScriptsData/Paykani_etal_18_fuzzy.csv", row.names = 2, sep = ";")

head(PAK)
names(PAK)

conds <- c("H_EDU", "G_GOV", "AFF_HEAL", "H_INCEQ", "H_WEAL")


# REANALYSIS ----

# Checks on data ====
# (skewness and exaclty 0.5 membership)

# skewness
skew.check(PAK[, 3:9])

# which cases with 0.5 membership
which(PAK == 0.5, arr.ind = TRUE)
# none

# Necessity Y ====

QCAfit(PAK[, 3:7], PAK$H_LIFEX, names(PAK[, 3:7]), necessity = TRUE)

# Consistency and coverage are identical to the ones in the paper

# Use the superSubset function

SUIN_y <- superSubset(data = PAK,
                      outcome  = "H_LIFEX",
                      conditions = conds,
                      incl.cut = 0.9,
                      cov.cut = 0.6,
                      ron.cut = 0.5,
                      depth = 2)
SUIN_y

pimplot(data = PAK,
            outcome = "H_LIFEX",
            results = SUIN_y,
            necessity = TRUE)


# Sufficiency Y ====

# Truth table 

TT_yPak <- truthTable(data = PAK,
                      outcome  = "H_LIFEX",
                      conditions = conds,
                      incl.cut = 0.9,
                      n.cut = 2,
                      sort.by = c("OUT", "incl"),
                      complete = TRUE,
                   show.cases = TRUE)
TT_yPak


# Minimization 
# Produce the conservative solution

sol_ycPak <- minimize(TT_yPak, 
                      details = TRUE)
sol_ycPak

# Produce the most parsimonious solution

sol_ypPak <- minimize(TT_yPak, 
                      details = TRUE, 
                      include = "?")
sol_ypPak

# Check the simplifying assumptions

sol_ypPak$SA

# Plot the most parsimonious solution

pimplot(data = PAK,
        results = sol_ypPak,
        outcome = "H_LIFEX")

# Produce the intermediate solution with the following 
# directional expactations 1, 1, 1, 0, 1

sol_yiPak <- minimize(TT_yPak, 
                      details = TRUE, 
                      include = "?",
                      dir.exp = c(1, 1, 1, 0, 1))
sol_yiPak

# Check the easy counterfactuals

sol_yiPak$i.sol$C1P1$EC

# no easy counterfactuals

# Plot the intermediate solution

pimplot(data = PAK,
        results = sol_yiPak,
        outcome = "H_LIFEX")

# Necessity ~Y ====
# Analyze necessary conditions for outcome ~Y

QCAfit(PAK[, 3:7], 1-PAK$H_LIFEX, names(PAK[, 3:7]), necessity = TRUE)

# Use the superSubset function

SUIN_ny <- superSubset(data = PAK,
                      outcome  = "~H_LIFEX",
                      conditions = conds,
                      incl.cut = 0.906,
                      cov.cut = 0.8,
                      ron.cut = 0.8,
                      depth = 2)
SUIN_ny

# Look at an xy plot 
pimplot(data = PAK,
            outcome = "H_LIFEX",
            neg.out = TRUE,
            results = SUIN_ny,
            necessity = TRUE)


# Sufficiency ~Y ====

# Truth table 

TT_nyPak <- truthTable(data = PAK,
                   outcome  = "~H_LIFEX",
                   conditions = conds,
                   incl.cut = 0.9,
                   n.cut = 2,
                   sort.by = c("OUT", "incl"),
                   complete = TRUE)
TT_nyPak

# Minimization 
# Produce the conservative solution

sol_nycPak <- minimize(TT_nyPak, 
                       details = TRUE)
sol_nycPak

# Produce the most parsimonious solution

sol_nypPak <- minimize(TT_nyPak, 
                       details = TRUE, 
                       include = "?")
sol_nypPak

# Check the simplifying assumptions

sol_nypPak$SA

# Plot the most parsimonious solution

pimplot(data = PAK,
        results = sol_nypPak,
        outcome = "~H_LIFEX")

# Produce the intermediate solution with the following 
# direcional expectations 0, 0, 0, 1, 0

sol_nyiPak <- minimize(TT_nyPak, 
                       details = TRUE, 
                       include = "?", 
                       dir.exp = c(0, 0, 0, 1, 0))
sol_nyiPak

# Check the easy counterfactuals 

sol_nyiPak$i.sol$C1P1$EC
sol_nyiPak$i.sol$C1P2$EC

##### ###
# ESA ~Y ====
##### ###

# Let's use the intermediate solution 
# Contradicting statement of necessity 

SUIN_ny

# h_edu+g_gov

# Does any of the simplifying assumptions contradict 
# the statement of necessity?  

sol_nypPak$SA

# Create a new truth table setting these rows to OUT=0,
# using esa function

TT_nyPak_esa <- esa(TT_nyPak, 
                nec_cond = c("~H_EDU+~G_GOV"))
TT_nyPak_esa

# Or identify these rows manually 
srows <- findRows("H_EDU*G_GOV", TT_nyPak, remainders = TRUE)
srows

# Rerun the analysis of sufficiency
# producing the ENHANCED intermediate solution for ~Y with
# the following direct expectations: 0,0,0,1,0

sol_nyiPak_esa <- minimize(TT_nyPak_esa, 
                           include = "?", 
                           details = TRUE, 
                           dir.exp = c(0,0,0,1,0))

sol_nyiPak_esa

# Or exclude these rows with findRows command

sol_nyiPak_esa_test1 <- minimize(TT_nyPak,  details = TRUE, 
                       include = "?",
                       exclude = srows, 
                       dir.exp = c(0,0,0,1,0))
sol_nyiPak_esa_test1

# Contradictory easy counterfactuals 
# Check if we are making contradictory easy counterfactuals 
# Put them in an object named CEC 

CEC <- intersect(rownames(sol_yiPak$i.sol$C1P1$EC), rownames(sol_nyiPak$i.sol$C1P1$EC))
CEC

# We have none 

# Simultaneous subset relations 
# now check if one or more rows were included into the minimization for both
# outcome Y and ~Y 
# use the intersect command 

SSR<-intersect(rownames(TT_yPak$tt)[TT_yPak$tt$OUT==1],rownames(TT_nyPak$tt)[TT_nyPak$tt$OUT==1])
SSR

# We have none 

# Impossible remainder 

# The combination of four conditions never empirically occur(~H_EDU*G_GOV*~AFF_HEAL*~H_INCEQ).
# Then let's assume that it is impossible 
# Avoide untenable assumptions on any logical remainder that contains 
# the combination of these four conditions 
# produce new ENHANCED intermediate solution for ~Y

TT_nyPak_esa <- esa(TT_nyPak,
                nec_cond = "~H_EDU+~G_GOV",
                untenable_LR = "~H_EDU*G_GOV*~AFF_HEAL*~H_INCEQ")
TT_nyPak_esa

# Produce the intermedate solution

sol_nyiPak_esa_final <- minimize(TT_nyPak_esa, 
                       details = TRUE, 
                       include = "?", 
                       dir.exp = c(0,0,0,1,0))
sol_nyiPak_esa_final

# We can also identify them using findRows function 

untenab <- findRows("~H_EDU*G_GOV*~AFF_HEAL*~H_INCEQ", 
           obj = TT_nyPak, 
           remainders = TRUE)
untenab

# and then exclude them from the minimization procedure
# produce the intermediate solution 

sol_nyiPak_esa_test2 <- minimize(TT_nyPak,  
                        details = TRUE, 
                        include = "?",
                        exclude = c(srows, untenab), 
                        dir.exp = c(0,0,0,1,0))
sol_nyiPak_esa_test2

