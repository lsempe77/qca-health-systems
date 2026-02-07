## Intermediate QCA - Antwerp
## Carsten Q. Schneider
## Nena Oana


############################################### ###
### Day 2: Set-Theoretic Multi-Method Research ----
################################################ ###

rm(list = ls())
library(QCA); library(SetMethods)

#Set Working Directory: 
#N.B.: Choose your own WD using the Files pane in R Studio!


# Carsten:
setwd("~/Dropbox/QCA/QCA Workshops/ECPR/Antwerp_19/Data")

# Nena
setwd("~/Desktop/Antwerp_Scripts/Day_2")

############
### Get data ====
############

#Let's import the Grauvogel/von Soest data: 

GRAU <- read.csv("grauvogel2014.csv", sep=";", header = T, row.names = 1)

head(GRAU)

# The data comes from Julia Grauvogel and Christian von Soest's article 
# [Claims to legitimacy count: Why sanctions fail to instigate democratisation in authoritarian regimes](
#https://onlinelibrary.wiley.com/doi/abs/10.1111/1475-6765.12065). 
# The authors analyse under which (international and domestic) conditions non-democratic 
# regimes persist sanctions by the European Union, the United States and/or the United Nations. 

# Outcome_**:
# Persistence = Persistence of authoritarian rule in countries under sanctions from EU, UN, US

# Conditions_**:
#- Comprehensiveness = High sanction comprehensiveness
#- Linkage = Economic and social, respectively communicative and geographic ties
#- Vulnerability = Target's vulnerability to outside pressure (based on military & economic strength)
#- Repression = Repression of the regime
#- Claims = Strong claims to legitimacy 

# Following good coding practice, we transform the column names into upper letters only: 
 
names(GRAU) <- toupper(names(GRAU)) 

head(GRAU)


### Replicate Results ----

# store condition names in one object in order to save time and space 
conds <- c("COMPREHENSIVENESS","LINKAGE","VULNERABILITY",
           "REPRESSION", "CLAIMS")

# Analysis of Necessity ====

QCAfit(GRAU[,5:9], GRAU$PERSISTENCE, necessity = TRUE)

SUIN_y <- superSubset(data =GRAU, 
            outcome="PERSISTENCE", 
            conditions= conds, 
            incl.cut = 0.9, 
            cov.cut = 0.6,
            ron.cut = 0.5,
            depth = 2)

# no necessary disjunction

# Analysis of Sufficiency ====

# truth table ####
GRAUTT <- truthTable(data =  GRAU, 
                     outcome="PERSISTENCE",
                    conditions= conds, 
                    n.cut=1, 
                    incl.cut=0.75,
                    complete=T, 
                    sort.by=("incl"))

GRAUTT

# Intermediate solution ====
sol_yi <- minimize(input = GRAUTT,
                   all.sol = TRUE,
                   include = '?',
                   dir.exp = '1, 1, 1, 1, 1',
                   details = T)

sol_yi

# Easy counterfactuals
sol_yi$i.sol$C1P1$EC

# No easy counterfacuals. This means that the intermediate solution is the same as 
# the conservative solution. We can plot the solution:
  
pimplot(data = GRAU, 
        results = sol_yi, 
        outcome = "PERSISTENCE", 
        all_labels = TRUE,
        jitter = TRUE)


# MMR Commands ----

# Single-Case MMR ====

# Typical case: ####
mmr(sol_yi, 
    outcome = "PERSISTENCE", 
    sol = 1, 
    match = FALSE, 
    cases = 1)

# Typical case for each focal conjunct in the second sufficient term:####
mmr(sol_yi, 
    outcome = "PERSISTENCE", 
    sol = 1, 
    match = FALSE, 
    cases = 2, 
    term = 2)

# Deviant cases consistency:####
mmr(sol_yi, 
    outcome = "PERSISTENCE", 
    sol = 1, 
    match = FALSE, 
    cases = 3)

# Deviant cases coverage:####
mmr(sol_yi, 
    outcome = "PERSISTENCE", 
    sol = 1, 
    match = FALSE, 
    cases = 4)

# Individually irrelevant cases: ####
mmr(sol_yi, 
    outcome = "PERSISTENCE", 
    sol = 1, 
    match = FALSE, 
    cases = 5)


# Comparative MMR ====

# For rembering the types of cases related to the argument 
# 'cases =' just ask for help:
?mmr

# Typical - Typical for each focal conjunct in the first sufficient term:####
mmr(sol_yi, 
    outcome = "PERSISTENCE", 
    sol = 1, 
    match = TRUE, 
    cases = 1, 
    term = 1, 
    max_pairs = 10)

# Typical - IIR for each focal conjunct in the first sufficient term: ####
mmr(sol_yi, 
    outcome = "PERSISTENCE", 
    sol = 1, 
    match = TRUE, 
    cases = 2, 
    term = 1)

# Typical - Deviant Consistency: ####
mmr(sol_yi, 
    outcome = "PERSISTENCE", 
    sol = 1, 
    match = TRUE, 
    cases = 3)

# Deviant Coverage - IIR: ####
mmr(sol_yi, 
    outcome = "PERSISTENCE", 
    sol = 1, 
    match = TRUE, 
    cases = 4)

