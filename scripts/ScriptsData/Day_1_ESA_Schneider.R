## Intermediate QCA - Antwerp
## Carsten Q. Schneider
## Nena Oana


############################################### ###
### Day 1: ENHANCED STANDARD ANALYSIS ----
################################################ ###

#Schneider et al's article ""
#takes a Varieties-of-Capitalism (VoC) perspective of Political Economy to analyse 
#what combination of formal and informal instutions of an economy can explain 
#variation in business performance by focusing on exports in the high tech
#industries of 19 OECD economies between 1990 and 2003. 

#Outcome:

#EXPORT = Export performance in high-tech industries

#Conditions:

#EMP = Employment protection
#BARGAIN = Collective bargaining
#UNI = University training
#OCCUP = Occupational training
#STOCK = Stock market size
#MA = Mergers and acquisitions




rm(list = ls())
library(QCA); library(SetMethods)

#Set Working Directory: 
#N.B.: Choose your own WD using the Files pane in R Studio!


######### ###
### Enhanced Standard Analysis  ----
######### ###

#Let's import the Schneider et al. data: 

S <- read.csv("scripts/ScriptsData/Schneider_etal_10_fs.csv", row.names = 1)

head(S)

####### ###
####  (0)	SKEWNESS CHECKS ====
###### ###

# Obtain names of sets

names(S)

# [1] "EMP"  "BARGAIN" "UNI" "OCCUP"   "STOCK"   "MA"   "EXPORT" 

# For each set, find out: 
#     - how many cases have exactly 0.5
#     - how many cases are above 0.5
#     - the proportion of cases above 0.5
#     - the names of cases above 0.5

# Check which cases, if any, have == 0.5

ambig.cases(S)

# number and proportion of cases > 0.5
skew.check(S)

# And names of cases above 0.5

# BARGAIN
skewedBARGAIN <- as.numeric(S$BARGAIN >0.5)
rownames(subset(S, skewedBARGAIN>0.5))

# etc ...



####### ###
####  (1)	NECESSITY Y ====
###### ###

QCAfit(S[, 1:6], S$EXPORT, necessity=T)


#Let's assume STOCK <- EXPORT and look at an xy plot

xy.plot("STOCK", 
        "EXPORT", 
        data = S,
        xlab="STOCK", 
        ylab="EXPORT", 
        necessity=TRUE,
        jitter = TRUE) 


# Or, more efficiently, with the superSubset function

SUIN_y <- superSubset(data = S, 
                      outcome = "EXPORT",
                      conditions = c("EMP", "BARGAIN", "UNI", "OCCUP", "STOCK", "MA"),
                      relation = "necessity",
                      incl.cut = 0.89,
                      cov.cut = 0.7,
                      ron.cut = 0.6,
                      depth = 1)
SUIN_y

pimplot(data = S,
            results = SUIN_y,
            outcome = "EXPORT",
            necessity = TRUE,
        all_labels = TRUE)

###### ###
#### (2)	NECESSITY ~Y ====
###### ###

#Let's analyze necessary conditions for outcome ~Y

QCAfit(S[, 1:6], S$EXPORT, necessity=T, neg.out = TRUE)


#No single set is necessary for ~Y

# Or with superSubset

SUIN_ny <- superSubset(data = S, 
                      outcome = "~EXPORT",
                      conditions = c("EMP", "BARGAIN", "UNI", "OCCUP", "STOCK", "MA"),
                      relation = "necessity",
                      incl.cut = 0.89,
                      cov.cut = 0.6,
                      ron.cut = 0.5,
                      depth = 1)
# There are no combinations with incl.cut = 0.8 and cov.cut = 0.6
# This is why no object SUIN_ny is created

SUIN_ny



###### ###
####  (3)	SUFFICIENCY Y ====
###### ###

conds <- c("EMP","BARGAIN","UNI","OCCUP","STOCK", "MA")

TT_y <- truthTable(data = S, 
                   outcome = "EXPORT",
                   conditions = conds, 
                   incl.cut = .9,
                   complete = TRUE,
                   sort.by = c("incl", "n"))
TT_y


# We can produce the conservative solution:
  
sol_yc <- minimize(TT_y, 
                   details = TRUE)
sol_yc

# and the most parsimonious solution: 
 
sol_yp <- minimize(TT_y,  
                   details = TRUE, 
                   include = "?")
sol_yp

# let's check the simplifying assumptions that have been made

SA <- sol_yp$SA
SA

# we can plot the most parsimonious solution

pimplot(data = S,
            results = sol_yp,
            outcome = "EXPORT")


# and the intermediate solution: 

sol_yi <- minimize(TT_y, 
                   details = TRUE, 
                   include = "?",
                   dir.exp = c(1,1,1,1,1,1))
sol_yi

# let's check the easy counterfactuals that have been made

EC <- sol_yi$i.sol$C1P1$EC
EC

# we can plot the intermediate solution

pimplot(data = S,
            results = sol_yi,
            outcome = "EXPORT")

# There is also the possibility for 'conjunctural directional expectations
# Let's say we have the expectation that EMP*BARGAIN is good for the outcome
# plus MA alone and STOCK alone, but we have no expecation regarding 
# UNI or OCCUP.


sol_yiconj <- minimize(TT_y, 
                   details = TRUE, 
                   include = "?",
                   dir.exp = "EMP*BARGAIN, MA, STOCK")
sol_yiconj

# let's check the easy counterfactuals that have been made

ECconj <- sol_yiconj$i.solC1P1$EC
ECconj



##### ###
### ESA  ====
#### ###

####### ###
## ISSUE 1: ASSUMPTIONS CONTRADICTING STATEMENT OF NECESSITY ####
####### ###


# Does any of the simplifying assumptions contradict the statement of necessity?  

# Remember, we accepted the necessity claim STOCK <- EXPORT

SUIN_y

#If STOCK <- EXPORT, then ~STOCK -> ~EXPORT

# Hence, no logical remainders implying ~STOCK can be used for implifying 
#assumptions.  
# Let's check the simplifying assumptions for the most parsimonious solution

sol_yp$SA

# There are plenty of simplifying assumption containing STOCK = 0

# Let's tell the software not to use these rows in the logical minimization 
# (we set them to OUT=0) by using the esa function in the SetMethods package:
  
TT_esa <- esa(TT_y, 
              nec_cond = c("STOCK"))
TT_esa
?esa
#We can also do it manually, using various functions in the QCA package:

srows <- findRows("stock", 
                  TT_y, 
                  remainders = TRUE)
srows



# We rerun the analysis of sufficiency, producing the ENHANCED most parsimonious solution

sol_yep <- minimize(TT_esa, 
                    include = "?", 
                    details = TRUE, 
                    show.cases = TRUE)
sol_yep 

# or by excluding the rows identified with command findRows

sol_yptest <- minimize(TT_y,  
                       details = TRUE, 
                       include = "?",
                       exclude = srows, 
                       show.cases = TRUE)
sol_yptest


# Notice that both procedures produce the same solution formula
# sol_yptest = sol_yep
# However, with the esa function, the case labels get screwed up in the solution object
# We are working on this as the esa function is more handy than the more cumbersome procedure
# via arguments findRows and exclude.
# IMPORTANT: case labels are only screwed up in the output of the minimize function
# When using other functions (pimplot, mmr etc.) everything is fine

#The most parsimonious solution is 'ambiguous'. Check the simplifying assumptions 
#made on each of them

sol_yep$SA$M1

sol_yep$SA$M2

# Slightly different assumptions are made for models M1 and M2, respectively
# None of them, though, contradicts our claim of necessity (STOCK <- EXPORT)
# THat is, no simplifying assumption contains STOCK = 0


####### ###
## ADDITIONAL ISSUE: SIMULTANEOUS SUBSET RELATIONS ####
####### ###

# Remember that with fuzzy sets it can happen that one and the same 
# truth table row passes the consistency threshold for both outcome Y and ~Y.
# Such rows will then be included into the minimization for both outcomes,
# leading to an overlap between the solution formulas for both outcomes.
# THis must be avoided

# Strictly speaking, simultaneous subset relations are not part of ESA because the 
# latter is about the treatment of logical remainders whereas the former are about 
# empirically observed truth table rows. We nevertheless can use the esa function to 
# tackle and resolve the problem of simultaneous subset relations because, in essence,
# they resemble the problem of contradictory assumptions, i.e. the inclusion of 
# one and the same truth table row in the analysis of outcome Y and ~Y, respectively.


##### ###
#### Analysis SUFFICIENCY for ~Y ####
##### ###

TT_ny <- truthTable(S, outcome = "EXPORT", 
                    neg.out = TRUE,
                    conditions =c("EMP","BARGAIN","UNI","OCCUP","STOCK", "MA"),
                    incl.cut = .91,
                    complete = TRUE,
                    PRI = TRUE,
                    sort.by = c("incl", "n"))
TT_ny


#Produce the most parsimonious solution

sol_nyp <- minimize(TT_ny, 
                    include = "?", 
                    details = TRUE, 
                    show.cases = TRUE)
sol_nyp


# now check if one or more rows are included into the minimization for both
# outcome Y and ~Y
# We use the intersect command 

SSR<-intersect(rownames(TT_esa$tt)[TT_esa$tt$OUT==1],rownames(TT_ny$tt)[TT_ny$tt$OUT==1])
SSR

# Have a look at truth table row 29. It passes the raw consistency threshold for Y 
# and ~Y. One warning sign is its low PRI score for outcome Y.  
# Note that the row numer must be put in inverted comma because it is not treated 
# as a number but as text:

TT_esa$tt['29', ]

TT_ny$tt['29', ]

# Let's inspect it # with an xy plot.  
  
# For outcome:
pimplot(data = S, 
        results = sol_yep, 
        outcome = "EXPORT", 
        ttrows = "29")

#For negation of the outcome:
pimplot(data = S, 
        results = sol_nyp, 
        outcome = "EXPORT", 
        ttrows = "29",
        neg.out = TRUE) 

#We see that only one case is more in than out of this row. This case is a TLC for 
#the analysis of Y, but not for the analysis of ~Y. For outcome Y, this one case 
#is actually a deviant case consistency. We therefore do not want to include row 29
#into the logical minimization for outcome Y. Since row 29 has the lowest consistency 
#score of all rows included in the minimization, we could exclude it  by simply 
#raising the consistency cutoff to 0.91.Another way, which will be needed for 
#other purposes as well, is to recode the outcome value of the specific truth table 
#row from 1 to 0.

#We can exclude it with the esa function:

TT_esa29 <- esa(oldtt = TT_y, 
                nec_cond = "STOCK", 
                contrad_rows = "29")
TT_esa29


sol_y29 <- minimize(TT_esa29, 
                    include = "?", 
                    details = TRUE)
sol_y29



#We can also do it manually, using the excluce argument in the minimize function:


sol_yptest2 <- minimize(TT_y,  
                        details = TRUE, 
                       include = "?",
                       exclude = c(srows, '29'),
                       show.cases = FALSE)
sol_yptest2

# Again, both procedures lead to the same result



######## ###
### ISSUE 2: CONTRADICTORY SIMPLIFYING ASSUMPTIONS ####
######## ###

#Let's check if the simplifying assumptions for the most parsimonious solutions for
#Y and ~Y overlap. Put differently, let's check if we are making contradictory 
#simplifying assumptions (CSA).

CSA <- intersect(rownames(sol_nyp$SA$M1), rownames(sol_y29$SA$M1))
CSA

sol_nyp$SA$M1[CSA, ]

sol_y29$SA$M1[CSA, ]

# Remainder rows 35 and 51 are contradictory simplifying asummptions.Make them 
# into 0s for the analysis of outcome Y (we could also exclude them from the analysis 
# of outcome ~Y)

# We can again exclude them by just using the esa function:

TT_esa29CSA <- esa(TT_y, 
                   nec_cond = "STOCK", 
                   contrad_rows = c("29", CSA))
TT_esa29CSA

# Also remainder rows 35 and 51 are no coded OUT = 0

sol_yaux <- minimize(TT_esa29CSA, 
                     include = "?", 
                     details = TRUE, 
                     show.cases = FALSE, 
                     use.tilde = TRUE)
sol_yaux


# As before, instead of the esa function (package SetMethods), we can use 
# the exclude argument in the minimize function (package QCA).


sol_yptest3 <- minimize(TT_y,  
                        details = TRUE, 
                        include = "?",
                        exclude = c(srows, '29', CSA),
                        show.cases = FALSE)
sol_yptest3


# Both ways lead ot the same result. We see extreme model ambiguity
# There are more than 15 models 


########## ###
### ISSUE 3: Impossible Assumptions ####
########## ###


# For the sake of the argument, let's claim that out of substantive reasons, it is 
# impossible to combine the absence of employment protection (~EMP) with the absence of 
# university training (~UNI). Here is the code for avoiding untenable assumptions on any 
# logical remainder that contains the combination of these two conditions (~EMP*~UNI):

TT_esa <- esa(TT_y, 
              nec_cond = "STOCK", 
              contrad_rows = c("29", CSA), 
              untenable_LR = "~EMP*~UNI")
TT_esa

sol_yx <- minimize(TT_esa, 
                   include = "?", 
                   details = TRUE, 
                   show.cases = TRUE, 
                   all.sol = TRUE, 
                   use.tilde = TRUE)
sol_yx


# And again also with the exclude argument in the minimize function


untenab <- findRows("~EMP*~UNI", 
                    obj = TT_y, 
                    remainders = TRUE)
untenab

sol_yptest3 <- minimize(TT_y,  
                        details = TRUE, 
                        include = "?",
                        exclude = c(srows, '29', CSA, untenab),
                        show.cases = TRUE)
sol_yptest3

# Same results, model ambiguity has disappeared, case labels are ok with
# the second procedure (exclude argument0 but not the first (esa function)

