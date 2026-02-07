library(tidyverse)
library(QCA)
library(SetMethods)
library(readxl)
library(here)

initial_calibration <- read_excel("initial calibration.xlsx",sheet = "calib1")

initial_calibration<- initial_calibration %>% filter (include == 1)

initial_calibration[,4:10]

initial_calibration$`Study ID` <- gsub("[, ]", "", initial_calibration$`Study ID`)

ids<-initial_calibration %>% distinct(`Study ID`) %>% pull()


studies <-read_excel("initial calibration.xlsx")

studies$`Study ID` <- gsub("[, ]", "", studies$`Study ID`)

studies <- studies %>% filter (`Study ID` %in% ids)

studies %>% 
  select(`Study ID`, Outcomes)

studies %>% 
  group_by(Outcomes) %>% 
  tally() %>% 
  arrange (-n) %>% 
  print (n=100)

studies <- studies %>% 
  mutate (include_calib = ifelse(str_detect(Outcomes,regex("first|Institutional|
                                                           Any ANC|Facility| 1| deliv")),
                                 "yes",
                                 "no"))

table(studies$include_calib)

studies %>% filter (include_calib == "yes") %>% select(`Study ID`,Outcomes)

##

glimpse(initial_calibration)
# decreasing calibration of height

Xplot(initial_calibration$`Outcome (% change)`, jitter = TRUE, cex = 0.8)


initial_calibration$out <- calibrate(initial_calibration$`Outcome (% change)`, type = "fuzzy",
                                     thresholds = "e=.05,c=.10,i=.25")

plot(initial_calibration$`Outcome (% change)`,initial_calibration$out)

Xplot(initial_calibration$`Indicators - calibrate`, jitter = TRUE, cex = 0.8)

initial_calibration$ind <- calibrate(initial_calibration$`Indicators - calibrate`, type = "crisp",
                 thresholds = 100)

plot(initial_calibration$`Indicators - calibrate`,initial_calibration$ind)

##
variable.names(initial_calibration)

initial_calibration <- initial_calibration %>% 
  mutate(Country = ifelse(Country=="Tanzania",
                          "United Republic of Tanzania",
                                             Country))

table(initial_calibration$Country)

##

variable.names(initial_calibration)


calib<-initial_calibration[,c(2,4,5,6,7,9,16,15)] %>% as.data.frame()

variable.names (calib)

glimpse(calib)

colnames(calib) <- c("id","TYPE","PURCH","HWPAY","BACK","TARGET","IND","OUT")

calib$id <- make.unique(as.character(calib$id), sep = "_")

calib <- calib  %>% column_to_rownames(var="id")

skew.check(calib[, 1:7])

round(QCAfit(calib[, 1:6], calib$OUT, names(calib[, 1:6]), necessity = TRUE),2)

conds <- c("TYPE","PURCH","HWPAY","BACK","TARGET","IND")


?superSubset

###
SUIN_y <- superSubset(data = calib, 
                      conditions = conds,
                      outcome = "OUT",
                      relation = "necessity",
                      incl.cut = 0.9,
                      cov.cut = 0.6,
                      ron.cut = 0.5,
                      depth = 1)

SUIN_y

pimplot(data = calib,
        outcome = "OUT",
        results = SUIN_y,
        necessity = TRUE)

SUIN_ny <- superSubset(data = calib, 
                       outcome = "~OUT",
                       relation = "necessity",
                       depth = 1,
                       incl.cut = 0.9)

SUIN_ny

#


##

TT_y <- truthTable(data = calib, 
                   outcome = "OUT",
                   conditions = conds, 
                   complete = T,
                   incl.cut = .9,
                   include="?",
                   details=T,
                   PRI = TRUE,
                   sort.by = c("incl", "n"))
TT_y

sol_yc <- minimize(TT_y, row.dom = TRUE, 
                   details = TRUE, show.cases=T)
sol_yc

# and the most parsimonious solution: 

sol_yp <- minimize(TT_y,  
                   details = TRUE)
sol_yp


# we can plot the most parsimonious solution

# and the intermediate solution: 

sol_yi <- minimize(TT_y, 
                   details = TRUE, 
                   include = "?",
                   dir.exp = c(1,1,1,1,1,0))

sol_yi

##

TT_nyPak <- truthTable(data = calib, 
                       outcome = "~OUT",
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

pimplot(data = calib,
        results = sol_nypPak,
        outcome = "~OUT")

# Produce the intermediate solution with the following 
# direcional expectations 0, 0, 0, 1, 0

sol_nyiPak <- minimize(TT_nyPak, 
                       details = TRUE, 
                       include = "?", 
                       dir.exp = c(1,1,1,1,1,0))
sol_nyiPak

# Check the easy counterfactuals 

sol_nyiPak$i.sol$C1P1$EC
sol_nyiPak$i.sol$C1P2$EC




# Check the simplifying assumptions

sol_nypPak$SA

# Check the easy counterfactuals 

sol_nyiPak$i.sol$C1P1$EC
sol_nyiPak$i.sol$C1P2$EC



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

