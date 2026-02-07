## Intermediate QCA - Antwerp
## Carsten Q. Schneider
## Nena Oana


############################################### ###
### Day 2: Theory Evaluation ----
################################################ ###

rm(list = ls())
library(QCA); library(SetMethods)

#Set Working Directory: 
#N.B.: Choose your own WD using the Files pane in R Studio!

# PC
# setwd("D:/My Documents/Dropbox/QCA/QCA Workshops/ECPR/BAMBERG/Bamberg_19/data")

# Carsten:
setwd("~/Dropbox/QCA/QCA Workshops/ECPR/Antwerp_19/Data")

# Nena
setwd("~/Desktop/Antwerp_Scripts/Day_2")

############
### Get data 
############

#	get Schneider et al. data

S <- read.csv("Schneider_etal_10_fs.csv", row.names = 1)

head(S)



#	-------------------------
#		(1)	SUFFICIENCY Y ----
#	-------------------------

TT_y <- truthTable(data =  S, 
                   outcome = "EXPORT",
                   conditions =c("EMP","BARGAIN","UNI","OCCUP","STOCK", "MA"),
                   incl.cut = .905,
                   complete = TRUE,
                   PRI = TRUE,
                   sort.by = c("incl", "n"))
TT_y

# produce the conservative solution

sol_yc <- minimize(input = TT_y, 
                   details = TRUE, 
                   use.tilde = TRUE)
sol_yc

#	produce the most parsimonious solution

sol_yp <- minimize(input = TT_y, 
                   include = "?", 
                   details = TRUE)
sol_yp

# simplifying assumptions
sol_yp$SA

# prime implicant chart
sol_yp$PIchart


#	-------------------------
#		(2)	THEORY EVALUATION
#	-------------------------


# Intersect theory with most parsimonious solution

TH <- theory.evaluation(theory = "BARGAIN+STOCK*~MA", 
                        empirics =  sol_yc, 
                        outcome = "EXPORT", 
                        sol = 1)
TH

# Obtain just the parameters of fit for each intersection
TH$fit


# Obtain just the names of cases for each intersection
TH$cases


# Obtain the membership of cases in the intersections between theory and empirics
TH_data <- theory.data(theory = "BARGAIN+STOCK*~MA", 
                        empirics =  sol_yc, 
                        outcome = "EXPORT", 
                        sol = 1)
TH_data


# obtain the Boolean expression for the intersections between theory and empirics
# and their negations

TH_expressions <- theory.intersections(theory = "BARGAIN+STOCK*~MA", 
                       empirics =  sol_yc, 
                       sol = 1,
                       use.tilde = FALSE)
TH_expressions
