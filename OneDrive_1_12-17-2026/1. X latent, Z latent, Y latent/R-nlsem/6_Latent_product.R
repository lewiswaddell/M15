

#-------------------------------------------------------------------------------
# Contents
#-------------------------------------------------------------------------------

# Code conducts latent moderation analysis with the latent product method

# Note: Web Appendix N compares the R-nlsem latent product implementation with that of Mplus

#-------------------------------------------------------------------------------
# Load packages & prepare R
#-------------------------------------------------------------------------------

suppressPackageStartupMessages(library(rstudioapi))      # Change working directory
suppressPackageStartupMessages(library(nlsem))           # Latent product method

rm(list=ls())                                            # Clear workspace
options(scipen=999)                                      # Avoid scientific notation
setwd(dirname(getActiveDocumentContext()$path))          # Set directory to where this code is saved

#-------------------------------------------------------------------------------
# Open data
#-------------------------------------------------------------------------------

data = read.csv(file = "data.csv")

#-------------------------------------------------------------------------------
# Conduct latent moderation analysis with the latent product method
#-------------------------------------------------------------------------------

# Relabel data: nlsem requires indicators of predictors labeled 'x' outcomes labeled 'y'
colnames(data) = c("x1", "x2", "x3", "x4", "x5", "x6", "y1", "y2", "y3") # z1-z3 become x4-x6

# Specify the model
model <- specify_sem(num.x = 6,                    # number of indicators for predictors
                     num.y = 3,                    # number of indicators for outcome
                     num.xi = 2,                   # number of latent predictors (their covariance is freely estimated by default)
                     num.eta = 1,                  # number of latent outcomes
                     xi = "x1-x3,x4-x6",           # measurement models of X and Z: x1-x3 load on a first latent variable, x4-x6 on a second
                     eta = "y1-y3",                # measurement model of Y: y1-y3 load on a latent variable; all measurement models are identified by fixing a loading for each factor to one (default)
                     interaction = "eta1~xi1:xi2") # latent product
 
# Generate starting values
set.seed(12345)  # set seed
start <- runif(count_free_parameters(model)) # generate starting values

# Fit the model
fit  <- em(model = model,    # model
           data = data,      # data
           start = start,    # starting values
           qml = FALSE,      # FALSE for LMS (default; see Klein & Moosbrugger 2000), TRUE for QML (see Klein & Muthen 2007)
           verbose = TRUE,   # print output during estimation
           m = 16)           # number of mixture components (see Klein & Moosbrugger 2000, p. 465)

# Print results
summary(fit) 

# Notes on labeling of coefficients:
#   Gamma1 and Gamma2 are main effects 
#   Omega3 is moderation effect
#   See Klein and Moosbrugger (2000) and Umbach et al. (2017) for details

#-------------------------------------------------------------------------------
# End of code
#-------------------------------------------------------------------------------

