

#-------------------------------------------------------------------------------
# Contents
#-------------------------------------------------------------------------------

# Code conducts latent moderation analysis with the factor scores method

# Step 1: Estimate factor scores
# Step 2: Estimate the moderation effect based on the factor scores

#-------------------------------------------------------------------------------
# Load packages & prepare R
#-------------------------------------------------------------------------------

suppressPackageStartupMessages(library(rstudioapi))      # Change working directory
suppressPackageStartupMessages(library(lavaan))          # Estimate SEMs

rm(list=ls())                                            # Clear workspace
options(scipen=999)                                      # Avoid scientific notation
setwd(dirname(getActiveDocumentContext()$path))          # Set directory to where this code is saved

#-------------------------------------------------------------------------------
# Read data
#-------------------------------------------------------------------------------

data = read.csv(file = "data.csv")
data |> head()
#-------------------------------------------------------------------------------
# Step 1: Estimate factor scores
#-------------------------------------------------------------------------------

# Notes: 
#
# 1. The recommended factor scores method uses blockwise factor analyses and estimates:
#    (a) A confirmatory factor analysis (1-CFA) for the latent predictor (X)
#    (b) A separate confirmatory factor analysis (1-CFA) for the latent outcome (Y)
#
# 2. The recommended factor scores method estimates:
#    (a) Regression factor scores for the latent predictor (X)
#    (b) Bartlett factor scores for the latent outcome (Y)
#
#    The code implements this to conduct latent moderation analysis, but note that:
#
# 3. Correlations between factor scores can not be interpreted as correlations 
#    between true scores, and estimated standardized coefficients and the 
#    coefficient of determination do not correspond to their true values
#
# See "Method 4: Factor scores" in the main text and Web Appendix C for details
# See Devlieger et al. (2016) and Skrondal & Laake (2001) for background

# Specify measurement model of X (1-CFA)
model.measurement.X <- '                   
                        X =~ x1 + x2 + x3   # measurement model of X (see Equation (2) in the main text)
                        '                   

# Fit measurement model of X 
fit.measurement.X <- cfa(model = model.measurement.X, # model
                          data = data,                # data
                          std.lv = FALSE)             # identify latent variable by fixing a loading to one
summary(fit.measurement.X) # print results

# Estimate regression factor scores of X
factorscores.X <- lavPredict(object = fit.measurement.X,  # fitted measurement model of X a
                             type = "lv",                 # estimate factor scores
                             method = "regression")       # regression factor scores (see Equation (11) in the main text)
data = cbind(data, factorscores.X)                        # add regression factor scores of X to the data
data$XZ = data$X*data$Z                                   # product of X (regression factor scores) and Z (manifest and mean-centered in data generation)

# Specify measurement model of Y (1-CFA)
model.measurement.Y <- '
                       Y =~ y1 + y2 + y3 # measurement model of Y (see Equation (2) in the main text)
                       '
# Fit measurement model of Y
fit.measurement.Y <- cfa(model = model.measurement.Y,
                         data = data,                
                         std.lv = FALSE)
summary(fit.measurement.Y) # print results

# Estimate Bartlett factor scores of Y 
factorscores.Y <- lavPredict(object = fit.measurement.Y,
                             type = "lv",
                             method = "Bartlett") # Bartlett factor scores (see Equation (10) in the main text)
data = data.frame(data, Y = factorscores.Y)       # add Bartlett factor scores of Y to the data

#-------------------------------------------------------------------------------
# Step 2: Estimate the moderation effect based on the factor scores
#-------------------------------------------------------------------------------

# Option 1: Use a linear regression of Y on X, Z and XZ
fit.lm = lm(Y ~ X + Z + XZ, data = data) # specify and fit model (see Equation (9) in the main text)
summary(fit.lm)                          # print results

# Option 2: Use a path-analysis of Y on X, Z and XZ
model = 'Y ~ X + Z + XZ'                     # specify model (see Equation (9) in the main text)
fit.lavaan = sem(model = model, data = data) # fit model
summary(fit.lavaan)                          # print results

#-------------------------------------------------------------------------------
# End of code
#-------------------------------------------------------------------------------

