

#-------------------------------------------------------------------------------
# Contents
#-------------------------------------------------------------------------------

# Code conducts latent moderation analysis with the means method

# Step 1: Compute unweighted means of the indicators
# Step 2: Estimate the moderation effect based on the means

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

#-------------------------------------------------------------------------------
# Step 1: Compute unweighted means of the indicators
#-------------------------------------------------------------------------------

# Take means
data$Y = (data$y1+data$y2+data$y3)/3 # take the mean of Y-indicators
data$X = (data$x1+data$x2+data$x3)/3 # take the mean of X-indicators
data$Z = (data$z1+data$z2+data$z3)/3 # take the mean of Z-indicators

# Mean-center
data$X = scale(data$X, center = TRUE, scale = FALSE) # mean-center X
data$Z = scale(data$Z, center = TRUE, scale = FALSE) # mean-center Z

# Compute product term
data$XZ = data$X*data$Z # product of mean-centered X and Z

#-------------------------------------------------------------------------------
# Step 2: Estimate the moderation effect based on the means
#-------------------------------------------------------------------------------

# Option 1: Use a linear regression of Y on X, Z and XZ
fit.lm = lm(Y ~ X + Z + XZ, data = data) # specify and fit model (see Equation (8) in the main text)
summary(fit.lm)                          # print results

# Option 2: Use a path-analysis of Y on X, Z and XZ
model = 'Y ~ X + Z + XZ'                     # specify model (see Equation (8) in the main text)
fit.lavaan = sem(model = model, data = data) # fit model
summary(fit.lavaan)                          # print results

#-------------------------------------------------------------------------------
# End of code
#-------------------------------------------------------------------------------

