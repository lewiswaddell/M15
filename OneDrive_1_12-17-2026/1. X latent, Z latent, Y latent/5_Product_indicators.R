

#-------------------------------------------------------------------------------
# Contents
#-------------------------------------------------------------------------------

# Code conducts latent moderation analysis with the product indicators method

# Step 1: Compute product indicators
# Step 2: Estimate the moderation effect based on the product indicators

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
# Step 1: Compute product indicators
#-------------------------------------------------------------------------------

# Mean-center the indicators
data$y1 = scale(data$y1, center = T, scale = F)
data$y2 = scale(data$y2, center = T, scale = F)
data$y3 = scale(data$y3, center = T, scale = F)
data$x1 = scale(data$x1, center = T, scale = F)
data$x2 = scale(data$x2, center = T, scale = F)
data$x3 = scale(data$x3, center = T, scale = F)
data$z1 = scale(data$z1, center = T, scale = F)
data$z2 = scale(data$z2, center = T, scale = F)
data$z3 = scale(data$z3, center = T, scale = F)

# Create product terms (matched pairs; see Marsh et al. 2004) and mean-center again (double mean-centering; see Lin et al. 2010) 
data$x1.z1 = scale(data$x1 * data$z1, center = T, scale = F)
data$x2.z2 = scale(data$x2 * data$z2, center = T, scale = F)
data$x3.z3 = scale(data$x3 * data$z3, center = T, scale = F)

#-------------------------------------------------------------------------------
# Step 2: Estimate the moderation effect based on the product indicators
#-------------------------------------------------------------------------------

# Specify the model
model <- '
         Y =~ y1 + y2 + y3           # measurement models of Y, X, Z and XZ
         X =~ x1 + x2 + x3           # see Equation (2) in the main text
         Z =~ z1 + z2 + z3           # identified by fixing a loading for each factor to one
         XZ =~ x1.z1 + x2.z2 + x3.z3 
        
         Y ~ X + Z + XZ              # regression of Y on X, Z and XZ (see Equation (1) in the main text)
         '                           # covariances between X, Z and XZ are estimated by default
# Fit the model
fit <- sem(model = model,     # model
           data = data,       # data
           meanstructure = F) # do not estimate a mean structure (see Marsh et al. 2004 and Lin et al. 2010)

# Print results
summary(fit)

#-------------------------------------------------------------------------------
# End of code
#-------------------------------------------------------------------------------

