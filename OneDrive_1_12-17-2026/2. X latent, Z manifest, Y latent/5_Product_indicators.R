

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

# Mean-center the indicators (Z is mean-centered in data generation)
data$y1 = scale(data$y1, center = T, scale = F)
data$y2 = scale(data$y2, center = T, scale = F)
data$y3 = scale(data$y3, center = T, scale = F)
data$x1 = scale(data$x1, center = T, scale = F)
data$x2 = scale(data$x2, center = T, scale = F)
data$x3 = scale(data$x3, center = T, scale = F)

# Create product terms and mean-center again (double mean-centering; see Lin et al. 2010) 
data$x1.Z = scale(data$x1 * data$Z, center = T, scale = F)
data$x2.Z = scale(data$x2 * data$Z, center = T, scale = F)
data$x3.Z = scale(data$x3 * data$Z, center = T, scale = F)

#-------------------------------------------------------------------------------
# Step 2: Estimate the moderation effect based on the product indicators
#-------------------------------------------------------------------------------

# Specify the model
model <- '
         Y =~ y1 + y2 + y3           # measurement models of Y, X and XZ
         X =~ x1 + x2 + x3           # see Equation (2) in the main text
         XZ =~ x1.Z + x2.Z + x3.Z    # identified by fixing a loading for each factor to one (default)
        
         X ~~ Z                      # covariance between X and Z
         Z ~~ XZ                     # covariance between Z and XZ
                                     # covariance between X and XZ is estimated by default
        
         Y ~ X + Z + XZ              # regression of Y on X, Z and XZ (see Equation (1) in the main text)
         ' 
# Fit the model
fit <- sem(model = model,     # model
           data = data,       # data
           meanstructure = F) # do not estimate a mean structure (see Marsh et al. 2004 and Lin et al. 2010)

# Print results
summary(fit)

#-------------------------------------------------------------------------------
# End of code
#-------------------------------------------------------------------------------

