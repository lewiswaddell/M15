

#-------------------------------------------------------------------------------
# Contents
#-------------------------------------------------------------------------------

# Code conducts latent moderation analysis with the corrected means method

# Step 1: Compute unweighted means of the indicators
# Step 2: Estimate the moderation effect based on the means, correcting for unreliability

#-------------------------------------------------------------------------------
# Load packages & prepare R
#-------------------------------------------------------------------------------

suppressPackageStartupMessages(library(rstudioapi))      # Change working directory
suppressPackageStartupMessages(library(lavaan))          # Estimate SEMs
suppressPackageStartupMessages(library(psych))           # Estimate Cronbach's alpha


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

# Take mean
data$X = (data$x1+data$x2+data$x3)/3 # take the mean of X-indicators

# Mean-center and create product term
data$X = scale(data$X, center = TRUE, scale = FALSE) # mean-center X
data$XZ = data$X*data$Z # product of X (mean-centered) and Z (mean-centered in data generation)

# Estimate reliabilities (assume Cronbach's alpha)
rrY = 1 # Y is manifest
rrX = alpha(cbind(data$x1, data$x2, data$x3))$total$raw_alpha
rrZ = 1 # Z is manifest

# Calculate reliability of XZ (see Equation (6) in the main text)
rrXZ = ((rrX*rrZ)+cor(data$X, data$Z)^2)/(1+cor(data$X, data$Z)^2)

#-------------------------------------------------------------------------------
# Step 2: Estimate the moderation effect based on the means, correcting for unreliability
#-------------------------------------------------------------------------------

# Specify model
model <- sprintf('
                 FX =~ 1*X           # the mean of X-indicators loads on factor FX with loading fixed to 1
                 X ~~ %f*X           # measurement error variance of X is fixed; "percentage f" is a placeholder, to be filled below
                
                 FXZ =~ 1*XZ         # analogous for XZ
                 XZ ~~ %f*XZ
                 
                 FX ~~ Z             # covariance of FX with Z
                 Z ~~ FXZ            # covariance of FXZ with Z
                                     # covariance of FX with FXZ is estimated by default
                 
                 Y ~ FX + Z + FXZ    # regression of FY on FX, Z and FXZ (see Equation (1) in the main text)
                 ',                          # placeholders are filled here
                    (1 - rrX)*var(data$X),   # measurement error variance of Y is fixed to (1 - reliabilityY)*VAR[Y]
                    (1 - rrXZ)*var(data$XZ)) # analogous for XZ

# Fit model
fit = sem(model = model, data = data)

# Print results
summary(fit)

#-------------------------------------------------------------------------------
# End of code
#-------------------------------------------------------------------------------

