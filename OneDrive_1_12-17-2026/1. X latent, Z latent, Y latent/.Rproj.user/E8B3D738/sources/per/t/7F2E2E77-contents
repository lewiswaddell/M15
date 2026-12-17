

#-------------------------------------------------------------------------------
# Contents
#-------------------------------------------------------------------------------

# Code conducts latent moderation analysis with the multi-group method

# Step 1: Obtain groups based on a discretized Z
# Step 2: Estimate the moderation effect based on separate analyses for each group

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
# Step 1: Obtain groups based on a discretized Z
#-------------------------------------------------------------------------------

# Take mean of Z-indicators
data$Z = (data$z1+data$z2+data$z3)/3

# Create grouping variable G from the mean of Z-indicators
data$G = NA                        # create a new variable 'G'
data$G[data$Z < mean(data$Z)] = -1 # discretize the mean of Z-indicators
data$G[data$Z >= mean(data$Z)] = 1 # here: use a mean-split

#-------------------------------------------------------------------------------
# Step 2: Estimate the moderation effect based on separate analyses for each group
#-------------------------------------------------------------------------------

# Specify baseline model with group-invariant effect of X on Y (moderation effect fixed to zero)
model0 <- '
          Y =~ y1 + y2 + y3      # measurement models of Y and X (see Equation (2) in the main text)
          X =~ x1 + x2 + x3      # identified by fixing a loading for each factor to one, see below
            
          y1 ~ c(0,0)*1            # mean of y1, fixed to zero for identification
            
          Y ~ c(a1, a2)*1          # intercept of Y freely estimated for each group
          
          Y ~ c(b3.1, b3.1)*X    # regression of Y on X (see Equation (7) in the main text)
                                 # restricted to be equal across groups (i.e., moderation effect fixed to zero)
          b1 := b3.1             # main effect of X on Y
          b2 := (a2 - a1) / 2    # main effect of Z on Y
          b3 := (b3.1-b3.1)/2    # moderation effect of XZ on Y (fixed to zero)
          '

# Specify target model with group-varying effect of X on Y (freely estimated moderation effect)
model1 <- '
          Y =~ y1 + y2 + y3     
          X =~ x1 + x2 + x3      
          
          y1 ~ c(0,0)*1           
          
          Y ~ c(a1, a2)*1         
            
          Y ~ c(b3.1, b3.2)*X    # regression of Y on X now varying across groups
                                 
          b1 := (b3.1 + b3.2)/2 
          b2 := (a2 - a1) / 2    
          b3 := (b3.2-b3.1)/2    # moderation effect of XZ on Y (freely estimated)
          '
          
# Estimate and inspect results of the baseline model
fit0 <- sem(model = model0, # model
            data = data,    # data
            group = "G",    # grouping variable
            group.equal = c("loadings", "residuals", "intercepts", "regressions"), # parts of the model invariant across groups
            group.label = c(-1,1), # group labels
            std.lv = FALSE) # identification by fixing a loading for each factor to one

summary(fit0, fit=T)               # print results

# Estimate and inspect results of the target model
fit1 <- sem(model = model1,
            data = data,
            group = "G",
            group.equal = c("loadings", "residuals", "intercepts"),
            group.label = c(-1,1),
            std.lv = FALSE)

summary(fit1, fit=T)             

#  Chi-square(1) nested model test of moderation 
anova(fit0, fit1)

#-------------------------------------------------------------------------------
# End of code
#-------------------------------------------------------------------------------

