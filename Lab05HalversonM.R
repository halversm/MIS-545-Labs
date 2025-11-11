# Molly Halverson
# MIS 545
# Lab05HalversonM.R
# This code analyzes a dataset of Indonesian Rice Farms to predict Farm 
# Ownership. It splits the data into 75% training and 25% testing sets. Two 
# decision tree models with different complexity parameters are trained and 
# evaluated for performance accuracy using confusion matrices.

# Set Working Directory ---------------------------------------------------
setwd("/Users/mollyhalverson/Desktop/Masters/MIS 545/labs/Lab05")

# Install Packages --------------------------------------------------------
#install.packages("tidyverse")
#install.packages("rpart.plot")

# Load Libraries ----------------------------------------------------------
library(tidyverse)
library(rpart)
library(rpart.plot)

# Import CSV --------------------------------------------------------------
riceFarms <- read_csv("IndonesianRiceFarms.csv",
                      col_types = "fnniinf")

# Display sedanSize in Console ------------------------------------------
print(riceFarms)
str(riceFarms)
summary(riceFarms)

# Split into Testing and Training Data Sets 75/25 -------------------------
set.seed(370)
sampleSet <- sample(nrow(riceFarms),
                    round(nrow(riceFarms)* 0.75),
                    replace = FALSE)
riceFarmsTraining <- riceFarms[sampleSet, ]

riceFarmsTesting <- riceFarms[-sampleSet, ]

# Generate Decision Tree Model --------------------------------------------
riceFarmsDecisionTreeModel <- rpart(formula = FarmOwnership ~ .,
                                    method = "class",
                                    cp = 0.01,
                                    data = riceFarmsTraining)

# Display Decision Tree Visualization -------------------------------------
rpart.plot(riceFarmsDecisionTreeModel)

# Predict Classes for Each Record in Testing Dataset ----------------------
riceFarmsPrediction <- predict(riceFarmsDecisionTreeModel,
                               riceFarmsTesting,
                               type = "class")

# Display riceFarmsPrediction ---------------------------------------------
print(riceFarmsPrediction)

# Evaluate Model Using Confusion Matrix -----------------------------------
riceFarmsConfusionMatrix <-table(riceFarmsTesting$FarmOwnership,
                                 riceFarmsPrediction)

# Display Confusion Matrix ------------------------------------------------
print(riceFarmsConfusionMatrix)

# Calculate Model Predictive Accuracy -------------------------------------
predictiveAccuracy <- sum(diag(riceFarmsConfusionMatrix)) /
  nrow(riceFarmsTesting)

# Display the Predictive Accuracy -----------------------------------------
print(predictiveAccuracy)


# Generate New Decision Tree Model using 0.007 ----------------------------
riceFarmsDecisionTreeModel <- rpart(formula = FarmOwnership ~ .,
                                    method = "class",
                                    cp = 0.007,
                                    data = riceFarmsTraining)

# Display New Decision Tree Visualization ---------------------------------
rpart.plot(riceFarmsDecisionTreeModel)

# Calculate Predictive Accuracy -------------------------------------------
riceFarmsPrediction <- predict(riceFarmsDecisionTreeModel,
                               riceFarmsTesting,
                               type = "class")

riceFarmsConfusionMatrix <-table(riceFarmsTesting$FarmOwnership,
                                 riceFarmsPrediction)

predictiveAccuracy <- sum(diag(riceFarmsConfusionMatrix)) /
  nrow(riceFarmsTesting)

print(predictiveAccuracy)