# Molly Halverson
# MIS 545
# Lab06HalversonM.R
# This code analyzes a dataset of Fishing Charters to predict whether a fishing 
# charter boat was booked. It scales the AnnualIncome and CatchRate features, 
# splits the data into 75% training and 25% testing sets, trains the neural 
# network model, generates predictions, and it's  evaluated for performance 
# accuracy using confusion matrices.

# Set Working Directory ---------------------------------------------------
setwd("/Users/mollyhalverson/Desktop/Masters/MIS 545/labs/Lab06")

# Install Packages --------------------------------------------------------
#install.packages("tidyverse")
#install.packages("neuralnet")

# Load Libraries ----------------------------------------------------------
library(tidyverse)
library(neuralnet)

# Import CSV --------------------------------------------------------------
fishingCharter <- read_csv("FishingCharter.csv",
                      col_types = "lnn")

# Display fishingCharter in Console ------------------------------------------
print(fishingCharter)
str(fishingCharter)
summary(fishingCharter)

# Scale AnnualIncome and CatchRate features -------------------------------
fishingCharter <- fishingCharter %>%
  mutate(AnnualIncomeScaled = (AnnualIncome - min(AnnualIncome)) /
           (max(AnnualIncome) - min(AnnualIncome)))

fishingCharter <- fishingCharter %>%
  mutate(CatchRateScaled = (CatchRate - min(CatchRate)) / 
           (max(CatchRate) - min(CatchRate)))

# Randomly split into testing and training using 75/25% split -------------
set.seed(591)

# Create vector of 75% randomly sampled rows from original dataset
sampleSet <- sample(nrow(fishingCharter), 
                    round(nrow(fishingCharter) * 0.75), 
                    replace = FALSE)

# Put record from 75% sample into fishingCharterTraining
fishingCharterTraining <- fishingCharter[sampleSet, ]

# Put all other records (25%) into fishingCharterTesting
fishingCharterTesting <- fishingCharter[-sampleSet, ]

# Generate Neural Network -------------------------------------------------
fishingCharterNeuralNet <- neuralnet(
  formula = CharteredBoat ~ AnnualIncomeScaled + CatchRateScaled,
  data = fishingCharterTraining,
  
  # 3 hidden layers with 3 neurons in each layer
  hidden = c(3, 3, 3),
  act.fct = "logistic",
  linear.output = FALSE)

# Display neural network results ------------------------------------------
print(fishingCharterNeuralNet$result.matrix)

# Visualize neural network ------------------------------------------------
plot(fishingCharterNeuralNet)

# Use fishingCharterNeuralNet to generate probabilities -------------------
fishingCharterProbability <- compute(fishingCharterNeuralNet,
                                     fishingCharterTesting)

# Display probabilities from testing dataset ------------------------------
print(fishingCharterProbability$net.result)

# Convert probability predictions into 0/1 predictions --------------------
fishingCharterPrediction <-
  ifelse(fishingCharterProbability$net.result > 0.5, 1, 0)

# Display predictions on console ------------------------------------------
print(fishingCharterPrediction)

# Evaluate using confusion matrix -----------------------------------------
fishingCharterConfusionMatrix <- table(fishingCharterTesting$CharteredBoat,
                                       fishingCharterPrediction)

# Display confusion matrix on console -------------------------------------
print(fishingCharterConfusionMatrix)

# Calculate predictive accuracy for model ---------------------------------
predictiveAccuracy <- sum(diag(fishingCharterConfusionMatrix)) /
  nrow(fishingCharterTesting)

# Display predictive accuracy on console ----------------------------------
print(predictiveAccuracy)


