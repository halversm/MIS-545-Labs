# Molly Halverson
# MIS 545
# Lab04HalversonM.R
# This code processes a dataset containing information about sedans, including 
# various features and the target variable, sedan size. It begins by importing 
# the data from a CSV file and removing the non-numeric "MakeModel" feature. 
# The code then separates the data into numerical and categorical subsets and 
# visualizes the distributions of numeric variables using histograms created 
# with ggplot2. Afterward, it splits the data into training (75%) and testing 
# (25%) sets. A k-nearest neighbors (k-NN) model is then trained to predict 
# sedan size, and the model's performance is evaluated across different values 
# of k to determine the optimal choice based on predictive accuracy.

# Set Working Directory ---------------------------------------------------
setwd("/Users/mollyhalverson/Desktop/Masters/MIS 545/labs/Lab04")

# Install Packages --------------------------------------------------------
#install.packages("tidyverse")
#install.packages("dplyr")
install.packages("corrplot")
install.packages("class")

# Load Libraries ----------------------------------------------------------
library(tidyverse)
library(dplyr)
library(corrplot)
library(class)


# Import CSV --------------------------------------------------------------
sedanSize <- read_csv("SedanSize.csv",
                        col_types = "cfnii")

# Display sedanSize in Console ------------------------------------------
print(sedanSize)
str(sedanSize)
summary(sedanSize)

# Remove MakeModel Feature ------------------------------------------------
sedanSize <- sedanSize %>% select(-MakeModel)

print(sedanSize)

# Separate Tibble into Two ------------------------------------------------
sedanSizeLabels <- sedanSize %>% select(SedanSize)
sedanSize <- sedanSize %>% select(-SedanSize)

# Display All Histograms --------------------------------------------------
displayAllHistograms <- function(tibbleDataset) {
  tibbleDataset %>%
    keep(is.numeric) %>%
    gather() %>%
    ggplot() + geom_histogram(mapping = aes(x = value, fill = key),
                              color = "black") + 
    facet_wrap (~ key, scales = "free") + 
    theme_minimal ()
}

displayAllHistograms(sedanSize)

# Split into Testing and Training Data Sets 75/25 -------------------------
set.seed(517)
sampleSet <- sample(nrow(sedanSize),
                            round(nrow(sedanSize)* 0.75),
                            replace = FALSE)
sedanSizeTraining <- sedanSize[sampleSet, ]
sedanSizeTrainingLabels <- sedanSizeLabels[sampleSet, ]

sedanSizeTesting <- sedanSize[-sampleSet, ]
sedanSizeTestingLabels <- sedanSizeLabels[-sampleSet, ]

# K-Nearest Neighbor Model ------------------------------------------------
sedanSizePrediction <- knn(train = sedanSizeTraining,
                           test = sedanSizeTesting,
                           cl = sedanSizeTrainingLabels$SedanSize,
                           k = 7)

# Display Predictions from Testing Dataset on Console ---------------------
print(sedanSizePrediction)

# Display Summary of the Predictions from Testing Dataset -----------------
print(summary(sedanSizePrediction))

# Evaluate Model Using Confusion Matrix -----------------------------------
sedanSizeConfusionMatrix <- table(sedanSizeTestingLabels$SedanSize,
                                  sedanSizePrediction)

# Display Confusion Matrix ------------------------------------------------
print(sedanSizeConfusionMatrix)

# Calculate Model Predictive Accuracy -------------------------------------
predictiveAccuracy <- sum(diag(sedanSizeConfusionMatrix)) /
  nrow(sedanSizeTesting)
print(predictiveAccuracy)

# Create Matrix of k-values with Predictive Accuracy ----------------------
kValueMatrix <- matrix(data = NA,
                       nrow = 0,
                       ncol = 2)

# Assign Column Names to Matrix -------------------------------------------
colnames(kValueMatrix) <- c("k value", "Predictive Accuracy")

# Loop Through with Different Values of K to Determine Best Fitting --------
for (kValue in 1:nrow(sedanSizeTraining)) {
  if(kValue %% 2 != 0) {
    # Generate the Model
    sedanSizePrediction <- knn(train = sedanSizeTraining,
                               test = sedanSizeTesting,
                               cl = sedanSizeTrainingLabels$SedanSize,
                               k = kValue)
    
    # Generate Confusion Matrix
    sedanSizeConfusionMatrix <- table(sedanSizeTestingLabels$SedanSize,
                                      sedanSizePrediction)
    
    # Calculate Predictive Accuracy
    predictiveAccuracy <- sum(diag(sedanSizeConfusionMatrix)) /
      nrow(sedanSizeTesting)
    
    # Add Nnew Row to kValueMat
    kValueMatrix <- rbind(kValueMatrix, c(kValue, predictiveAccuracy))
  }
}

# Display and View kValueMatrix 
print(kValueMatrix)
