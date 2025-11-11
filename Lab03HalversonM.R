# Molly Halverson
# MIS 545
# Lab03HalversonM.R
# This code import and preprocesses amount of money spent at a zoo from a CSV. 
# It then displays all histograms of numeric variables using ggplot to visualize
# the distribution and identify patterns. Finally, the script uses corrplot to 
# visualize the correlation matrix to help the creation of the linear 
# regression model in order to understand relationships between VisitSpending,
# PartSize, and MilesFromZoo.


# Set Working Directory ---------------------------------------------------
setwd("/Users/mollyhalverson/Desktop/Masters/MIS 545/labs/Lab03")

# Install Packages --------------------------------------------------------
install.packages("tidyverse")
install.packages("dummies", repos = NULL, type = "source")
install.packages("corrplot")
install.packages("olsrr")

# Load Libraries ----------------------------------------------------------
library(tidyverse)
library(dummies)
library(corrplot)
library(olsrr)

# Import CSV --------------------------------------------------------------
zooSpending <- read_csv("ZooVisitSpending.csv",
                       col_types = "niil")

# Display zooSpending in Console ------------------------------------------
print(zooSpending)
str(zooSpending)
summary(zooSpending)

# Display all Histograms ------------------------------------------------------
displayAllHistograms <- function(tibbleDataset) {
  tibbleDataset %>%
    keep(is.numeric) %>%
    gather() %>%
    ggplot() + geom_histogram(mapping = aes(x = value, fill = key),
                              color = "black") + 
      facet_wrap (~ key, scales = "free") + 
      theme_minimal ()
}

displayAllHistograms(zooSpending)

# Display Correlation Matrix ----------------------------------------------
correlation_matrix <-round(cor(zooSpending), 2)
print(correlation_matrix)

# Display Correlation Plot ------------------------------------------------
corrplot(correlation_matrix,
         method = "number",
         type = "lower")

# Generate Linear Regression Model ----------------------------------------
zooSpendingModel <- lm(data = zooSpending,
                       formula = VisitSpending ~ .)

# Display Beta Coefficients -----------------------------------------------
print(zooSpendingModel)
 
# Display Linear Regression Model -----------------------------------------
summary(zooSpendingModel)

# Test for Multicollinearity ----------------------------------------------
ols_vif_tol(zooSpendingModel)









