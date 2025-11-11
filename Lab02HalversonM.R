# Molly Halverson
# MIS 545
# Lab02HalversonM.R
# This code import and preprocesses tire usage data from a CSV. It then
# handles missing data using mean imputation, identifies outiers, normalizes
# data, and creates dummy variables for tire position feature. 
# Finally the script uses ggplot to create a scatter plot to visualize the 
# relationship between the miles driven and tread depth of tires.


# Set Working Directory ---------------------------------------------------
setwd("/Users/mollyhalverson/Desktop/Masters/MIS 545/labs/Lab02")

# Install Packages --------------------------------------------------------
install.packages("tidyverse")
install.packages("dummies", repos = NULL, type = "source")

# Load Libraries ----------------------------------------------------------
library(tidyverse)
library(dummies)
#library(dplyr)

# Import CSV --------------------------------------------------------------
tireTread1 <- read_csv("TireTread.csv",
                       col_types = "cfnni")

# View Data Set -----------------------------------------------------------
print(tireTread1)
str(tireTread1)
summary(tireTread1)

# Impute Missing Data for UsageMonths with Mean ---------------------------
tireTread2 <- tireTread1 %>%
  mutate(UsageMonths = ifelse(is.na(UsageMonths), 
                              mean(UsageMonths, na.rm = TRUE), 
                                   UsageMonths))

# Summary of tireTread2 for Missing Values --------------------------------
sum(is.na(tireTread2$UsageMonths))
summary(tireTread2)

# Determine Outliers for TreadDepth ---------------------------------------
outlierMin <- quantile(tireTread2$TreadDepth, .25) - 
  (IQR(tireTread2$TreadDepth) * 1.5)

outlierMax <- quantile(tireTread2$TreadDepth, .75) + 
  (IQR(tireTread2$TreadDepth) * 1.5)

# Create new tibble for outliers ------------------------------------------
treadDepthOutliers <- tireTread2 %>%
  filter(TreadDepth < outlierMin | TreadDepth > outlierMax)

# Normalize UsageMonths using Log -----------------------------------------
tireTread3 <- tireTread2 %>%
  mutate(LogUsageMonths = log(UsageMonths))

# Discretize TreadDepth ---------------------------------------------------
tireTread4 <- tireTread3 %>%
  mutate(NeedsReplacing = TreadDepth <= 1.6)

# Dummy Code Position Feature ---------------------------------------------
tireTread4DataFrame <- data.frame(tireTread4)

tireTread5 <- as_tibble(dummy.data.frame(data = tireTread4DataFrame,
                                         names = "Position"))

# Scatter Plot of Tire Miles and Tread Depth  -----------------------------
scatterPlotMilesTreadDepth <- ggplot(data = tireTread5,
                                     aes(x = Miles,
                                         y = TreadDepth))

# Add Geometry Layer ------------------------------------------------------
scatterPlotMilesTreadDepth + geom_point()

# Add Regression Line -----------------------------------------------------
scatterPlotMilesTreadDepth + geom_point() +
  geom_smooth(method = lm,
              color = "red")

# Change Color of Points ------------------------------------------------------------
scatterPlotMilesTreadDepth + geom_point() +
  geom_smooth(method = lm,
              level = 0,
              color = "red") + 
  geom_point(color = "darkgray")

# Add Scatter Plot Title --------------------------------------------------
scatterPlotMilesTreadDepth + geom_point() +
  geom_smooth(method = lm,
              level = 0,
              color = "red") +
  geom_point(color = "darkgray") +
  ggtitle("Tire Miles and Tread Depth Scatter Plot")

# Change Y-Axis Label -----------------------------------------------------
scatterPlotMilesTreadDepth + geom_point() +
  geom_smooth(method = lm,
              level = 0,
              color = "red") +
  geom_point(color = "darkgray") +
  ggtitle("Tire Miles and Tread Depth Scatter Plot") + 
  ylab("Tread Depth")










