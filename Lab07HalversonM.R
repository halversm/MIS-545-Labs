# Molly Halverson
# MIS 545
# Lab07HalversonM.R
# This code import and preprocesses data containing information about countries 
# in a CSV. It determines the optimal k value and creates a k-means clustering 
# using k= 3. Finally, the code determines the similarities and difference 
# among the clusters using the remaining features.

# Set Working Directory ---------------------------------------------------
setwd("/Users/mollyhalverson/Desktop/Masters/MIS 545/labs/Lab07")

# Install Packages --------------------------------------------------------
#install.packages("tidyverse")
#install.packages("factoextra")

# Load Libraries ----------------------------------------------------------
library(tidyverse)
library(factoextra)

# Import CSV --------------------------------------------------------------
countries <- read_csv("CountryData.csv",
                       col_types = "cnnnnini")

# View Data Set -----------------------------------------------------------
print(countries)
str(countries)
summary(countries)

# Convert country column to row title of tibble ----------------------
countries <- countries %>% column_to_rownames(var = "Country")

# Remove countries from tibble with missing data in any feature -----------
countries <- countries %>% drop_na()

# View Summary of countries tibble ----------------------------------------
summary(countries)

# Scale CorruptionIndex and DaysToOpenBusiness features in the tibble -----
countriesScaled <- countries %>%
  select(CorruptionIndex, DaysToOpenBusiness) %>% scale()

# Set seed to 679 ---------------------------------------------------------
set.seed(679)

# Generate k-means clusters  ----------------------------------------------
countries4Clusters <- kmeans(x = countriesScaled, 
                             centers = 4, 
                             nstart = 25)

# Display cluster sizes ---------------------------------------------------
countries4Clusters$size

# Display cluster centers (z-scores) --------------------------------------
countries4Clusters$centers

# Visualize clusters ------------------------------------------------------
fviz_cluster(object = countries4Clusters,
             data = countriesScaled,
             repel = FALSE)


# Optimize k value --------------------------------------------------------
# Elbow method
fviz_nbclust(x = countriesScaled,
             FUNcluster = kmeans,
             method = "wss")

# Average silhouette
fviz_nbclust(x = countriesScaled,
             FUNcluster = kmeans,
             method = "silhouette")

# Gap statistic
fviz_nbclust(x = countriesScaled,
             FUNcluster = kmeans,
             method = "gap_stat")

# Regenerate cluster analysis with optimal number of clusters -------------
countries3Clusters <- kmeans(x = countriesScaled,
                             centers = 3,
                             nstart = 25)

# Display new cluster sizes -----------------------------------------------
countries3Clusters$size

# Display new cluster centers (z-scores) ----------------------------------
countries3Clusters$centers

# Visualize new clusters --------------------------------------------------
fviz_cluster(object = countries3Clusters,
             data = countriesScaled,
             repel = FALSE)

# Determine similarities and differences using remaining features ---------
countries %>% 
  mutate(cluster = countries3Clusters$cluster) %>%
  select(cluster,
         GiniCoefficient, 
         GDPPerCapita, 
         EduPercGovSpend, 
         EduPercGDP,
         CompulsoryEducationYears) %>%
  group_by(cluster) %>%
  summarise_all("mean")







