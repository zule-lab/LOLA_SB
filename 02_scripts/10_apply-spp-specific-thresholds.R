# Date Created: 2026-12-02
# Script by Siena Blier

###############################################################################
## Apply species-specific thresholds.
###############################################################################


# 0. Load libraries -------------------------------------------------------

library(tidyverse)
library(dplyr)
library(data.table)

# 01. Load data -----------------------------------------------------------

# Processed HawkEars tags
load("03_outdata/acoustic/spring.tags.RData")
load("03_outdata/acoustic/summer.tags.RData")

# Load in species-specific thresholds
thresholds <- read.csv("01_rawdata/acoustic/species_precision_thresholds_0.5_0.99.csv", header = TRUE)
str(thresholds) # make sure stuff is numeric where needs to be

# 02. Data wrangling ------------------------------------------------------


# What species from thresholds are missing from my data (this could just mean a naming convention mismatch)
setdiff(unique(thresholds$species_code), unique(spring.tags$Common.name))
setdiff(unique(thresholds$species_code), unique(summer.tags$Common.name))

# Filter thresholds for precision >= 0.7
thresholds_0.7 <- thresholds %>% 
  filter(achieved_precision >= 0.7) %>% 
  # For each species, keep only the threshold with highest precision value
  group_by(species_code) %>% 
  slice(which.max(target_precision))
  # Code from: https://www.geeksforgeeks.org/r-language/how-to-select-row-with-maximum-value-in-each-group-in-r-language/


# How many spp per site total
spring.SR <- spring.tags %>% 
  group_by(location) %>% 
  summarize(SR = n_distinct(Common.name)) # from: https://r-statistics.co/dplyr-n_distinct-in-R.html

summer.SR <- summer.tags %>% 
  group_by(location) %>% 
  summarize(SR = n_distinct(Common.name)) # from: https://r-statistics.co/dplyr-n_distinct-in-R.html

# First add some columns to our tags data frames
spring.tags.1 <- spring.tags

# Which species have a threshold
spring.tags.1$has_threshold <- ifelse(spring.tags.1$Common.name %in% unique(thresholds_0.7$species_code),
                                    TRUE, FALSE)

# For species with a threshold, join the threshold value
spring.tags.1 <- spring.tags.1 %>% 
  left_join(.,select(thresholds_0.7, species_code, threshold),by= c("Common.name"="species_code"))
  # Code from: https://stackoverflow.com/questions/21888910/how-to-specify-names-of-columns-for-x-and-y-when-joining-in-dplyr

# For species with a threshold, check if they pass the threshold
spring.tags.1$pass_threshold <- case_when(spring.tags.1$has_threshold ==TRUE & (spring.tags.1$Confidence >= spring.tags.1$threshold) ~ TRUE,
                                          spring.tags.1$has_threshold == TRUE & (spring.tags.1$Confidence < spring.tags.1$threshold) ~ FALSE,
                                          is.na(spring.tags.1$has_threshold) ~ NA)
# Code from: https://www.statology.org/dplyr-case_when/

# How many species per site have a threshold
spring.threshold.spp <- spring.tags.1 %>% 
  filter(has_threshold ==TRUE) %>% 
  group_by(location) %>% 
  summarize(spp.w.threshold = n_distinct(Common.name)) # from: https://r-statistics.co/dplyr-n_distinct-in-R.html

# How many species per site pass threshold
spring.pass.spp <- spring.tags.1 %>% 
  filter(has_threshold ==TRUE & pass_threshold==TRUE) %>% 
  group_by(location) %>% 
  summarize(spp.pass = n_distinct(Common.name))

# How many species per site don’t have a threshold
spring.nothreshold.spp <- spring.tags.1 %>% 
  filter(has_threshold ==FALSE) %>% 
  group_by(location) %>% 
  summarize(spp.nothreshold = n_distinct(Common.name))
  
# Group all this information together
spring.summary <- list(spring.SR, spring.threshold.spp, spring.nothreshold.spp, 
                       spring.pass.spp) %>% 
  reduce(full_join, by='location')
  # Code from: https://www.statology.org/merge-multiple-data-frames-in-r/

# How many species per site don't pass threshold
spring.summary$nopass <- spring.summary$spp.w.threshold - spring.summary$spp.pass
  
# Save!
save(spring.summary, file = "03_outdata/acoustic/spring.summary.RData")
rm(spring.SR, spring.threshold.spp, spring.nothreshold.spp, 
   spring.pass.spp)

# Repeat for summer data

# How many spp per site total
summer.SR <- summer.tags %>% 
  group_by(location) %>% 
  summarize(SR = n_distinct(Common.name)) # from: https://r-statistics.co/dplyr-n_distinct-in-R.html

# First add some columns to our tags data frames
summer.tags.1 <- summer.tags

# Which species have a threshold
summer.tags.1$has_threshold <- ifelse(summer.tags.1$Common.name %in% unique(thresholds_0.7$species_code),
                                      TRUE, FALSE)

# For species with a threshold, join the threshold value
summer.tags.1 <- summer.tags.1 %>% 
  left_join(.,select(thresholds_0.7, species_code, threshold),by= c("Common.name"="species_code"))
# Code from: https://stackoverflow.com/questions/21888910/how-to-specify-names-of-columns-for-x-and-y-when-joining-in-dplyr

# For species with a threshold, check if they pass the threshold
summer.tags.1$pass_threshold <- case_when(summer.tags.1$has_threshold ==TRUE & (summer.tags.1$Confidence >= summer.tags.1$threshold) ~ TRUE,
                                          summer.tags.1$has_threshold == TRUE & (summer.tags.1$Confidence < summer.tags.1$threshold) ~ FALSE,
                                          is.na(summer.tags.1$has_threshold) ~ NA)
# Code from: https://www.statology.org/dplyr-case_when/

# How many species per site have a threshold
summer.threshold.spp <- summer.tags.1 %>% 
  filter(has_threshold ==TRUE) %>% 
  group_by(location) %>% 
  summarize(spp.w.threshold = n_distinct(Common.name)) # from: https://r-statistics.co/dplyr-n_distinct-in-R.html

# How many species per site pass threshold
summer.pass.spp <- summer.tags.1 %>% 
  filter(has_threshold ==TRUE & pass_threshold==TRUE) %>% 
  group_by(location) %>% 
  summarize(spp.pass = n_distinct(Common.name))

# How many species per site don’t have a threshold
summer.nothreshold.spp <- summer.tags.1 %>% 
  filter(has_threshold ==FALSE) %>% 
  group_by(location) %>% 
  summarize(spp.nothreshold = n_distinct(Common.name))

# Group all this information together
summer.summary <- list(summer.SR, summer.threshold.spp, summer.nothreshold.spp, 
                       summer.pass.spp) %>% 
  reduce(full_join, by='location')
# Code from: https://www.statology.org/merge-multiple-data-frames-in-r/

# How many species per site don't pass threshold
summer.summary$nopass <- summer.summary$spp.w.threshold - summer.summary$spp.pass

# Save!
save(summer.summary, file = "03_outdata/acoustic/summer.summary.RData")
rm(summer.SR, summer.threshold.spp, summer.nothreshold.spp, 
   summer.pass.spp)

# Total # of tags for species sans thresholds

no.threshold.tags <- spring.tags.1 %>% 
  filter(has_threshold == FALSE) %>% 
  group_by(location) %>% 
  summarize(no.threshold.tags = n())

no.threshold.tags_0.9 <- spring.tags.1 %>% 
  filter(has_threshold == FALSE & Confidence >= 0.9) %>% 
  group_by(location) %>% 
  summarize(no.threshold.tags_0.9 = n())  

spring.tags.to.validate <- merge(no.threshold.tags, no.threshold.tags_0.9, by ="location")
  # Didn't divide by species

# Save!
save(spring.tags.to.validate, file = "03_outdata/acoustic/spring.tags.to.validate.RData")


# Repeat for summer

no.threshold.tags <- summer.tags.1 %>% 
  filter(has_threshold == FALSE) %>% 
  group_by(location) %>% 
  summarize(no.threshold.tags = n())

no.threshold.tags_0.9 <- summer.tags.1 %>% 
  filter(has_threshold == FALSE & Confidence >= 0.9) %>% 
  group_by(location) %>% 
  summarize(no.threshold.tags_0.9 = n())  

# Divide up by species?
summer.tags.to.validate <- merge(no.threshold.tags, no.threshold.tags_0.9, by ="location")

# Save!
save(summer.tags.to.validate, file = "03_outdata/acoustic/summer.tags.to.validate.RData")

# Overall summary

spring.tags.1 %>% 
  filter(has_threshold == FALSE & Confidence >= 0.9) %>% 
  summarize(n.tags = n())  # 9700

summer.tags.1 %>% 
  filter(has_threshold == FALSE & Confidence >= 0.9) %>% 
  summarize(n.tags = n())  # 12703

########### START HERE

# For species that pass threshold - how many tags pass the threshold and how many tags total


