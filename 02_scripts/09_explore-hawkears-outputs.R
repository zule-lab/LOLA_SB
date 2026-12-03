# Date Created: 2026-10-30
# Date last modified: 2026-11-02
# Original script from Ana Morales, modified by Siena Blier

###############################################################################
## Preparing tags to upload to WildTrax.
###############################################################################


# 0. Load libraries -------------------------------------------------------


library(tidyverse)
library(dplyr)
library(ggplot2)

# 1. Wrangle HawkEars output -------------------------------------------


# Get a list of all text files in the directory
file_list <- list.files(path = "03_outdata/HawkEars_output", pattern = "\\.txt$", full.names = TRUE)


# Define the column names you want to assign. Since hawkears txt files don't have column names
column_names <- c("Start (s)", "End (s)", "Common name")  # Adjust as per your file's structure


# make a list of species you want to extract data on. 

species_list_df <- read.csv("01_rawdata/acoustic/species_list.csv", sep = "_") # Check with Barbara
species_codes <- read.csv("01_rawdata/acoustic/species_codes_WT.csv")
target_species_df <- left_join(species_list_df,species_codes,by=join_by(Common.name==common))
# Change AMGO to AGOL so it matches what I've got
target_species_df$species[(target_species_df$species == "AMGO")] <- "AGOL"
target_list <- c(target_species_df$species)

# Read and combine all files into one dataframe, adding the filename as a column
# It will skip files that have no detections

all_HEdata <- lapply(file_list, function(file) {
  # Check if the file is empty
  if (file.info(file)$size == 0) {
    message("Skipping empty file: ", file)
    return(NULL)
  }
  # Read the current file, without headers, assuming columns are space/tab separated
  temp_data <- read.table(file, header = FALSE, sep = "\t", fill = TRUE, quote = "", stringsAsFactors = FALSE)
  
  # Assign the specified column names
  colnames(temp_data) <- column_names
  
  # Split the "Common name" column (3rd column) into two new columns based on the ";" separator
  # Create two new columns: "Common name part 1" and "Common name part 2"
  temp_data <- temp_data %>%
    tidyr::separate("Common name", into = c("Common.name", "Confidence"), sep = ";", extra = "merge", fill = "right")
  
  # Add the filename as a new column
  temp_data$filename <- basename(file)  # Extract just the file name (without path)
  
  return(temp_data)
}) %>%
  bind_rows() 

# Extract info from file name
all_HEdata.1 <- all_HEdata %>% 
  mutate(filename.sans.MTL=sub("MTL_", "", filename)) %>% # removes the first part of filename
  mutate(location=sub("_.*", "", filename.sans.MTL)) %>%  #this substracts only the portion of the filename that comes before the underscore
  mutate(filename.sans.site=sub("^[^_]*_","",filename.sans.MTL)) %>% # removes everything before first underscore
  mutate(date=sub("_.*", "", filename.sans.site)) %>% # remove everything after underscore
  select(-c(filename.sans.site, filename.sans.MTL)) %>% 
  mutate(date=as.Date(date, "%Y%m%d")) %>% 
  filter(Common.name %in% target_list)


# Split tags by season

# Set start date of pre-breeding migration period
# May 16th to June 5th inclusive
start.spring <- as.Date("2026-05-16")
end.spring <- as.Date("2026-06-05")

spring.tags <- all_HEdata.1 %>% 
  filter(date >= start.spring & date <= end.spring)

# Set start date of breeding period (ie summer)
# June 6th to July 6th inclusive
start.summer <- as.Date("2026-06-06")
end.summer <- as.Date("2026-07-06")

summer.tags <-  all_HEdata.1 %>% 
  filter(date >= start.summer & date <= end.summer)

# Sanity check
nrow(spring.tags) + nrow(summer.tags) == nrow(all_HEdata.1)

# Export processed tags
save(spring.tags, file = "03_outdata/acoustic/spring.tags.RData")
save(summer.tags, file = "03_outdata/acoustic/summer.tags.RData")
  # Code from: https://stat.ethz.ch/R-manual/R-devel/library/base/html/save.html

# 2. Get SR per site ------------------------------------------------------

## Spring data

# Quickly getting overall SR

setdiff(target_list, unique(all_HEdata_spring.1$Common.name))
# Output: [1] "BITH" "BWWA" NA     "AMGO" "DICK"

# Species richness per site 

spp_per_site <- all_HEdata_spring.1 %>% 
  group_by(location) %>% 
  summarize(SR = n_distinct(Common.name)) # from: https://r-statistics.co/dplyr-n_distinct-in-R.html

spp_per_site

# Make cute bar graph

# Add column to data that indicates the type of ARU
spp_per_site_1 <- mutate(spp_per_site, sampling_fr = ifelse(str_ends(location, "-1"), "24,000", "44,100"))

# From: https://github.com/zule-lab/MontrealTrees_LandUseTypes/blob/main/scripts/1.TreeCleaningRows.R
# And: https://r-statistics.co/stringr-str_ends-in-R.html

ggplot(spp_per_site_1, aes(x=location, y=SR, fill=sampling_fr)) +
  geom_col() +
  labs(x = "Site", y = "SR") +
  theme_classic() +
  theme(axis.text.x = element_text(angle=90, vjust=0.5, hjust=1)) +
  ggtitle("Species richness per site - SPRING")
  

# From: https://www.datanovia.com/learn/data-visualization/ggplot2/barplot
# And: https://www.statology.org/rotate-axis-labels-ggplot2/
# And: https://r-charts.com/ggplot2/titles/

## Summer data


# 3. Get species list per site --------------------------------------------

## Spring data

# This part of the script was based on a script from Barbara Frei 

summary_counts_long <- all_HEdata_spring.1 %>%
  group_by(location, Common.name) %>%
  summarise(Count = n(), .groups = 'drop') 


list_of_tables <- split(summary_counts_long, summary_counts_long$location)

# Export using lapply
lapply(names(list_of_tables), function(x) {
  write.csv(list_of_tables[[x]], file = paste0("03_outdata/prelim-HawkEars-summary/SPRING/", x, "_SPRING.csv"), row.names = FALSE)
})

## Summer data





### LATER PROBLEMS #####

# Heatmap -----------------------------------------------------------------


