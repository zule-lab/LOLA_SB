# Date Created: 2026-11-30
# Script by: Siena Blier

###############################################################################
## Checking hawkears output.
###############################################################################


# 0. Load libraries -------------------------------------------------------


library(tidyverse)
library(dplyr)
library(ggplot2)


# 1. Check output is as expected ------------------------------------------

# Check what files don't have hawkears outputs

hawkears.output.files <-list.files(path = "03_outdata/HawkEars_output", pattern = "\\.txt$", full.names = TRUE) %>% as.data.frame()
str(hawkears.output.files)
names(hawkears.output.files) <- "filename"

# Extract core file name
hawkears.output.files$core.name <- sub("_scores.txt", "", hawkears.output.files$filename) %>% 
  sub("03_outdata/HawkEars_output/","",.)

# Get list of all files 

setwd("H:\\acoustic-data\\2026\\MTL\\working-folder")
audio.files <-list.files(pattern = ".wav$", full.names = FALSE, recursive=TRUE) %>% 
  as.data.frame()
names(audio.files) <- "filename"
audio.files$core.name <- sub(".*/", "", audio.files$filename) %>% 
  sub(".wav","", .)

missing.files <- setdiff(audio.files$core.name,hawkears.output.files$core.name)

nrow(audio.files) - nrow(hawkears.output.files)


# 2. New hawkears run with missing files ----------------------------------

# Temporarily change working directory to hard drive where acoustic data is kept
setwd("H:\\acoustic-data\\2026\\MTL")

# Add back the full file path
audio.files.to.copy <- audio.files %>% filter(core.name %in% missing.files)

audio.files.to.copy$fullpath <- paste0("working-folder/", audio.files.to.copy$filename)

# Turn into a list
files.to.copy.list <- audio.files.to.copy$fullpath

# Copy stuff over to working folder 

# Create folder in working directory, then:

for(i in 1:length(files.to.copy.list)){
  
  file.copy(files.to.copy.list[i], "working-folder-missing-files")
}

# There are 1194 files in this new working folder, as expected

# Check default.yamlsettings

# Check hawkears command

# run hawkears


