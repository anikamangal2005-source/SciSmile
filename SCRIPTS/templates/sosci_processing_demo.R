# Script for Processing Main Questionnaire Data from SoSci
# Version: 1.0
# Date: 2024-07-04
# Author: Fabian Mueller

# This script is written in R and should be executed in the specified directory structure. Make sure to update the file paths and directory names according to your own setup before running the script.

# Description:
# This script is used to process the main questionnaire data obtained from SoSci. It performs data cleaning and manipulation tasks to prepare the data for further analysis. 
# The script reads the SoSci data from a CSV file and performs initial data checks to identify participants who did not finish the questionnaire. 
# The script calculates total scores and dimensions for the CAPS questionnaire, the total score for the SPQ questionnaire, and the total score for the PDI questionnaire. 
# Finally, it merges the main questionnaire data together and exports the merged dataset as a CSV file. Additionally, an R data file is saved for future use.


#---- Set system language to "en", clean workspace, scientific notation and digits to 5
rm(list = ls())
options(scipen = 100, digits = 5)
options(stringsAsFactors = FALSE)

#---- Load all the required packages 
library(dplyr)

#---- Establish directories                                                                 # Clean Up Directories Paths 
proj_dir <- '/Users/interface/Documents/GitHub/CONVERGENCE_BASEL/'
sosci_dir <- paste0(proj_dir, 'sosci/')
demo_dir <- paste0(sosci_dir, 'Demo/')
input_dir <- paste0(demo_dir, 'input/')
output_dir <- paste0(proj_dir, '/PROCESSED/SOSCI/DEMO')

odir <- output_dir

#--- 0.0 Get SoSci-data
data <- read.table(paste0(input_dir, "rdata_convergence_2024-09-17_03-24.csv"), sep = "\t", header = TRUE, encoding = "UTF-16LE")
#data <- read.table(paste0('/Volumes/CONVERGENCE_CORE/0_rawdata_sosci/Demo/rdata_convergence_2024-08-21_13-35.csv'), sep = "\t", header = TRUE, encoding = "UTF-16LE")
#data <- read.table(paste0('/Volumes/CONVERGENCE_CORE/0_rawdata_sosci/Demo/rdata_convergence_2024-08-29_16-24.csv'), sep = "\t", header = TRUE, encoding = "UTF-16LE")



# Rename column with participant ID, age, sex & experimentor ID
data <- data %>% rename(PID = SD33_01)
data <- data %>% rename(Sex = SZ22) 
data <- data %>% rename(Age = SZ01_12) 


#--- 0.2 Demographics 
# Extract age and sex for student pilot (will be a separate questionnaire in the future)
demo_data <- data %>% select(PID, Sex, Age)
nrow(demo_data)


#--- 0.1 Initial data checks

# remove testdata (entries under PID = 100)
demo_data <- demo_data %>% filter(PID > 100)
nrow(demo_data)

# Check for duplicates in PID
demo_data[duplicated(demo_data$PID), ]

# remove failed questionnaire runs (PID 125, 189 & 213 was once aborted and restarted)
demo_data <- demo_data %>% filter(!is.na(Sex) & !is.na(Age))
nrow(demo_data)

# Check for duplicates in PID
demo_data[duplicated(demo_data$PID), ]

# correct wrong PID for Participant 220 (was wrongly entered as 210 by the Experimentor)
demo_data$PID[119] <- 220

# Check for duplicates in PID
demo_data[duplicated(demo_data$PID), ]


#--- 7.0 Export the merged dataset 

# Ensure the directory exists, if not, create it
if (!dir.exists(odir)) {
  dir.create(odir, recursive = TRUE)
}

# Export the merged dataset as csv to the output directory ()
current_date <- Sys.Date()
filename <- paste0(odir, "/Demo_", current_date, ".csv")
write.csv(demo_data, file = filename, row.names = FALSE)

# Save R data
filename_rda <- paste0(odir, "/Demo_", current_date, ".Rda")
save(demo_data, file = filename_rda)







