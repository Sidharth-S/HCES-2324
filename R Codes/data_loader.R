# Load Libraries
library(tidyverse)
library(readxl)

# Load HCES microdata - level 14, 15
# Download microdata from microdata.gov.in as csv and paste extracted files into the HCES_MICRODATA folder
hces_lv14 <- read.csv("HCES_MICRODATA\\LEVEL - 14 (Section  A1,B1  C1).csv")
hces_lv15 <- read.csv("HCES_MICRODATA\\LEVEL - 15 (Section 1_1, A2,B2  C2).csv")

# Simplified version of Level 15
# Description: We require lv15 primarily for the household sizes, changed to wide format for ease
#             Primary Key for referencing households is =>
#             (FSU_Serial_No, Second_Stage_Stratum_No, Sample_Household_No)

lv15_wide = hces_lv15 %>% 
  select(FSU_Serial_No,Second_Stage_Stratum_No,Sample_Household_No, 
         HOUSEHOLD_SIZE, Questionnaire_No, MULTIPLIER, Sector, State) %>%  
  pivot_wider(names_from = Questionnaire_No, values_from = HOUSEHOLD_SIZE, names_prefix = "HHS_") %>% 
  mutate(HHS_H = NULL)

# Data frame of State names' corresponding codes are recorded in microdata
state_codes = read_excel("HCES Files\\tabulation_state_code.xlsx",
                         range = "A1:B37" ) %>% 
              mutate(st = as.numeric(st))
