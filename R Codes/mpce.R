## --------------------------------------------------------------
## CODE TO CREATE MPCE figures, Household-level total expenditure
## --------------------------------------------------------------

## LIBRARIES
library(tidyverse)
library(readxl)

## -------------------
## LOAD REQUIRED DATA
## -------------------
 
#     1. HCES microdata - level 14, 15
#       Download microdata from microdata.gov.in as csv and paste extracted files into the HCES_MICRODATA folder
hces_lv14 <- read.csv("HCES_MICRODATA\\LEVEL - 14 (Section  A1,B1  C1).csv") #for mpce
hces_lv15 <- read.csv("HCES_MICRODATA\\LEVEL - 15 (Section 1_1, A2,B2  C2).csv") #for mpce

#     2. Simplified version of Level 15
#       Description: We require lv15 primarily for the household sizes, changed to wide format for ease
#                   Primary Key for referencing households is =>
#                   (FSU_Serial_No, Second_Stage_Stratum_No, Sample_Household_No)
lv15_wide = hces_lv15 %>% 
  select(FSU_Serial_No,Second_Stage_Stratum_No,Sample_Household_No, 
         HOUSEHOLD_SIZE, Questionnaire_No, MULTIPLIER, Sector, State) %>%  
  pivot_wider(names_from = Questionnaire_No, values_from = HOUSEHOLD_SIZE, names_prefix = "HHS_") %>% 
  mutate(HHS_H = NULL)

#     3. Data frame of State names' corresponding codes are recorded in microdata
state_codes = read_excel("HCES Files\\tabulation_state_code.xlsx",
                         range = "A1:B37") %>% 
  mutate(st = as.numeric(st))


## --------------------------------------------------------------
## ESTIMATION OF MPCE, ITEM WISE EXPENDITURE (AT HOUSEHOLD LEVEL)
## --------------------------------------------------------------

# hh_exp : The household-level expenditure table, extracted from level 14 data
#
# Description: hh_exp takes required columns from level 14 data, removes the "Imputed Rent (539)" item,  
#              and standardizes expenditure from respective recall period to 30 days. 
#              Then expenditures are summed at questionnaire level for each household, 
#              and table transformed from long to wide format => Each HH becomes a row.
#              Data from level 15 is joined, NA values are replaced with zeroes. 
#              Finally, tot_exp is calculated by standardizing household size to that at FDQ enumeration.  
#              MPCE is calculated by dividing tot_exp by household size (taken at FDQ enumeration)
#              Multiplier for HH-level data is reported/100,for per-person data, it is (reported/100)*HH size at FDQ
#              Note. Excludes imputed price (free) commodities.

hh_exp <- hces_lv14 %>%
  select(FSU_Serial_No, Second_Stage_Stratum_No, Sample_Household_No, 
         VALUE_RS, ITEM_CODE, Questionnaire_No) %>% 
  filter(ITEM_CODE != 539) %>%  
  mutate(
    mmrp_value = case_when(
      ITEM_CODE %in% c(129,139,159, 179) ~ VALUE_RS * 1,                                           #FDQ-monthly
      ITEM_CODE %in% c(169, 219, 239, 249, 199, 189, 269, 279, 289, 299) ~ VALUE_RS * (30/7),      #FDQ-weekly
      ITEM_CODE %in% c(349, 459, 479, 429, 519, 499, 439, 529) ~ VALUE_RS * 1 ,                    #CSQ-monthly
      ITEM_CODE %in% c(309, 319, 329) ~ VALUE_RS * (30/7) ,                                        #CSQ-weekly
      ITEM_CODE %in% c(409, 419, 899) ~ VALUE_RS * (30/365) ,                                      #CSQ-annual
      ITEM_CODE %in% c(379,399,389,629,609,099,619,599,579,559,569,639,649) ~ VALUE_RS * (30/365), #DGQ
      .default = VALUE_RS*0 
    )) %>%
  group_by(FSU_Serial_No,Second_Stage_Stratum_No,Sample_Household_No, Questionnaire_No) %>%
  summarise(exp = sum(mmrp_value), .groups = "drop") %>% 
  pivot_wider(names_from = Questionnaire_No, values_from = exp, names_prefix = "CONS_") %>%
  inner_join(lv15_wide, by = join_by(FSU_Serial_No, Second_Stage_Stratum_No, Sample_Household_No)) %>% 
  replace_na(list(CONS_D = 0, CONS_F = 0, CONS_C = 0)) %>% 
  mutate(tot_exp = CONS_F + (CONS_D/HHS_D)*HHS_F + (CONS_C/HHS_C)*HHS_F, 
         mpce = tot_exp/HHS_F,
         mlt_pp = (MULTIPLIER/100)*HHS_F, mlt_hh = (MULTIPLIER/100), MULTIPLIER = NULL)



# hh_itemwise_mpce : Per-person expenditure (MPCE) on various sub-categories from Level 14
#                    
# Description: Approach similar to hh_exp, from level 14 data, variables are chosen, imputed rent removed,
#              and values standardized to 30-day period. Table is transformed to wide format, and information
#              from level 15 merged. NAs are replaced by zeroes and the expenditure figures are divided by
#              their respective household sizes to obtain per-person estimates for each enumerated HH. 
#              Multiplier is also re-calculated as per prior definition.
#              Note. Excludes imputed price (free) commodities.
#              Note. This table is in wide format, each commodity taking a column

hh_itemwise_mpce <- hces_lv14 %>%
  select(FSU_Serial_No, Second_Stage_Stratum_No, Sample_Household_No, 
         VALUE_RS, ITEM_CODE, Questionnaire_No) %>%
  filter(ITEM_CODE != 539) %>% 
  mutate(
    mmrp_value = case_when(
      ITEM_CODE %in% c(129,139,159, 179) ~ VALUE_RS * 1, #FDQ-monthly
      ITEM_CODE %in% c(169, 219, 239, 249, 199, 189, 269, 279, 289, 299) ~ VALUE_RS * (30/7), #FDQ-weekly
      ITEM_CODE %in% c(349, 459, 479, 429, 519, 499, 439, 529) ~ VALUE_RS * 1 , #CSQ-monthly
      ITEM_CODE %in% c(309, 319, 329) ~ VALUE_RS * (30/7) , #CSQ-weekly
      ITEM_CODE %in% c(409, 419, 899) ~ VALUE_RS * (30/365) , #CSQ-annual
      ITEM_CODE %in% c(379,399,389,629,609,099,619,599,579,559,569,639,649) ~ VALUE_RS * (30/365),
      .default = VALUE_RS*0) #DGQ
  ) %>%
  pivot_wider(id_cols = c(FSU_Serial_No, Second_Stage_Stratum_No, Sample_Household_No),
              names_from = ITEM_CODE, 
              values_from = mmrp_value) %>%
  replace(is.na(.), 0) %>% 
  inner_join(lv15_wide, by = join_by(FSU_Serial_No, Second_Stage_Stratum_No, Sample_Household_No)) %>% 
  mutate(across(c("129","139","159","179","169","219","239","249","199","189","269","279","289","299"), ~.x/HHS_F)) %>% 
  mutate(across(c("379","399","389","629","609","99","619","599","579","559","569","639","649"), ~.x/HHS_D)) %>% 
  mutate(across(c("349","459","479","429","519","499","439","529","309","319","329","409","419","899"), ~.x/HHS_C)) %>% 
  mutate(mlt_pp = (MULTIPLIER/100)*HHS_F, mlt_hh = (MULTIPLIER/100), MULTIPLIER = NULL)



## ---------------------------------------------------------------------------
## GENERATING SUMMARY FIGURES OF MCPE (State-Level x Rur|Urb) for verification
## ---------------------------------------------------------------------------

## Rural and Urban MPCE calculation [Matches Final Report > Highlights > Page 2]
hh_exp %>% 
  group_by(Sector) %>% 
  summarise(mpce = weighted.mean(mpce, mlt_pp))

## State x Sector Combination [Matches Final Report > Highlights > Page 6]
hh_exp %>% 
  group_by(Sector, State) %>% 
  mutate(State = state_codes$stn[match(State,state_codes$st)], 
         Sector = ifelse(Sector == 1, "Rural", "Urban")) %>% 
  summarise(mpce = weighted.mean(mpce, mlt_pp)) %>% 
  pivot_wider(names_from = Sector, values_from = mpce, names_prefix = "MPCE_" ) %>% 
  arrange(-MPCE_Urban)


## FOR VERIFICATION (Comparing mpce computed via hh_exp and hh_itemwise_mpce)
hh_exp %>% 
  filter(FSU_Serial_No == 46697, Second_Stage_Stratum_No == 3, Sample_Household_No == 3) %>% 
  select(mpce)

hh_itemwise_mpce %>% 
  filter(FSU_Serial_No == 46697, Second_Stage_Stratum_No == 3, Sample_Household_No == 3) %>% 
  select(4:44) %>% 
  sum()

