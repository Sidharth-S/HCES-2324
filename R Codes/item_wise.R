#Load Library
library(tidyverse)

##EXECUTE codes for loading lv14, lv15 and lv15_wide form data_loader first


# hh_itemwise_mpce : Per-person expenditure on various sub-categories from Level 14
#                    
#
# Description: Approach similar to hh_exp, from level 14 data, variables are chosen, imputed rent removed,
#              and values standardized to 30-day period. Table is transformed to wide format, and information
#              from level 15 merged. NAs are replaced by zeroes and the expenditure figures are divided by
#              their respective household sizes to obtain per-person estimates for each enumerated HH. 
#              Multiplier is also re-calculated as per prior definition.
#              Note. Excludes imputed price (free) commodities.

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
 
  


## FOR VERIFICATION (Comparing mpce computed via hh_exp and hh_itemwise_mpce)
hh_exp %>% 
  filter(FSU_Serial_No == 46697, Second_Stage_Stratum_No == 3, Sample_Household_No == 3) %>% 
  select(mpce)

hh_itemwise_mpce %>% 
  filter(FSU_Serial_No == 46697, Second_Stage_Stratum_No == 3, Sample_Household_No == 3) %>% 
  select(4:44) %>% 
  sum()
