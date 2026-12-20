#
## CODE TO CREATE MPCE figures, Household-level total expenditure
#
## Dependencies: tidyverse,readxl
## RUN data_loader.R first to load micro data and other requirements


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



#
## GENERATING SUMMARY FIGURES OF MCPE (State-Level x Rur|Urb) for verification
#

# Rural and Urban MPCE calculation [Matches Final Report > Highlights > Page 2]
hh_exp %>% 
  group_by(Sector) %>% 
  summarise(mpce = weighted.mean(mpce, mlt_pp))

# State x Sector Combination [Matches Final Report > Highlights > Page 6]
hh_exp %>% 
  group_by(Sector, State) %>% 
  mutate(State = state_codes$stn[match(State,state_codes$st)], 
         Sector = ifelse(Sector == 1, "Rural", "Urban")) %>% 
  summarise(mpce = weighted.mean(mpce, mlt_pp)) %>% 
  pivot_wider(names_from = Sector, values_from = mpce, names_prefix = "MPCE_" ) %>% 
  arrange(-MPCE_Urban)
