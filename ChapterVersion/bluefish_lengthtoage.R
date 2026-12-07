
# code for applying seasonal ALKs to bluefish recreational landings and discards data 

library(dplyr)
library(tidyr)
library(data.table)
library(tibble)
library(readxl)
library(stringr)

bluefish_alk <- read.csv("~/Desktop/WHAMdiscards/bluefishdata/hybridALKs_thru2024_final.csv")

bluefish_alk <- bluefish_alk %>% 
  mutate(HALF = ifelse(Semester == "spring", 1, 2)) %>%
  rename(YEAR = Year,
         LENGTH = FL.cm) %>%
  mutate(HALF = as.character(HALF))

# aggregate annual catch-at-length vectors by season 
recland_catchatlength_strat_combined_season <- recland_catchatlength_strat %>%
  group_by(YEAR, HALF, LENGTH) %>%
  summarise(catchatlength_land_total = sum(catchatlength_land, na.rm = TRUE))

recdisc_catchatlength_strat_combined_season <- recdisc_catchatlength_strat %>%
  group_by(YEAR, HALF, LENGTH) %>%
  summarise(catchatlength_disc_total = sum(catchatlength_disc, na.rm = TRUE)) 

age_cols <- c("A0", "A1", "A2", "A3", "A4", "A5", "A6")

# standardize alk proportions per year/season
alk_prop <- bluefish_alk %>%
  rowwise() %>%
  mutate(row_sum = sum(c_across(all_of(age_cols)), na.rm = TRUE)) %>%
  ungroup() %>%
  # Divide counts/proportions by length class sum so rows sum strictly to 1
  mutate(across(all_of(age_cols), ~ ifelse(row_sum > 0, . / row_sum, 0))) %>%
  select(-row_sum)

# join recreational harvest dataframe with standardized alk  
recland_catch_at_age <- recland_catchatlength_strat_combined_season %>%
  inner_join(alk_prop, by = c("YEAR", "HALF", "LENGTH")) %>%
  mutate(across(all_of(age_cols), ~ . * catchatlength_land_total))

# calculate recreational harvest catch-at-age per season 
recland_catch_at_age_summary <- recland_catch_at_age %>%
  group_by(YEAR, HALF) %>%
  summarize(across(all_of(age_cols), sum, na.rm = TRUE), .groups = "drop")

# calculate recreational harvest catch-at-age per year 
recland_catch_at_age_summary_annual <- recland_catch_at_age_summary %>%
  group_by(YEAR) %>%
  summarize(across(all_of(age_cols), sum, na.rm = TRUE), .groups = "drop")

# calculate recreational harvest age comps 
recland_age_comp <- recland_catch_at_age_summary_annual %>%
  rowwise() %>%
  mutate(total_catch = sum(c_across(all_of(age_cols)), na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(across(all_of(age_cols), ~ ifelse(total_catch > 0, . / total_catch, 0))) %>%
  select(-total_catch)

# join recreational discards dataframe with standardized alk  
recdisc_catch_at_age <- recdisc_catchatlength_strat_combined_season %>%
  inner_join(alk_prop, by = c("YEAR", "HALF", "LENGTH")) %>%
  mutate(across(all_of(age_cols), ~ . * catchatlength_disc_total))

# calculate recreational discards catch-at-age per season 
recdisc_catch_at_age_summary <- recdisc_catch_at_age %>%
  group_by(YEAR, HALF) %>%
  summarize(across(all_of(age_cols), sum, na.rm = TRUE), .groups = "drop")

# calculate recreational discards catch-at-age per year 
recdisc_catch_at_age_summary_annual <- recdisc_catch_at_age_summary %>%
  group_by(YEAR) %>%
  summarize(across(all_of(age_cols), sum, na.rm = TRUE), .groups = "drop")

# calculate recreational discards age comps 
recdisc_age_comp <- recdisc_catch_at_age_summary_annual %>%
  rowwise() %>%
  mutate(total_catch = sum(c_across(all_of(age_cols)), na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(across(all_of(age_cols), ~ ifelse(total_catch > 0, . / total_catch, 0))) %>%
  select(-total_catch)

# check to make sure recreational harvest and discards catch-at-age equal catch-at-age in asap file 
recland_catch_at_age_summary_annual_agg <- recland_catch_at_age_summary_annual %>%
  rowwise() %>%
  mutate(total_catch = sum(c_across(all_of(age_cols)), na.rm = TRUE)) %>%
  select(YEAR, total_catch)

recdisc_catch_at_age_summary_annual_agg <- recdisc_catch_at_age_summary_annual %>%
  rowwise() %>%
  mutate(total_catch = sum(c_across(all_of(age_cols)), na.rm = TRUE)) %>%
  select(YEAR, total_catch)

total_rec_catch = recland_catch_at_age_summary_annual_agg %>% 
  left_join(recdisc_catch_at_age_summary_annual_agg, by = "YEAR") %>%
  mutate(total_rec_catch = total_catch.x/1000 + total_catch.y/1000) %>%
  select(YEAR, total_rec_catch)

# compare to asap file CAA
reccatch_asap <- asap3$dat$CAA_mats[[2]]

total_catch_asap <- numeric(40)
for (i in c(1:40)){
  total_catch_asap[i] <- sum(reccatch_asap[i,][1:7])
}

output_df <- data.frame(
  YEAR = total_rec_catch$YEAR,
  total_rec_catch = total_catch_asap
) %>% 
  left_join(total_rec_catch, by = "YEAR") %>%
  mutate(prop = total_rec_catch.x/total_rec_catch.y)

# yeah looks good at most we're 2% off 

