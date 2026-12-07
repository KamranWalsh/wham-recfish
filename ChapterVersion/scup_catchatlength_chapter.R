
# code for calculating catch-at-length and forming WHAM input file for scup data
# time series ending in 2025 
# combined fleet and split fleet, with weighted means of WAA data for combined fleet models 

library("wham", lib.loc = "~/Desktop/WHAM/WHAMgrowth")
library(ggplot2)
library(readxl)
library(dplyr)
library(readr) 
library(dplyr) 
library(tidyr) 
library(stringr) 
library(purrr)

##############################################################
######### recreational landings and discards SPLIT ###########
##############################################################

#asap for things we need from it 
asap3 <- read_asap3_dat("~/Desktop/WHAMdiscards/scupdata/RUN26_START1984.DAT")

#correct programming error
asap3$dat$catch_cv[40,] <- c(0.10, 0.22, 0.13, 0.13)
asap3$dat$catch_cv[41,] <- c(0.10, 0.22, 0.13, 0.13)

#remove zero in index 14
asap3$dat$IAA_mats[[14]][40,][2:9] <- -999

input_asap <- prepare_wham_input(asap3) 

#more recent length data 
length_20232024 <- readRDS("~/Desktop/WHAMdiscards/scupdata/removal_lengths_2026-08-10.rds")

length_2023_land <- length_20232024$rec_harvest %>% 
  filter(YEAR == 2023) %>% 
  rename(length = LENGTH_CM,
         semi = SEM,
         count = COUNT)

length_2023_disc <- length_20232024$rec_discards %>% 
  filter(YEAR == 2023) %>% 
  rename(length = LENGTH_CM,
         semi = SEM,  
         count = B2_DEAD_AL)

length_2024_land <- length_20232024$rec_harvest %>% 
  filter(YEAR == 2024) %>% 
  rename(length = LENGTH_CM,
         semi = SEM,
         count = COUNT)

length_2024_disc <- length_20232024$rec_discards %>% 
  filter(YEAR == 2024) %>% 
  rename(length = LENGTH_CM,
         semi = SEM,  
         count = B2_DEAD_AL)

write.csv(length_2023_land, "~/Desktop/WHAMdiscards/scupdata/len_comp_data/recland/elen2023.csv")
write.csv(length_2023_disc, "~/Desktop/WHAMdiscards/scupdata/len_comp_data/recdisc/erel2023.csv")
write.csv(length_2024_land, "~/Desktop/WHAMdiscards/scupdata/len_comp_data/recland/elen2024.csv")
write.csv(length_2024_disc, "~/Desktop/WHAMdiscards/scupdata/len_comp_data/recdisc/erel2024.csv")

###### form recreational length comps #####

folder_land <- "~/Desktop/WHAMdiscards/scupdata/len_comp_data/recland/" 
files_land <- list.files(folder_land, pattern = "\\.csv$", full.names = TRUE)
folder_disc <- "~/Desktop/WHAMdiscards/scupdata/len_comp_data/recdisc/" 
files_disc <- list.files(folder_disc, pattern = "\\.csv$", full.names = TRUE)

#function to read in .csv files
read_lengthcomps <- function(file) {
  year <- str_extract(basename(file), "\\d{4}") %>% as.integer()
  
  df <- read_csv(file) %>%
    group_by(length) %>% 
    summarise(count = sum(count, na.rm = TRUE), .groups = "drop") %>%
    mutate(year = year)
  
  return(df)
}

#form csv file landing 
alldata_land <- map_df(files_land, read_lengthcomps)
alldata_land <- alldata_land %>% 
  group_by(year) %>%
  complete(length = seq(2,131),#seq(min(length), max(length)), 
           fill = list(count = 0)) %>%
  ungroup()

#saveRDS(alldata_land, "~/Desktop/WHAMdiscards/scupdata/alldata_land.rds)
#alldata_land <- readRDS("~/Desktop/WHAMdiscards/scupdata/alldata_land.rds)

#form csv file discard
alldata_disc <- map_df(files_disc, read_lengthcomps)
alldata_disc <- alldata_disc %>% 
  group_by(year) %>%
  complete(length = seq(2,131),#seq(min(length), max(length)), 
           fill = list(count = 0)) %>%
  ungroup()

#saveRDS(alldata_disc, "~/Desktop/WHAMdiscards/scupdata/alldata_disc.rds)
#alldata_disc <- readRDS("~/Desktop/WHAMdiscards/scupdata/alldata_disc.rds)

#pivot and sum into 2cm bins
rec_land <- alldata_land %>% 
  pivot_wider( names_from = length, 
               values_from = count, 
               values_fill = 0) 
num_cols <- names(rec_land)[!is.na(suppressWarnings(as.numeric(names(rec_land))))]
num_cols_sorted <- num_cols[order(as.numeric(num_cols))]
rec_land <- rec_land %>% relocate(all_of(num_cols_sorted), .after = year)
pairs <- split(num_cols, ceiling(seq_along(num_cols) / 2)) #change this for length bins

#function to sum 2cm bins
summed_cols <- lapply(pairs, function(p) {
  if (length(p) == 1) {
    rec_land[[p[1]]]
  } else {
    rec_land[[p[1]]] + rec_land[[p[2]]]
  }
}) 
summed_df <- as.data.frame(summed_cols)
names(summed_df) <- sapply(pairs, `[`, 1)

#summed rec land 
rec_land_summed <- bind_cols(
  rec_land["year"],
  summed_df
)

#rec land proportion at length 
rec_land_prop <- rec_land_summed %>% select(1:60) %>% ##change this when adjusting bins; not sure if I should keep this or just do the entire dataframe
  rowwise() %>%
  mutate(
    total = sum(c_across(-year)),
    across(-c(year, total), ~ .x / total)
  ) %>%
  ungroup() %>%
  select(-total) %>%
  mutate(fleet = 3, 
         neff = asap3$dat$catch_Neff[,3])

#pivot and sum into 2cm bins (discards)
rec_disc <- alldata_disc %>% 
  pivot_wider( names_from = length, 
               values_from = count, 
               values_fill = 0)
num_cols <- names(rec_disc)[!is.na(suppressWarnings(as.numeric(names(rec_disc))))]
num_cols_sorted <- num_cols[order(as.numeric(num_cols))]
rec_disc <- rec_disc %>% relocate(all_of(num_cols_sorted), .after = year)
pairs <- split(num_cols, ceiling(seq_along(num_cols) / 2))  #change this for length bins

#function to sum 2cm bins
summed_cols <- lapply(pairs, function(p) {
  if (length(p) == 1) {
    rec_disc[[p[1]]]
  } else {
    rec_disc[[p[1]]] + rec_disc[[p[2]]]
  }
}) 
summed_df <- as.data.frame(summed_cols)
names(summed_df) <- sapply(pairs, `[`, 1)

#summed rec disc 
rec_disc_summed <- bind_cols(
  rec_disc["year"],
  summed_df
)

#rec disc proportion at length 
rec_disc_prop <- rec_disc_summed %>% select(1:60) %>% #change this when adjusting bins
  rowwise() %>%
  mutate(
    total = sum(c_across(-year)),
    across(-c(year, total), ~ .x / total)
  ) %>%
  ungroup() %>%
  select(-total) %>%
  mutate(fleet = 4, 
         neff = asap3$dat$catch_Neff[,4])

########## read data ############

#catch

#comm
com_land_catch <- asap3$dat$CAA_mats[[1]]
com_land_catch_cv <- asap3$dat$catch_cv[,1]
com_disc_catch <- asap3$dat$CAA_mats[[2]]
com_disc_catch_cv <- asap3$dat$catch_cv[,2]
com_land_catch_Neff <- asap3$dat$catch_Neff[,1]
com_disc_catch_Neff <- asap3$dat$catch_Neff[,2]
com_catch_compile <- tibble(catch = com_land_catch[,9], a1 = com_land_catch[,1], a2 = com_land_catch[,2], 
                            a3 = com_land_catch[,3], a4 = com_land_catch[,4], a5 = com_land_catch[,5], 
                            a6 = com_land_catch[,6], a7 = com_land_catch[,7], a8 = com_land_catch[,8], 
                            fleet = 1,catch_cv = com_land_catch_cv, neff = com_land_catch_Neff)
com_disc_compile <- tibble(catch = com_disc_catch[,9], a1 = com_disc_catch[,1], a2 = com_disc_catch[,2], 
                           a3 = com_disc_catch[,3], a4 = com_disc_catch[,4], a5 = com_disc_catch[,5], 
                           a6 = com_disc_catch[,6], a7 = com_disc_catch[,7], a8 = com_disc_catch[,8], 
                           fleet = 2, catch_cv = com_disc_catch_cv, neff = com_disc_catch_Neff)


#rec
rec_land_catch <- asap3$dat$CAA_mats[[3]]
rec_land_catch_cv <- asap3$dat$catch_cv[,3]
rec_disc_catch <- asap3$dat$CAA_mats[[4]]
rec_disc_catch_cv <- asap3$dat$catch_cv[,4]
rec_land_catch_Neff <- asap3$dat$catch_Neff[,3]
rec_disc_catch_Neff <- asap3$dat$catch_Neff[,4]
rec_catch_compile <- tibble(catch = rec_land_catch[,9], a1 = rec_land_catch[,1], a2 = rec_land_catch[,2], 
                            a3 = rec_land_catch[,3], a4 = rec_land_catch[,4], a5 = rec_land_catch[,5], 
                            a6 = rec_land_catch[,6], a7 = rec_land_catch[,7], a8 = rec_land_catch[,8], 
                            fleet = 3,catch_cv = rec_land_catch_cv, neff = rec_land_catch_Neff)
rec_disc_compile <- tibble(catch = rec_disc_catch[,9], a1 = rec_disc_catch[,1], a2 = rec_disc_catch[,2], 
                           a3 = rec_disc_catch[,3], a4 = rec_disc_catch[,4], a5 = rec_disc_catch[,5], 
                           a6 = rec_disc_catch[,6], a7 = rec_disc_catch[,7], a8 = rec_disc_catch[,8], 
                           fleet = 4, catch_cv = rec_disc_catch_cv, neff = rec_disc_catch_Neff)

#overall catch 
catch <- rbind(com_catch_compile,
               com_disc_compile,
               rec_catch_compile,
               rec_disc_compile
)

#length composition data 

#form a couple blank dataframes to fill space for comm land and disc until we get those data 
com_land_prop <- rec_land_prop %>%
  mutate(across(2:31, ~ 0),
         fleet = 1)

com_disc_prop <- rec_land_prop %>%
  mutate(across(2:31, ~ 0),
         fleet = 2)

#form length comp stacked data frame 
len_comps <- rbind(com_land_prop, 
                   com_disc_prop,
                   rec_land_prop, 
                   rec_disc_prop
)

#age_composition data 
com_catch_age_comps <- com_catch_compile %>% select(1:9) %>%
  rowwise() %>%
  mutate(
    total = sum(c_across(-catch)),
    across(-c(catch, total), ~ .x / total)
  ) %>%
  ungroup() %>%
  select(-total) %>%
  mutate(fleet = 1, 
         neff = asap3$dat$catch_Neff[,1],
         catch_cv = asap3$dat$catch_cv[,1])

#some missing years in here 
com_disc_age_comps <- com_disc_compile %>% select(1:9) %>%
  rowwise() %>%
  mutate(
    total = sum(replace(c_across(-catch), c_across(-catch) == -999, NA), na.rm = TRUE),
    across(-c(catch, total),
           ~ ifelse(.x == -999, NA, .x / total))
  ) %>%
  ungroup() %>%
  select(-total) %>%
  mutate(across(everything(), ~ replace_na(.x, -999))) %>%
  mutate(fleet = 2, 
         neff = asap3$dat$catch_Neff[,2],
         catch_cv = asap3$dat$catch_cv[,2]) 

rec_catch_age_comps <- rec_catch_compile %>% select(1:9) %>%
  rowwise() %>%
  mutate(
    total = sum(c_across(-catch)),
    across(-c(catch, total), ~ .x / total)
  ) %>%
  ungroup() %>%
  select(-total) %>%
  mutate(fleet = 3, 
         neff = asap3$dat$catch_Neff[,3],
         catch_cv = asap3$dat$catch_cv[,3])

rec_disc_age_comps <- rec_disc_compile %>% select(1:9) %>%
  rowwise() %>%
  mutate(
    total = sum(c_across(-catch)),
    across(-c(catch, total), ~ .x / total)
  ) %>%
  ungroup() %>%
  select(-total) %>%
  mutate(fleet = 4, 
         neff = asap3$dat$catch_Neff[,4],
         catch_cv = asap3$dat$catch_cv[,4])

catch_age_comps <- rbind(com_catch_age_comps,
                         com_disc_age_comps,
                         rec_catch_age_comps,
                         rec_disc_age_comps
)

#indices

#NECWIN 1 aggregate index units 2
index_NECWIN <- asap3$dat$IAA_mats[[1]] 
index_NECWIN_compile <- tibble(year = index_NECWIN[,1], index_agg = index_NECWIN[,2], index_cv = index_NECWIN[,3], 
                               a1 = index_NECWIN[,4], a2 = index_NECWIN[,5], a3 = index_NECWIN[,6], 
                               a4= index_NECWIN[,7], a5= index_NECWIN[,8], a6= index_NECWIN[,9], 
                               a7= index_NECWIN[,10], a8= index_NECWIN[,11], index_no = 1,
                               index_neff = index_NECWIN[,12])
index_NECWIN_compile_agecomp <- index_NECWIN_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a8), c_across(a1:a8) == -999, NA), na.rm = TRUE),
    across(a1:a8, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#NECSPR 2 aggregate index units 2
index_NECSPR <- asap3$dat$IAA_mats[[2]] 
index_NECSPR_compile <- tibble(year = index_NECSPR[,1], index_agg = index_NECSPR[,2], index_cv = index_NECSPR[,3], 
                               a1 = index_NECSPR[,4], a2 = index_NECSPR[,5], a3 = index_NECSPR[,6], 
                               a4= index_NECSPR[,7], a5= index_NECSPR[,8], a6= index_NECSPR[,9], 
                               a7= index_NECSPR[,10], a8= index_NECSPR[,11], index_no = 1,
                               index_neff = index_NECSPR[,12])
index_NECSPR_compile_agecomp <- index_NECSPR_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a8), c_across(a1:a8) == -999, NA), na.rm = TRUE),
    across(a1:a8, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))


#NECFAL 3 aggregate index units 2
index_NECFAL <- asap3$dat$IAA_mats[[3]]
index_NECFAL_compile <- tibble(year = index_NECFAL[,1], index_agg = index_NECFAL[,2], index_cv = index_NECFAL[,3], 
                               a1 = index_NECFAL[,4], a2 = index_NECFAL[,5], a3 = index_NECFAL[,6], 
                               a4= index_NECFAL[,7], a5= index_NECFAL[,8], a6= index_NECFAL[,9], 
                               a7= index_NECFAL[,10], a8= index_NECFAL[,11], index_no = 2, 
                               index_neff = index_NECFAL[,12])
index_NECFAL_compile_agecomp <- index_NECFAL_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a8), c_across(a1:a8) == -999, NA), na.rm = TRUE),
    across(a1:a8, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#CTSPR 4 aggregate index units 2
index_CTSPR <- asap3$dat$IAA_mats[[4]] 
index_CTSPR_compile <- tibble(year = index_CTSPR[,1], index_agg = index_CTSPR[,2], index_cv = index_CTSPR[,3], 
                              a1 = index_CTSPR[,4], a2 = index_CTSPR[,5], a3 = index_CTSPR[,6], 
                              a4= index_CTSPR[,7], a5= index_CTSPR[,8], a6= index_CTSPR[,9], 
                              a7= index_CTSPR[,10], a8= index_CTSPR[,11], index_no = 4, 
                              index_neff = index_CTSPR[,12])
index_CTSPR_compile_agecomp <- index_CTSPR_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a8), c_across(a1:a8) == -999, NA), na.rm = TRUE),
    across(a1:a8, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#CTSPR 5 aggregate index units 2
index_CTFAL <- asap3$dat$IAA_mats[[5]] 
index_CTFAL_compile <- tibble(year = index_CTFAL[,1], index_agg = index_CTFAL[,2], index_cv = index_CTFAL[,3], 
                              a1 = index_CTFAL[,4], a2 = index_CTFAL[,5], a3 = index_CTFAL[,6], 
                              a4= index_CTFAL[,7], a5= index_CTFAL[,8], a6= index_CTFAL[,9], 
                              a7= index_CTFAL[,10], a8= index_CTFAL[,11], index_no = 5, 
                              index_neff = index_CTFAL[,12])
index_CTFAL_compile_agecomp <- index_CTFAL_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a8), c_across(a1:a8) == -999, NA), na.rm = TRUE),
    across(a1:a8, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#NYDEC 6 aggregate index units 2
index_NYDEC <- asap3$dat$IAA_mats[[6]] 
index_NYDEC_compile <- tibble(year = index_NYDEC[,1], index_agg = index_NYDEC[,2], index_cv = index_NYDEC[,3], 
                              a1 = index_NYDEC[,4], a2 = index_NYDEC[,5], a3 = index_NYDEC[,6], 
                              a4= index_NYDEC[,7], a5= index_NYDEC[,8], a6= index_NYDEC[,9], 
                              a7= index_NYDEC[,10], a8= index_NYDEC[,11], index_no = 6, 
                              index_neff = index_NYDEC[,12])
index_NYDEC_compile_agecomp <- index_NYDEC_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a8), c_across(a1:a8) == -999, NA), na.rm = TRUE),
    across(a1:a8, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#MAFALKG 8 aggregate index units 1
index_MAFALKG <- asap3$dat$IAA_mats[[8]] 
index_MAFALKG_compile <- tibble(year = index_MAFALKG[,1], index_agg = index_MAFALKG[,2], index_cv = index_MAFALKG[,3], 
                                a1 = index_MAFALKG[,4], a2 = index_MAFALKG[,5], a3 = index_MAFALKG[,6], 
                                a4= index_MAFALKG[,7], a5= index_MAFALKG[,8], a6= index_MAFALKG[,9], 
                                a7= index_MAFALKG[,10], a8= index_MAFALKG[,11], index_no = 8, 
                                index_neff = index_MAFALKG[,12])
index_MAFALKG_compile_agecomp <- index_MAFALKG_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a8), c_across(a1:a8) == -999, NA), na.rm = TRUE),
    across(a1:a8, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#NJKG 11 aggregate index units 1
index_NJKG <- asap3$dat$IAA_mats[[11]] 
index_NJKG_compile <- tibble(year = index_NJKG[,1], index_agg = index_NJKG[,2], index_cv = index_NJKG[,3], 
                             a1 = index_NJKG[,4], a2 = index_NJKG[,5], a3 = index_NJKG[,6], 
                             a4= index_NJKG[,7], a5= index_NJKG[,8], a6= index_NJKG[,9], 
                             a7= index_NJKG[,10], a8= index_NJKG[,11], index_no = 11, 
                             index_neff = index_NJKG[,12])
index_NJKG_compile_agecomp <- index_NJKG_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a8), c_across(a1:a8) == -999, NA), na.rm = TRUE),
    across(a1:a8, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#URIGSO 12 aggregate index units 2
index_URIGSO <- asap3$dat$IAA_mats[[12]] 
index_URIGSO_compile <- tibble(year = index_URIGSO[,1], index_agg = index_URIGSO[,2], index_cv = index_URIGSO[,3], 
                               a1 = index_URIGSO[,4], a2 = index_URIGSO[,5], a3 = index_URIGSO[,6], 
                               a4= index_URIGSO[,7], a5= index_URIGSO[,8], a6= index_URIGSO[,9], 
                               a7= index_URIGSO[,10], a8= index_URIGSO[,11], index_no = 12, 
                               index_neff = index_URIGSO[,12])
index_URIGSO_compile_agecomp <- index_URIGSO_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a8), c_across(a1:a8) == -999, NA), na.rm = TRUE),
    across(a1:a8, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#VIMSYOY 14 aggregate index units 2
index_VIMSYOY <- asap3$dat$IAA_mats[[14]] 
index_VIMSYOY_compile <- tibble(year = index_VIMSYOY[,1], index_agg = index_VIMSYOY[,2], index_cv = index_VIMSYOY[,3], 
                                a1 = index_VIMSYOY[,4], a2 = index_VIMSYOY[,5], a3 = index_VIMSYOY[,6], 
                                a4= index_VIMSYOY[,7], a5= index_VIMSYOY[,8], a6= index_VIMSYOY[,9], 
                                a7= index_VIMSYOY[,10], a8= index_VIMSYOY[,11], index_no = 14, 
                                index_neff = index_VIMSYOY[,12])
index_VIMSYOY_compile_agecomp <- index_VIMSYOY_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a8), c_across(a1:a8) == -999, NA), na.rm = TRUE),
    across(a1:a8, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#NEAMAP Spring 15 aggregate index units 2
index_NEAMAPspr <- asap3$dat$IAA_mats[[15]] 
index_NEAMAPspr_compile <- tibble(year = index_NEAMAPspr[,1], index_agg = index_NEAMAPspr[,2], index_cv = index_NEAMAPspr[,3], 
                                  a1 = index_NEAMAPspr[,4], a2 = index_NEAMAPspr[,5], a3 = index_NEAMAPspr[,6], 
                                  a4= index_NEAMAPspr[,7], a5= index_NEAMAPspr[,8], a6= index_NEAMAPspr[,9], 
                                  a7= index_NEAMAPspr[,10], a8= index_NEAMAPspr[,11], index_no = 15, 
                                  index_neff = index_NEAMAPspr[,12])
index_NEAMAPspr_compile_agecomp <- index_NEAMAPspr_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a8), c_across(a1:a8) == -999, NA), na.rm = TRUE),
    across(a1:a8, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#NEAMAP Fall 16 aggregate index units 2
index_NEAMAPfal <- asap3$dat$IAA_mats[[16]] 
index_NEAMAPfal_compile <- tibble(year = index_NEAMAPfal[,1], index_agg = index_NEAMAPfal[,2], index_cv = index_NEAMAPfal[,3], 
                                  a1 = index_NEAMAPfal[,4], a2 = index_NEAMAPfal[,5], a3 = index_NEAMAPfal[,6], 
                                  a4= index_NEAMAPfal[,7], a5= index_NEAMAPfal[,8], a6= index_NEAMAPfal[,9], 
                                  a7= index_NEAMAPfal[,10], a8= index_NEAMAPfal[,11], index_no = 16, 
                                  index_neff = index_NEAMAPfal[,12])
index_NEAMAPfal_compile_agecomp <- index_NEAMAPfal_compile  %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a8), c_across(a1:a8) == -999, NA), na.rm = TRUE),
    across(a1:a8, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#RI Coop Trap 17 aggregate index units 2
index_RIcooptrap <- asap3$dat$IAA_mats[[17]] 
index_RIcooptrap_compile <- tibble(year = index_RIcooptrap[,1], index_agg = index_RIcooptrap[,2], index_cv = index_RIcooptrap[,3], 
                                   a1 = index_RIcooptrap[,4], a2 = index_RIcooptrap[,5], a3 = index_RIcooptrap[,6], 
                                   a4= index_RIcooptrap[,7], a5= index_RIcooptrap[,8], a6= index_RIcooptrap[,9], 
                                   a7= index_RIcooptrap[,10], a8= index_RIcooptrap[,11], index_no = 17, 
                                   index_neff = index_RIcooptrap[,12])
index_RIcooptrap_compile_agecomp <- index_RIcooptrap_compile  %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a8), c_across(a1:a8) == -999, NA), na.rm = TRUE),
    across(a1:a8, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#form dataframe with all indices 
indices_bound <- rbind(index_NECWIN_compile, 
                       index_NECFAL_compile,
                       index_CTSPR_compile,
                       index_CTFAL_compile,
                       index_NYDEC_compile,
                       index_MAFALKG_compile,
                       index_NJKG_compile,
                       index_URIGSO_compile,
                       index_VIMSYOY_compile,
                       index_NEAMAPspr_compile,
                       index_NEAMAPfal_compile,
                       index_RIcooptrap_compile
)

indices_agecomp_bound <- rbind(index_NECWIN_compile_agecomp, 
                               index_NECFAL_compile_agecomp,
                               index_CTSPR_compile_agecomp,
                               index_CTFAL_compile_agecomp,
                               index_NYDEC_compile_agecomp,
                               index_MAFALKG_compile_agecomp,
                               index_NJKG_compile_agecomp,
                               index_URIGSO_compile_agecomp,
                               index_VIMSYOY_compile_agecomp,
                               index_NEAMAPspr_compile_agecomp,
                               index_NEAMAPfal_compile_agecomp,
                               index_RIcooptrap_compile_agecomp
)

########## make input data ########## 

input_data <- list()
input_data$ages = 1:8
input_data$years = 1984:2024 #length comps started in 1984 
input_data$lengths = seq(from = 2.5, to = 60.5, by = 2) # length bins
input_data$n_fleets = 4 # number of fleets
input_data$n_indices = 12 # number of surveys 
n_years = length(input_data$years)
n_ages = length(input_data$ages)
n_lengths = length(input_data$lengths)

##### catch and index info ##### 

#Agg Catch
input_data$agg_catch <- matrix(catch$catch, ncol = input_data$n_fleets, nrow = n_years) #Obs
input_data$catch_cv = matrix(catch$catch_cv, ncol = input_data$n_fleets, nrow = n_years) # Obs error

#adjust CV
#input_data$catch_cv[,4] <- 0.22

# Length comps (fishery): 

#code to reorder 
len_comps2 <- len_comps %>%
  mutate(year = rep(input_data$years, input_data$n_fleets)) %>%
  arrange(year, fleet)

input_data$catch_pal = array(as.matrix(len_comps2[,2:31]), dim = c(input_data$n_fleets, n_years, n_lengths)) #change this when adjusting bins
input_data$catch_NeffL = matrix(len_comps$neff, ncol = input_data$n_fleets, nrow = n_years) 

#adjust NeffL 
#input_data$catch_NeffL[,4][4] <- 1
#input_data$catch_NeffL[,4][14] <- 1

#Age comps (fishery):

#code to reorder 
catch_age_comps2 <- catch_age_comps %>%
  mutate(year = rep(input_data$years, input_data$n_fleets)) %>%
  arrange(year, fleet)

input_data$catch_paa = array(as.matrix(catch_age_comps2[2:9]), dim = c(input_data$n_fleets, n_years, n_ages)) # Obs
input_data$catch_paa[input_data$catch_paa == -999] = 0 #check this; maybe make more consistent with other methodology

input_data$catch_Neff = matrix(catch$neff, ncol = input_data$n_fleets, nrow = n_years) #for Neff of age comps 

#Agg Index
input_data$agg_indices = matrix(indices_bound$index_agg, ncol = input_data$n_indices, nrow = n_years) # Obs
input_data$index_cv = matrix(indices_bound$index_cv, ncol = input_data$n_indices, nrow = n_years) # Obs error

#replace -999 with CV value <- double check this but it seems to be working
fix_matrix <- function(mat) {
  apply(mat, 2, function(col) {
    good_idx <- which(col != -999) 
    if (length(good_idx) == 0) return(col)
    for (i in which(col == -999)) {
      nearest <- good_idx[which.min(abs(good_idx - i))]
      col[i] <- col[nearest]
    }
    col
  })
}
input_data$index_cv <- fix_matrix(input_data$index_cv)

#Other index info
input_data$units_indices = matrix(1L, nrow = n_years, ncol = input_data$n_indices) # 0 = numbers, 1 = biomass in WHAM demo; but seems like 1s and 2s in ASAP file
input_data$units_indices <- input_asap$data$units_indices #this way also works 
input_data$fracyr_indices <- input_asap$data$fracyr_indices 

#make use_indices 0 for data gaps
input_data$use_indices <- matrix(1L, nrow = n_years, ncol = input_data$n_indices) 

index_cv_og = matrix(indices_bound$index_cv, ncol = input_data$n_indices, nrow = n_years) #take equivalent matrix and identify gaps 
original_missing <- index_cv_og == -999
input_data$use_indices[original_missing] <- 0 #substitute all gaps with 0s 

#CTFAL has year where there is CV but no data; ASAP just turns that year off; hard code for now to turn that CTFAL year into 0
input_data$use_indices[,4][27] <- 0
input_data$index_Neff = matrix(indices_agecomp_bound$index_neff, ncol = input_data$n_indices, nrow = n_years)
input_data$index_Neff[input_data$index_Neff == 0] = -999 #this seems interchangeable

#not sure if this is right but going with it for now; check prepare_wham_input from ASAP read-in to see what it does with this <- turns to 0s?
indices_agecomp_bound2 <- indices_agecomp_bound %>%
  mutate(year = rep(input_data$years, input_data$n_indices)) %>%
  arrange(year, index_no)

input_data$index_paa = array(as.matrix(indices_agecomp_bound2[,4:11]), dim = c(input_data$n_indices, n_years, n_ages)) # Obs
input_data$index_paa[input_data$index_paa == -999] = 0 

# switches for length and age data: don't have length data for indices yet so this stays off 

#catch paa
input_data$use_catch_paa = matrix(1, nrow = n_years, ncol = input_data$n_fleets) # 1 = fit, 0 = don't fit

#catch pal 
input_data$use_catch_pal = matrix(0, nrow = n_years, ncol = input_data$n_fleets) # 1 = fit, 0 = don't fit

#index paa
input_data$use_index_paa = matrix(1, nrow = n_years, ncol = input_data$n_indices) # 1 = fit, 0 = don't fit
input_asap$data$use_index_paa
#turn off ones wtih missing data 
original_missing <- index_cv_og == -999
input_data$use_index_paa[original_missing] <- 0

#hard code CTFAL for now 
input_data$use_index_paa[,4][27] <- 0

#make sure indices without age comps have it turned off 
input_data$use_index_paa[,6:9] <- 0 

#index pal <- doubt we will ever have this information 
input_data$use_index_pal = matrix(0, nrow = n_years, ncol = input_data$n_indices) # 1 = fit, 0 = don't fit

# More information:

#maturity 
maturity <- asap3$dat$maturity
input_data$maturity = as.matrix(maturity) # maturity-at-age

#weight-at-age matrices 
input_data$waa <- input_asap$data$waa 

# weight-at-age pointers information:
input_data$waa_pointer_fleets = input_asap$data$waa_pointer_fleets
input_data$waa_pointer_indices = input_asap$data$waa_pointer_indices
input_data$waa_pointer_totcatch = input_asap$data$waa_pointer_totcatch
input_data$waa_pointer_ssb = input_asap$data$waa_pointer_ssb
input_data$waa_pointer_jan1 = input_asap$data$waa_pointer_jan1

##selex pointers
input_data$selblock_pointer_fleets = input_asap$data$selblock_pointer_fleets
input_data$selblock_pointer_indices = input_asap$data$selblock_pointer_indices

#other things
input_data$fracyr_SSB <- input_asap$data$fracyr_SSB 
#input_data$Fbar_ages = 1:8
input_data$bias_correct_process = 1 # do process bias correction, 0 = no, 1 = yes
input_data$bias_correct_observation = 1

##parameters 

#catchability
input_data$q <- asap3$dat$q_ini[1:input_data$n_indices] #rep(1.125e-10, times = input_data$n_indices)
#n1 pars 
input_data$N1_ini <- asap3$dat$N1_ini

#need something to ideally specify M so we don't forget <- default is same as in ASAP file (0.2)

saveRDS(input_data, "~/Desktop/WHAMdiscards/ChapterVersion/scup/scup_growth_inputdata_split_2025.rds")

#################################################################
######### recreational landings and discards COMBINED ###########
#################################################################

#asap for things we need from it 
asap3 <- read_asap3_dat("~/Desktop/WHAMdiscards/scupdata/RUN26_START1984.DAT")

#correct programming error
asap3$dat$catch_cv[40,] <- c(0.10, 0.22, 0.13, 0.13)
asap3$dat$catch_cv[41,] <- c(0.10, 0.22, 0.13, 0.13)

#remove zero in index 14
asap3$dat$IAA_mats[[14]][40,][2:9] <- -999

input_asap <- prepare_wham_input(asap3) 

###### form recreational length comps #####

folder_land <- "~/Desktop/WHAMdiscards/scupdata/len_comp_data/recland/" 
files_land <- list.files(folder_land, pattern = "\\.csv$", full.names = TRUE)
folder_disc <- "~/Desktop/WHAMdiscards/scupdata/len_comp_data/recdisc/" 
files_disc <- list.files(folder_disc, pattern = "\\.csv$", full.names = TRUE)

#function to read in .csv files
read_lengthcomps <- function(file) {
  year <- str_extract(basename(file), "\\d{4}") %>% as.integer()
  
  df <- read_csv(file) %>%
    group_by(length) %>% 
    summarise(count = sum(count, na.rm = TRUE), .groups = "drop") %>%
    mutate(year = year)
  
  return(df)
}

#form csv file landing 
alldata_land <- map_df(files_land, read_lengthcomps)
alldata_land <- alldata_land %>% 
  group_by(year) %>%
  complete(length = seq(2,131),#seq(min(length), max(length)), 
           fill = list(count = 0)) %>%
  ungroup()

#saveRDS(alldata_land, "~/Desktop/WHAMdiscards/scupdata/alldata_land.rds)
#alldata_land <- readRDS("~/Desktop/WHAMdiscards/scupdata/alldata_land.rds)

#form csv file discard
alldata_disc <- map_df(files_disc, read_lengthcomps)
alldata_disc <- alldata_disc %>% 
  group_by(year) %>%
  complete(length = seq(2,131),#seq(min(length), max(length)), 
           fill = list(count = 0)) %>%
  ungroup()

#saveRDS(alldata_disc, "~/Desktop/WHAMdiscards/scupdata/alldata_disc.rds)
#alldata_disc <- readRDS("~/Desktop/WHAMdiscards/scupdata/alldata_disc.rds)

#pivot and sum into 2cm bins
rec_land <- alldata_land %>% 
  pivot_wider( names_from = length, 
               values_from = count, 
               values_fill = 0) 
num_cols <- names(rec_land)[!is.na(suppressWarnings(as.numeric(names(rec_land))))]
num_cols_sorted <- num_cols[order(as.numeric(num_cols))]
rec_land <- rec_land %>% relocate(all_of(num_cols_sorted), .after = year)
pairs <- split(num_cols, ceiling(seq_along(num_cols) / 2)) #change this for length bins

#function to sum 2cm bins
summed_cols <- lapply(pairs, function(p) {
  if (length(p) == 1) {
    rec_land[[p[1]]]
  } else {
    rec_land[[p[1]]] + rec_land[[p[2]]]
  }
}) 
summed_df <- as.data.frame(summed_cols)
names(summed_df) <- sapply(pairs, `[`, 1)

#summed rec land 
rec_land_summed <- bind_cols(
  rec_land["year"],
  summed_df
)

#pivot and sum into 2cm bins (discards)
rec_disc <- alldata_disc %>% 
  pivot_wider( names_from = length, 
               values_from = count, 
               values_fill = 0)
num_cols <- names(rec_disc)[!is.na(suppressWarnings(as.numeric(names(rec_disc))))]
num_cols_sorted <- num_cols[order(as.numeric(num_cols))]
rec_disc <- rec_disc %>% relocate(all_of(num_cols_sorted), .after = year)
pairs <- split(num_cols, ceiling(seq_along(num_cols) / 2))  #change this for length bins

#function to sum 2cm bins
summed_cols <- lapply(pairs, function(p) {
  if (length(p) == 1) {
    rec_disc[[p[1]]]
  } else {
    rec_disc[[p[1]]] + rec_disc[[p[2]]]
  }
}) 
summed_df <- as.data.frame(summed_cols)
names(summed_df) <- sapply(pairs, `[`, 1)

#summed rec disc 
rec_disc_summed <- bind_cols(
  rec_disc["year"],
  summed_df
)

#sum length comps of rec land and disc together 
rec_catch_summed <- rec_land_summed %>%
  mutate(across(2:ncol(rec_land_summed), ~ . + rec_disc_summed[[cur_column()]]))

#rec catch proportion at length 
rec_catch_prop <- rec_catch_summed %>% select(1:60) %>% ##change this when adjusting bins; not sure if I should keep this or just do the entire dataframe
  rowwise() %>%
  mutate(
    total = sum(c_across(-year)),
    across(-c(year, total), ~ .x / total)
  ) %>%
  ungroup() %>%
  select(-total) %>%
  mutate(fleet = 3, 
         neff = asap3$dat$catch_Neff[,3]) #sticking with rec landings neff because it is the dominant source of catch; or should I average? I guess first see how model runs look 

########## read data ############

#catch

#comm
com_land_catch <- asap3$dat$CAA_mats[[1]]
com_land_catch_cv <- asap3$dat$catch_cv[,1]
com_disc_catch <- asap3$dat$CAA_mats[[2]]
com_disc_catch_cv <- asap3$dat$catch_cv[,2]
com_land_catch_Neff <- asap3$dat$catch_Neff[,1]
com_disc_catch_Neff <- asap3$dat$catch_Neff[,2]
com_land_compile <- tibble(catch = com_land_catch[,9], a1 = com_land_catch[,1], a2 = com_land_catch[,2], #changed name to not be confusing
                           a3 = com_land_catch[,3], a4 = com_land_catch[,4], a5 = com_land_catch[,5], 
                           a6 = com_land_catch[,6], a7 = com_land_catch[,7], a8 = com_land_catch[,8], 
                           fleet = 1,catch_cv = com_land_catch_cv, neff = com_land_catch_Neff)
com_disc_compile <- tibble(catch = com_disc_catch[,9], a1 = com_disc_catch[,1], a2 = com_disc_catch[,2], 
                           a3 = com_disc_catch[,3], a4 = com_disc_catch[,4], a5 = com_disc_catch[,5], 
                           a6 = com_disc_catch[,6], a7 = com_disc_catch[,7], a8 = com_disc_catch[,8], 
                           fleet = 2, catch_cv = com_disc_catch_cv, neff = com_disc_catch_Neff) %>%
  mutate(across(everything(), ~ replace(., . == -999, 0))) #added this since missing disc values no longer important to differentiate 

#sum up into just catch 
com_catch_compile <- com_land_compile %>%
  mutate(across(1:9, ~ . + com_disc_compile[[cur_column()]])) #fleet can stay at 1, catch_cv and neff can stay at comm land for now

#rec
rec_land_catch <- asap3$dat$CAA_mats[[3]]
rec_land_catch_cv <- asap3$dat$catch_cv[,3]
rec_disc_catch <- asap3$dat$CAA_mats[[4]]
rec_disc_catch_cv <- asap3$dat$catch_cv[,4]
rec_land_catch_Neff <- asap3$dat$catch_Neff[,3]
rec_disc_catch_Neff <- asap3$dat$catch_Neff[,4]
rec_land_compile <- tibble(catch = rec_land_catch[,9], a1 = rec_land_catch[,1], a2 = rec_land_catch[,2],#changed name to not be confusing
                           a3 = rec_land_catch[,3], a4 = rec_land_catch[,4], a5 = rec_land_catch[,5], 
                           a6 = rec_land_catch[,6], a7 = rec_land_catch[,7], a8 = rec_land_catch[,8], 
                           fleet = 2,catch_cv = rec_land_catch_cv, neff = rec_land_catch_Neff) #have it be fleet 2 for this
rec_disc_compile <- tibble(catch = rec_disc_catch[,9], a1 = rec_disc_catch[,1], a2 = rec_disc_catch[,2], 
                           a3 = rec_disc_catch[,3], a4 = rec_disc_catch[,4], a5 = rec_disc_catch[,5], 
                           a6 = rec_disc_catch[,6], a7 = rec_disc_catch[,7], a8 = rec_disc_catch[,8], 
                           fleet = 4, catch_cv = rec_disc_catch_cv, neff = rec_disc_catch_Neff)

#sum up into just catch 
rec_catch_compile <- rec_land_compile %>%
  mutate(across(1:9, ~ . + rec_disc_compile[[cur_column()]])) 

#overall catch 
catch <- rbind(com_catch_compile,
               rec_catch_compile
)

#length composition data 

#form a blank dataframe to fill space for comm catch length data until we get those data 
com_catch_prop <- rec_catch_prop %>%
  mutate(across(2:31, ~ 0),
         fleet = 1)

#form length comp stacked data frame 
len_comps <- rbind(com_catch_prop,
                   rec_catch_prop
)

#age_composition data 
com_catch_age_comps <- com_catch_compile %>% select(1:9) %>%
  rowwise() %>%
  mutate(
    total = sum(c_across(-catch)),
    across(-c(catch, total), ~ .x / total)
  ) %>%
  ungroup() %>%
  select(-total) %>%
  mutate(fleet = 1, 
         neff = asap3$dat$catch_Neff[,1],
         catch_cv = asap3$dat$catch_cv[,1])

rec_catch_age_comps <- rec_catch_compile %>% select(1:9) %>%
  rowwise() %>%
  mutate(
    total = sum(c_across(-catch)),
    across(-c(catch, total), ~ .x / total)
  ) %>%
  ungroup() %>%
  select(-total) %>%
  mutate(fleet = 2, 
         neff = asap3$dat$catch_Neff[,3],
         catch_cv = asap3$dat$catch_cv[,3])

catch_age_comps <- rbind(com_catch_age_comps,
                         rec_catch_age_comps
)

#indices

#NECWIN 1 aggregate index units 2
index_NECWIN <- asap3$dat$IAA_mats[[1]] 
index_NECWIN_compile <- tibble(year = index_NECWIN[,1], index_agg = index_NECWIN[,2], index_cv = index_NECWIN[,3], 
                               a1 = index_NECWIN[,4], a2 = index_NECWIN[,5], a3 = index_NECWIN[,6], 
                               a4= index_NECWIN[,7], a5= index_NECWIN[,8], a6= index_NECWIN[,9], 
                               a7= index_NECWIN[,10], a8= index_NECWIN[,11], index_no = 1,
                               index_neff = index_NECWIN[,12])
index_NECWIN_compile_agecomp <- index_NECWIN_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a8), c_across(a1:a8) == -999, NA), na.rm = TRUE),
    across(a1:a8, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#NECSPR 2 aggregate index units 2
index_NECSPR <- asap3$dat$IAA_mats[[2]] 
index_NECSPR_compile <- tibble(year = index_NECSPR[,1], index_agg = index_NECSPR[,2], index_cv = index_NECSPR[,3], 
                               a1 = index_NECSPR[,4], a2 = index_NECSPR[,5], a3 = index_NECSPR[,6], 
                               a4= index_NECSPR[,7], a5= index_NECSPR[,8], a6= index_NECSPR[,9], 
                               a7= index_NECSPR[,10], a8= index_NECSPR[,11], index_no = 1,
                               index_neff = index_NECSPR[,12])
index_NECSPR_compile_agecomp <- index_NECSPR_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a8), c_across(a1:a8) == -999, NA), na.rm = TRUE),
    across(a1:a8, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))


#NECFAL 3 aggregate index units 2
index_NECFAL <- asap3$dat$IAA_mats[[3]]
index_NECFAL_compile <- tibble(year = index_NECFAL[,1], index_agg = index_NECFAL[,2], index_cv = index_NECFAL[,3], 
                               a1 = index_NECFAL[,4], a2 = index_NECFAL[,5], a3 = index_NECFAL[,6], 
                               a4= index_NECFAL[,7], a5= index_NECFAL[,8], a6= index_NECFAL[,9], 
                               a7= index_NECFAL[,10], a8= index_NECFAL[,11], index_no = 2, 
                               index_neff = index_NECFAL[,12])
index_NECFAL_compile_agecomp <- index_NECFAL_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a8), c_across(a1:a8) == -999, NA), na.rm = TRUE),
    across(a1:a8, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#CTSPR 4 aggregate index units 2
index_CTSPR <- asap3$dat$IAA_mats[[4]] 
index_CTSPR_compile <- tibble(year = index_CTSPR[,1], index_agg = index_CTSPR[,2], index_cv = index_CTSPR[,3], 
                              a1 = index_CTSPR[,4], a2 = index_CTSPR[,5], a3 = index_CTSPR[,6], 
                              a4= index_CTSPR[,7], a5= index_CTSPR[,8], a6= index_CTSPR[,9], 
                              a7= index_CTSPR[,10], a8= index_CTSPR[,11], index_no = 4, 
                              index_neff = index_CTSPR[,12])
index_CTSPR_compile_agecomp <- index_CTSPR_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a8), c_across(a1:a8) == -999, NA), na.rm = TRUE),
    across(a1:a8, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#CTSPR 5 aggregate index units 2
index_CTFAL <- asap3$dat$IAA_mats[[5]] 
index_CTFAL_compile <- tibble(year = index_CTFAL[,1], index_agg = index_CTFAL[,2], index_cv = index_CTFAL[,3], 
                              a1 = index_CTFAL[,4], a2 = index_CTFAL[,5], a3 = index_CTFAL[,6], 
                              a4= index_CTFAL[,7], a5= index_CTFAL[,8], a6= index_CTFAL[,9], 
                              a7= index_CTFAL[,10], a8= index_CTFAL[,11], index_no = 5, 
                              index_neff = index_CTFAL[,12])
index_CTFAL_compile_agecomp <- index_CTFAL_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a8), c_across(a1:a8) == -999, NA), na.rm = TRUE),
    across(a1:a8, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#NYDEC 6 aggregate index units 2
index_NYDEC <- asap3$dat$IAA_mats[[6]] 
index_NYDEC_compile <- tibble(year = index_NYDEC[,1], index_agg = index_NYDEC[,2], index_cv = index_NYDEC[,3], 
                              a1 = index_NYDEC[,4], a2 = index_NYDEC[,5], a3 = index_NYDEC[,6], 
                              a4= index_NYDEC[,7], a5= index_NYDEC[,8], a6= index_NYDEC[,9], 
                              a7= index_NYDEC[,10], a8= index_NYDEC[,11], index_no = 6, 
                              index_neff = index_NYDEC[,12])
index_NYDEC_compile_agecomp <- index_NYDEC_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a8), c_across(a1:a8) == -999, NA), na.rm = TRUE),
    across(a1:a8, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#MAFALKG 8 aggregate index units 1
index_MAFALKG <- asap3$dat$IAA_mats[[8]] 
index_MAFALKG_compile <- tibble(year = index_MAFALKG[,1], index_agg = index_MAFALKG[,2], index_cv = index_MAFALKG[,3], 
                                a1 = index_MAFALKG[,4], a2 = index_MAFALKG[,5], a3 = index_MAFALKG[,6], 
                                a4= index_MAFALKG[,7], a5= index_MAFALKG[,8], a6= index_MAFALKG[,9], 
                                a7= index_MAFALKG[,10], a8= index_MAFALKG[,11], index_no = 8, 
                                index_neff = index_MAFALKG[,12])
index_MAFALKG_compile_agecomp <- index_MAFALKG_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a8), c_across(a1:a8) == -999, NA), na.rm = TRUE),
    across(a1:a8, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#NJKG 11 aggregate index units 1
index_NJKG <- asap3$dat$IAA_mats[[11]] 
index_NJKG_compile <- tibble(year = index_NJKG[,1], index_agg = index_NJKG[,2], index_cv = index_NJKG[,3], 
                             a1 = index_NJKG[,4], a2 = index_NJKG[,5], a3 = index_NJKG[,6], 
                             a4= index_NJKG[,7], a5= index_NJKG[,8], a6= index_NJKG[,9], 
                             a7= index_NJKG[,10], a8= index_NJKG[,11], index_no = 11, 
                             index_neff = index_NJKG[,12])
index_NJKG_compile_agecomp <- index_NJKG_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a8), c_across(a1:a8) == -999, NA), na.rm = TRUE),
    across(a1:a8, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#URIGSO 12 aggregate index units 2
index_URIGSO <- asap3$dat$IAA_mats[[12]] 
index_URIGSO_compile <- tibble(year = index_URIGSO[,1], index_agg = index_URIGSO[,2], index_cv = index_URIGSO[,3], 
                               a1 = index_URIGSO[,4], a2 = index_URIGSO[,5], a3 = index_URIGSO[,6], 
                               a4= index_URIGSO[,7], a5= index_URIGSO[,8], a6= index_URIGSO[,9], 
                               a7= index_URIGSO[,10], a8= index_URIGSO[,11], index_no = 12, 
                               index_neff = index_URIGSO[,12])
index_URIGSO_compile_agecomp <- index_URIGSO_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a8), c_across(a1:a8) == -999, NA), na.rm = TRUE),
    across(a1:a8, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#VIMSYOY 14 aggregate index units 2
index_VIMSYOY <- asap3$dat$IAA_mats[[14]] 
index_VIMSYOY_compile <- tibble(year = index_VIMSYOY[,1], index_agg = index_VIMSYOY[,2], index_cv = index_VIMSYOY[,3], 
                                a1 = index_VIMSYOY[,4], a2 = index_VIMSYOY[,5], a3 = index_VIMSYOY[,6], 
                                a4= index_VIMSYOY[,7], a5= index_VIMSYOY[,8], a6= index_VIMSYOY[,9], 
                                a7= index_VIMSYOY[,10], a8= index_VIMSYOY[,11], index_no = 14, 
                                index_neff = index_VIMSYOY[,12])
index_VIMSYOY_compile_agecomp <- index_VIMSYOY_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a8), c_across(a1:a8) == -999, NA), na.rm = TRUE),
    across(a1:a8, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#NEAMAP Spring 15 aggregate index units 2
index_NEAMAPspr <- asap3$dat$IAA_mats[[15]] 
index_NEAMAPspr_compile <- tibble(year = index_NEAMAPspr[,1], index_agg = index_NEAMAPspr[,2], index_cv = index_NEAMAPspr[,3], 
                                  a1 = index_NEAMAPspr[,4], a2 = index_NEAMAPspr[,5], a3 = index_NEAMAPspr[,6], 
                                  a4= index_NEAMAPspr[,7], a5= index_NEAMAPspr[,8], a6= index_NEAMAPspr[,9], 
                                  a7= index_NEAMAPspr[,10], a8= index_NEAMAPspr[,11], index_no = 15, 
                                  index_neff = index_NEAMAPspr[,12])
index_NEAMAPspr_compile_agecomp <- index_NEAMAPspr_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a8), c_across(a1:a8) == -999, NA), na.rm = TRUE),
    across(a1:a8, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#NEAMAP Fall 16 aggregate index units 2
index_NEAMAPfal <- asap3$dat$IAA_mats[[16]] 
index_NEAMAPfal_compile <- tibble(year = index_NEAMAPfal[,1], index_agg = index_NEAMAPfal[,2], index_cv = index_NEAMAPfal[,3], 
                                  a1 = index_NEAMAPfal[,4], a2 = index_NEAMAPfal[,5], a3 = index_NEAMAPfal[,6], 
                                  a4= index_NEAMAPfal[,7], a5= index_NEAMAPfal[,8], a6= index_NEAMAPfal[,9], 
                                  a7= index_NEAMAPfal[,10], a8= index_NEAMAPfal[,11], index_no = 16, 
                                  index_neff = index_NEAMAPfal[,12])
index_NEAMAPfal_compile_agecomp <- index_NEAMAPfal_compile  %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a8), c_across(a1:a8) == -999, NA), na.rm = TRUE),
    across(a1:a8, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#RI Coop Trap 17 aggregate index units 2
index_RIcooptrap <- asap3$dat$IAA_mats[[17]] 
index_RIcooptrap_compile <- tibble(year = index_RIcooptrap[,1], index_agg = index_RIcooptrap[,2], index_cv = index_RIcooptrap[,3], 
                                   a1 = index_RIcooptrap[,4], a2 = index_RIcooptrap[,5], a3 = index_RIcooptrap[,6], 
                                   a4= index_RIcooptrap[,7], a5= index_RIcooptrap[,8], a6= index_RIcooptrap[,9], 
                                   a7= index_RIcooptrap[,10], a8= index_RIcooptrap[,11], index_no = 17, 
                                   index_neff = index_RIcooptrap[,12])
index_RIcooptrap_compile_agecomp <- index_RIcooptrap_compile  %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a8), c_across(a1:a8) == -999, NA), na.rm = TRUE),
    across(a1:a8, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#form dataframe with all indices 
indices_bound <- rbind(index_NECWIN_compile, 
                       index_NECFAL_compile,
                       index_CTSPR_compile,
                       index_CTFAL_compile,
                       index_NYDEC_compile,
                       index_MAFALKG_compile,
                       index_NJKG_compile,
                       index_URIGSO_compile,
                       index_VIMSYOY_compile,
                       index_NEAMAPspr_compile,
                       index_NEAMAPfal_compile,
                       index_RIcooptrap_compile
)

indices_agecomp_bound <- rbind(index_NECWIN_compile_agecomp, 
                               index_NECFAL_compile_agecomp,
                               index_CTSPR_compile_agecomp,
                               index_CTFAL_compile_agecomp,
                               index_NYDEC_compile_agecomp,
                               index_MAFALKG_compile_agecomp,
                               index_NJKG_compile_agecomp,
                               index_URIGSO_compile_agecomp,
                               index_VIMSYOY_compile_agecomp,
                               index_NEAMAPspr_compile_agecomp,
                               index_NEAMAPfal_compile_agecomp,
                               index_RIcooptrap_compile_agecomp
)

########## make input data ########## 

input_data <- list()
input_data$ages = 1:8
input_data$years = 1984:2024 #length comps started in 1984 
input_data$lengths = seq(from = 2.5, to = 60.5, by = 2) # length bins
input_data$n_fleets = 2 # number of fleets is now 2 
input_data$n_indices = 12 # number of surveys 
n_years = length(input_data$years)
n_ages = length(input_data$ages)
n_lengths = length(input_data$lengths)

##### catch and index info ##### 

#Agg Catch
input_data$agg_catch <- matrix(catch$catch, ncol = input_data$n_fleets, nrow = n_years) #Obs
input_data$catch_cv = matrix(catch$catch_cv, ncol = input_data$n_fleets, nrow = n_years) # Obs error

#adjust CV
#input_data$catch_cv[,4] <- 0.22

# Length comps (fishery): 

#code to reorder 
len_comps2 <- len_comps %>%
  mutate(year = rep(input_data$years, input_data$n_fleets)) %>%
  arrange(year, fleet)

input_data$catch_pal = array(as.matrix(len_comps2[,2:31]), dim = c(input_data$n_fleets, n_years, n_lengths)) #change this when adjusting bins
input_data$catch_NeffL = matrix(len_comps$neff, ncol = input_data$n_fleets, nrow = n_years) #not actually the NeffL of comm catch; just having it here as a dummy value until we get comm length data 

#adjust NeffL 
#input_data$catch_NeffL[,4][4] <- 1
#input_data$catch_NeffL[,4][14] <- 1

#Age comps (fishery):

#code to reorder 
catch_age_comps2 <- catch_age_comps %>%
  mutate(year = rep(input_data$years, input_data$n_fleets)) %>%
  arrange(year, fleet)

input_data$catch_paa = array(as.matrix(catch_age_comps2[2:9]), dim = c(input_data$n_fleets, n_years, n_ages)) # Obs
input_data$catch_paa[input_data$catch_paa == -999] = 0 #check this; maybe make more consistent with other methodology

input_data$catch_Neff = matrix(catch$neff, ncol = input_data$n_fleets, nrow = n_years) #for Neff of age comps 

#Agg Index
input_data$agg_indices = matrix(indices_bound$index_agg, ncol = input_data$n_indices, nrow = n_years) # Obs
input_data$index_cv = matrix(indices_bound$index_cv, ncol = input_data$n_indices, nrow = n_years) # Obs error

#replace -999 with CV value <- double check this but it seems to be working
fix_matrix <- function(mat) {
  apply(mat, 2, function(col) {
    good_idx <- which(col != -999) 
    if (length(good_idx) == 0) return(col)
    for (i in which(col == -999)) {
      nearest <- good_idx[which.min(abs(good_idx - i))]
      col[i] <- col[nearest]
    }
    col
  })
}
input_data$index_cv <- fix_matrix(input_data$index_cv)

#Other index info
input_data$units_indices = matrix(1L, nrow = n_years, ncol = input_data$n_indices) # 0 = numbers, 1 = biomass in WHAM demo; but seems like 1s and 2s in ASAP file
input_data$units_indices <- input_asap$data$units_indices #this way also works 
input_data$fracyr_indices <- input_asap$data$fracyr_indices 

#make use_indices 0 for data gaps
input_data$use_indices <- matrix(1L, nrow = n_years, ncol = input_data$n_indices) 

index_cv_og = matrix(indices_bound$index_cv, ncol = input_data$n_indices, nrow = n_years) #take equivalent matrix and identify gaps 
original_missing <- index_cv_og == -999
input_data$use_indices[original_missing] <- 0 #substitute all gaps with 0s 

#CTFAL has year where there is CV but no data; ASAP just turns that year off; hard code for now to turn that CTFAL year into 0
input_data$use_indices[,4][27] <- 0
input_data$index_Neff = matrix(indices_agecomp_bound$index_neff, ncol = input_data$n_indices, nrow = n_years)
input_data$index_Neff[input_data$index_Neff == 0] = -999 #this seems interchangeable

#not sure if this is right but going with it for now; check prepare_wham_input from ASAP read-in to see what it does with this <- turns to 0s?
indices_agecomp_bound2 <- indices_agecomp_bound %>%
  mutate(year = rep(input_data$years, input_data$n_indices)) %>%
  arrange(year, index_no)

input_data$index_paa = array(as.matrix(indices_agecomp_bound2[,4:11]), dim = c(input_data$n_indices, n_years, n_ages)) # Obs
input_data$index_paa[input_data$index_paa == -999] = 0 

# switches for length and age data: don't have length data for indices yet so this stays off 

#catch paa
input_data$use_catch_paa = matrix(1, nrow = n_years, ncol = input_data$n_fleets) # 1 = fit, 0 = don't fit

#catch pal 
input_data$use_catch_pal = matrix(0, nrow = n_years, ncol = input_data$n_fleets) # 1 = fit, 0 = don't fit

#index paa
input_data$use_index_paa = matrix(1, nrow = n_years, ncol = input_data$n_indices) # 1 = fit, 0 = don't fit
input_asap$data$use_index_paa
#turn off ones wtih missing data 
original_missing <- index_cv_og == -999
input_data$use_index_paa[original_missing] <- 0

#hard code CTFAL for now 
input_data$use_index_paa[,4][27] <- 0

#make sure indices without age comps have it turned off 
input_data$use_index_paa[,6:9] <- 0 

#index pal <- doubt we will ever have this information 
input_data$use_index_pal = matrix(0, nrow = n_years, ncol = input_data$n_indices) # 1 = fit, 0 = don't fit

# More information:

#maturity 
maturity <- asap3$dat$maturity
input_data$maturity = as.matrix(maturity) # maturity-at-age

#weight-at-age matrices 
input_data$waa <- input_asap$data$waa 

# weight-at-age pointers information:
#input_data$waa_pointer_fleets = input_asap$data$waa_pointer_fleets[c(1,3)] # catch WAA will use landings information for now; perhaps we can have average of landings and discards?

#calculate weighted mean of landings and discards WAA matrices for combined commercial and recreational fleets to create two new matrices 

comland <- asap3$dat$CAA_mats[[1]][,c(1:8)]
comdisc <- asap3$dat$CAA_mats[[2]][,c(1:8)]
recland <- asap3$dat$CAA_mats[[3]][,c(1:8)]
recdisc <- asap3$dat$CAA_mats[[4]][,c(1:8)]

waa_comland <- input_data$waa[1, ,]
waa_comdisc <- input_data$waa[2, ,]
waa_recland <- input_data$waa[3, ,]
waa_recdisc <- input_data$waa[4, ,]

# weighted mean weight-at-age for commercial fleets 
num_12 <- (comland * waa_comland) + (comdisc * waa_comdisc)
den_12 <- comland + comdisc
waa_12 <- num_12 / den_12

# fallback to mean weight where combined catch is 0 or NA (unweighted arithmetic mean across component fleets for that year and age)
zero_12 <- (den_12 == 0) | is.na(den_12)
mean_12 <- apply(input_data$waa[1:2, , , drop = FALSE], c(2, 3), mean, na.rm = TRUE)
mean_12[is.nan(mean_12)] <- NA_real_
waa_12[zero_12] <- mean_12[zero_12]

# weighted mean weight-at-age for recreational fleets 
num_34 <- (recland * waa_recland) + (recdisc * waa_recdisc)
den_34 <- recland + recdisc
waa_34 <- num_34 / den_34

# fallback to mean weight where combined catch is 0 or NA (unweighted arithmetic mean across component fleets for that year and age)
zero_34 <- (den_34 == 0) | is.na(den_34)
mean_34 <- apply(input_data$waa[3:4, , , drop = FALSE], c(2, 3), mean, na.rm = TRUE)
mean_34[is.nan(mean_34)] <- NA_real_
waa_34[zero_34] <- mean_34[zero_34]

# replace first two matrices in array with the new weight-at-age matrices, we still need 3-7 to be the same  
input_data$waa[1, , ] <- waa_12
input_data$waa[2, , ] <- waa_34

#still keep old matrices since waa_pointer_indices, waa_pointer_totcatch, waa_pointer_ssb, waa_pointer_jan1 will point to the same matrices 

input_data$waa_pointer_fleets = input_asap$data$waa_pointer_fleets[c(1,2)]
input_data$waa_pointer_indices = input_asap$data$waa_pointer_indices
input_data$waa_pointer_totcatch = input_asap$data$waa_pointer_totcatch
input_data$waa_pointer_ssb = input_asap$data$waa_pointer_ssb
input_data$waa_pointer_jan1 = input_asap$data$waa_pointer_jan1

##selex pointers 
input_data$selblock_pointer_fleets = input_asap$data$selblock_pointer_fleets[,c(1:2)] #changed this
input_data$selblock_pointer_indices = input_asap$data$selblock_pointer_indices

#other things
input_data$fracyr_SSB <- input_asap$data$fracyr_SSB 
#input_data$Fbar_ages = 1:8
input_data$bias_correct_process = 1 # do process bias correction, 0 = no, 1 = yes
input_data$bias_correct_observation = 1

##parameters 

#catchability
input_data$q <- asap3$dat$q_ini[1:input_data$n_indices] #rep(1.125e-10, times = input_data$n_indices)
#n1 pars 
input_data$N1_ini <- asap3$dat$N1_ini

#need something to ideally specify M so we don't forget <- default is same as in ASAP file (0.2)

saveRDS(input_data, "~/Desktop/WHAMdiscards/ChapterVersion/scup/scup_growth_inputdata_combined_2025.rds")
