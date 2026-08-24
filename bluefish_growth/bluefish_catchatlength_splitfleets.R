
#code for aggregating catch-at-age and catch-at-length data for bluefish with rec landings and discards in different fleets
#don't have ALK for splitting catch-at-age into rec landings and discards; need to either get it or figure out a reasonable assumption 
#not splitting comm landings and discards as contribution of comm discards to bluefish catch is negligible 

library(dplyr)
library(tidyr)
library(data.table)
library(tibble)
library(readxl)
library(stringr)

#read in seasonal L-W parameters 

LW_half1 <- tibble(
  HALF = 1, a = 0.00001288211, b = 2.983707
)

LW_half2 <- tibble(
  HALF = 2, a = 0.00001233176, b = 3.019130
)

#table of seasonal L-W
LW_bound <- rbind(LW_half1,LW_half2) %>%
  mutate(HALF = as.character(HALF)) #this can be changed depending on what HALF is in other dataframes

############### RECREATIONAL CATCH-AT-LENGTH #################

# unchanged from bluefish_catchatlength_combinedfleets.R script; just pull saved objects from there

############### COMMERCIAL CATCH-AT-LENGTH #################

# unchanged from bluefish_catchatlength_combinedfleets.R script; just pull saved objects from there

# PREPARE WHAM INPUT FILE ########

#code for forming matrices and input data for bluefish WHAM-growth using expanded length frequencies 

library(readxl)
library("wham", lib.loc = "~/Desktop/WHAM/WHAMgrowth") #growth branch, otherwise some syntax below would need to be edited
library(ggplot2)
library(dplyr)
library(readr) 
library(dplyr) 
library(tidyr) 
library(stringr) 
library(purrr)

#asap for things we need from it 
asap3 <- read_asap3_dat("~/Desktop/WHAMdiscards/bluefishdata/BLF25.dat")

input_asap <- prepare_wham_input(asap3) 

###### commercial and recreational catch length data #####

#don't need the function for compiling all the .csv files like for scup 
#starting with just commercial and recreational catch 

alldata_comm <- comcatchatlength_strat %>% #final commercial catch-at-length object from bluefish_catchatlength.R script; eventually have this pull from a .rds file 
  rename(count = catchatlength_total, 
         length = LENGTH,
         year = YEAR)

#split into rec landing and discards

#landing
alldata_rec_land <- reccatchatlength_combined %>%
  rename(count = catchatlength_land_total, 
         length = LENGTH,
         year = YEAR) %>%
  select(-catchatlength_disc_total, -catchatlength_total) #keep these for rec landings and discards

#discard
alldata_rec_disc <- reccatchatlength_combined %>%
  rename(count = catchatlength_disc_total, 
         length = LENGTH,
         year = YEAR) %>%
  select(-catchatlength_land_total, -catchatlength_total) #keep these for rec landings and discards

#pivot and sum into 2cm bins commercial
com_land <- alldata_comm %>% 
  pivot_wider( names_from = length, 
               values_from = count, 
               values_fill = 0) 
num_cols <- names(com_land)[!is.na(suppressWarnings(as.numeric(names(com_land))))]
num_cols_sorted <- num_cols[order(as.numeric(num_cols))]
com_land <- com_land %>% relocate(all_of(num_cols_sorted), .after = year)
pairs <- split(num_cols, ceiling(seq_along(num_cols) / 2))

#function to sum 2cm bins
summed_cols <- lapply(pairs, function(p) {
  if (length(p) == 1) {
    com_land[[p[1]]]
  } else {
    com_land[[p[1]]] + com_land[[p[2]]]
  }
}) 
summed_df <- as.data.frame(summed_cols)
names(summed_df) <- sapply(pairs, `[`, 1)

#summed comm catch 
comm_catch_summed <- bind_cols(
  com_land["year"],
  summed_df
)

#com land proportion at length 

#new better function for doing this than in scup script 
comm_catch_prop <- comm_catch_summed %>%
  pivot_longer(cols = -1, names_to = "length_bin", values_to = "val") %>%
  group_by(across(1)) %>% # Groups by the first column (Year)
  mutate(prop = val / sum(val)) %>%
  select(-val) %>%
  pivot_wider(names_from = length_bin, values_from = prop) %>%
  ungroup() %>%
  mutate(
    fleet = 1,
    neff = asap3$dat$catch_Neff[, 1]
  )

#pivot and sum into 2cm bins recreational harvest
rec_land <- alldata_rec_land %>% 
  pivot_wider( names_from = length, 
               values_from = count, 
               values_fill = 0) 
num_cols <- names(rec_land)[!is.na(suppressWarnings(as.numeric(names(rec_land))))]
num_cols_sorted <- num_cols[order(as.numeric(num_cols))]
rec_land <- rec_land %>% relocate(all_of(num_cols_sorted), .after = year)
pairs <- split(num_cols, ceiling(seq_along(num_cols) / 2))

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
#View(rec_catch_summed)

#rec land proportion at length 
rec_land_prop <- rec_land_summed %>%
  pivot_longer(cols = -1, names_to = "length_bin", values_to = "val") %>%
  group_by(across(1)) %>% # Groups by the first column (Year)
  mutate(prop = val / sum(val)) %>%
  select(-val) %>%
  pivot_wider(names_from = length_bin, values_from = prop) %>%
  ungroup() %>%
  mutate(
    fleet = 2,
    neff = asap3$dat$catch_Neff[, 2]
  )
#View(rec_catch_prop)

#pivot and sum into 2cm bins recreational discards
rec_disc <- alldata_rec_disc %>% 
  pivot_wider( names_from = length, 
               values_from = count, 
               values_fill = 0) 
num_cols <- names(rec_disc)[!is.na(suppressWarnings(as.numeric(names(rec_disc))))]
num_cols_sorted <- num_cols[order(as.numeric(num_cols))]
rec_disc <- rec_disc %>% relocate(all_of(num_cols_sorted), .after = year)
pairs <- split(num_cols, ceiling(seq_along(num_cols) / 2))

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

#summed rec land 
rec_disc_summed <- bind_cols(
  rec_disc["year"],
  summed_df
)
#View(rec_catch_summed)

#rec land proportion at length 
rec_disc_prop <- rec_disc_summed %>%
  pivot_longer(cols = -1, names_to = "length_bin", values_to = "val") %>%
  group_by(across(1)) %>% # Groups by the first column (Year)
  mutate(prop = val / sum(val)) %>%
  select(-val) %>%
  pivot_wider(names_from = length_bin, values_from = prop) %>%
  ungroup() %>%
  mutate(
    fleet = 3,
    neff = asap3$dat$catch_Neff[, 2] #this will likely need to be tuned
  )

########## read data ############

#catch

#comm
com_catch <- asap3$dat$CAA_mats[[1]]
com_catch_cv <- asap3$dat$catch_cv[,1]
com_catch_Neff <- asap3$dat$catch_Neff[,1]
com_catch_compile <- tibble(catch = com_catch[,8], a1 = com_catch[,1], a2 = com_catch[,2], 
                            a3 = com_catch[,3], a4 = com_catch[,4], a5 = com_catch[,5], 
                            a6 = com_catch[,6], a7 = com_catch[,7], 
                            fleet = 1,catch_cv = com_catch_cv, neff = com_catch_Neff)

#rec <- should probably wait for ALK before messing with this 
rec_catch <- asap3$dat$CAA_mats[[2]]
rec_catch_cv <- asap3$dat$catch_cv[,2]
rec_catch_Neff <- asap3$dat$catch_Neff[,2]
rec_catch_compile <- tibble(catch = rec_catch[,8], a1 = rec_catch[,1], a2 = rec_catch[,2], 
                            a3 = rec_catch[,3], a4 = rec_catch[,4], a5 = rec_catch[,5], 
                            a6 = rec_catch[,6], a7 = rec_catch[,7],
                            fleet = 2, catch_cv = rec_catch_cv, neff = rec_catch_Neff)

# have agg catch, cv, and Neff for rec landing and discard fleets

rec_land_compile <- tibble(
  catch = reccatch_biomass_strat$TOTAL_MT_LAND,
  a1 = rec_catch[,1], a2 = rec_catch[,2], # just having these dummy age comps in here for now 
  a3 = rec_catch[,3], a4 = rec_catch[,4], a5 = rec_catch[,5], 
  a6 = rec_catch[,6], a7 = rec_catch[,7],
  fleet = 2,
  catch_cv = rec_catch_cv,
  neff = rec_catch_Neff
)

rec_disc_compile <- tibble(
  catch = reccatch_biomass_strat$TOTAL_MT_DISC,
  a1 = rec_catch[,1], a2 = rec_catch[,2], 
  a3 = rec_catch[,3], a4 = rec_catch[,4], a5 = rec_catch[,5], 
  a6 = rec_catch[,6], a7 = rec_catch[,7],
  fleet = 3,
  catch_cv = rec_catch_cv, #having both cv and Neff be the same for rec landings and discards now 
  neff = rec_catch_Neff
)

rec_catch_compile <- rbind(rec_land_compile,
                           rec_disc_compile
                           )

#overall catch 
catch <- rbind(com_catch_compile,
               rec_land_compile,
               rec_disc_compile #new split fleets
)

#form length comp stacked data frame 
len_comps <- rbind(comm_catch_prop, 
                   rec_land_prop,
                   rec_disc_prop
)

#age_composition data 
com_catch_age_comps <- com_catch_compile %>% select(1:8) %>%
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

# just having these dummy age comps in here for now 
rec_land_age_comps <- rec_land_compile %>% select(1:8) %>%
  rowwise() %>%
  mutate(
    total = sum(c_across(-catch)),
    across(-c(catch, total), ~ .x / total)
  ) %>%
  ungroup() %>%
  select(-total) %>%
  mutate(fleet = 2, 
         neff = asap3$dat$catch_Neff[,2],
         catch_cv = asap3$dat$catch_cv[,2])

rec_disc_age_comps <- rec_disc_compile %>% select(1:8) %>%
  rowwise() %>%
  mutate(
    total = sum(c_across(-catch)),
    across(-c(catch, total), ~ .x / total)
  ) %>%
  ungroup() %>%
  select(-total) %>%
  mutate(fleet = 3, 
         neff = asap3$dat$catch_Neff[,2],
         catch_cv = asap3$dat$catch_cv[,2])

catch_age_comps <- rbind(com_catch_age_comps,
                         rec_land_age_comps,
                         rec_disc_age_comps #split fleets
)

#indices

#NEFSC Inshore
index_NEFSC <- asap3$dat$IAA_mats[[1]] 
index_NEFSC_compile <- tibble(year = index_NEFSC[,1], index_agg = index_NEFSC[,2], index_cv = index_NEFSC[,3], 
                              a1 = index_NEFSC[,4], a2 = index_NEFSC[,5], a3 = index_NEFSC[,6], 
                              a4= index_NEFSC[,7], a5= index_NEFSC[,8], a6= index_NEFSC[,9], 
                              a7= index_NEFSC[,10], index_no = 1,
                              index_neff = index_NEFSC[,11])
index_NEFSC_compile_agecomp <- index_NEFSC_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#Bigelow
index_Bigelow <- asap3$dat$IAA_mats[[2]] 
index_Bigelow_compile <- tibble(year = index_Bigelow[,1], index_agg = index_Bigelow[,2], index_cv = index_Bigelow[,3], 
                                a1 = index_Bigelow[,4], a2 = index_Bigelow[,5], a3 = index_Bigelow[,6], 
                                a4= index_Bigelow[,7], a5= index_Bigelow[,8], a6= index_Bigelow[,9], 
                                a7= index_Bigelow[,10], index_no = 2,
                                index_neff = index_Bigelow[,11])
index_Bigelow_compile_agecomp <- index_Bigelow_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#MRIP
index_MRIP <- asap3$dat$IAA_mats[[3]] 
index_MRIP_compile <- tibble(year = index_MRIP[,1], index_agg = index_MRIP[,2], index_cv = index_MRIP[,3], 
                             a1 = index_MRIP[,4], a2 = index_MRIP[,5], a3 = index_MRIP[,6], 
                             a4= index_MRIP[,7], a5= index_MRIP[,8], a6= index_MRIP[,9], 
                             a7= index_MRIP[,10], index_no = 3,
                             index_neff = index_MRIP[,11])
index_MRIP_compile_agecomp <- index_MRIP_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#NEAMAP
index_NEAMAP <- asap3$dat$IAA_mats[[4]] 
index_NEAMAP_compile <- tibble(year = index_NEAMAP[,1], index_agg = index_NEAMAP[,2], index_cv = index_NEAMAP[,3], 
                               a1 = index_NEAMAP[,4], a2 = index_NEAMAP[,5], a3 = index_NEAMAP[,6], 
                               a4= index_NEAMAP[,7], a5= index_NEAMAP[,8], a6= index_NEAMAP[,9], 
                               a7= index_NEAMAP[,10], index_no = 4,
                               index_neff = index_NEAMAP[,11])
index_NEAMAP_compile_agecomp <- index_NEAMAP_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#SEAMAP0 
index_SEAMAP0 <- asap3$dat$IAA_mats[[5]] 
index_SEAMAP0_compile <- tibble(year = index_SEAMAP0[,1], index_agg = index_SEAMAP0[,2], index_cv = index_SEAMAP0[,3], 
                                a1 = index_SEAMAP0[,4], a2 = index_SEAMAP0[,5], a3 = index_SEAMAP0[,6], 
                                a4= index_SEAMAP0[,7], a5= index_SEAMAP0[,8], a6= index_SEAMAP0[,9], 
                                a7= index_SEAMAP0[,10], index_no = 5,
                                index_neff = index_SEAMAP0[,11])
index_SEAMAP0_compile_agecomp <- index_SEAMAP0_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#PSIGN
index_PSIGN <- asap3$dat$IAA_mats[[6]] 
index_PSIGN_compile <- tibble(year = index_PSIGN[,1], index_agg = index_PSIGN[,2], index_cv = index_PSIGN[,3], 
                              a1 = index_PSIGN[,4], a2 = index_PSIGN[,5], a3 = index_PSIGN[,6], 
                              a4= index_PSIGN[,7], a5= index_PSIGN[,8], a6= index_PSIGN[,9], 
                              a7= index_PSIGN[,10], index_no = 6,
                              index_neff = index_PSIGN[,11])
index_PSIGN_compile_agecomp <- index_PSIGN_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#Compound YOY
index_YOY <- asap3$dat$IAA_mats[[7]] 
index_YOY_compile <- tibble(year = index_YOY[,1], index_agg = index_YOY[,2], index_cv = index_YOY[,3], 
                            a1 = index_YOY[,4], a2 = index_YOY[,5], a3 = index_YOY[,6], 
                            a4= index_YOY[,7], a5= index_YOY[,8], a6= index_YOY[,9], 
                            a7= index_YOY[,10], index_no = 7,
                            index_neff = index_YOY[,11])
index_YOY_compile_agecomp <- index_YOY_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#ChesMMAP
index_CHESMMAP <- asap3$dat$IAA_mats[[8]] 
index_CHESMMAP_compile <- tibble(year = index_CHESMMAP[,1], index_agg = index_CHESMMAP[,2], index_cv = index_CHESMMAP[,3], 
                                 a1 = index_CHESMMAP[,4], a2 = index_CHESMMAP[,5], a3 = index_CHESMMAP[,6], 
                                 a4= index_CHESMMAP[,7], a5= index_CHESMMAP[,8], a6= index_CHESMMAP[,9], 
                                 a7= index_CHESMMAP[,10], index_no = 8,
                                 index_neff = index_CHESMMAP[,11])
index_CHESMMAP_compile_agecomp <- index_CHESMMAP_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#SEAMAP1
index_SEAMAP1 <- asap3$dat$IAA_mats[[9]] 
index_SEAMAP1_compile <- tibble(year = index_SEAMAP1[,1], index_agg = index_SEAMAP1[,2], index_cv = index_SEAMAP1[,3], 
                                a1 = index_SEAMAP1[,4], a2 = index_SEAMAP1[,5], a3 = index_SEAMAP1[,6], 
                                a4= index_SEAMAP1[,7], a5= index_SEAMAP1[,8], a6= index_SEAMAP1[,9], 
                                a7= index_SEAMAP1[,10], index_no = 9,
                                index_neff = index_SEAMAP1[,11])
index_SEAMAP1_compile_agecomp <- index_SEAMAP1_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#form dataframe with all indices 
indices_bound <- rbind(
  index_NEFSC_compile,
  index_Bigelow_compile,
  index_MRIP_compile,
  index_NEAMAP_compile,
  index_SEAMAP0_compile,
  index_PSIGN_compile,
  index_YOY_compile,
  index_CHESMMAP_compile,
  index_SEAMAP1_compile
)

indices_agecomp_bound <- rbind(
  index_NEFSC_compile_agecomp,
  index_Bigelow_compile_agecomp,
  index_MRIP_compile_agecomp,
  index_NEAMAP_compile_agecomp,
  index_SEAMAP0_compile_agecomp,
  index_PSIGN_compile_agecomp,
  index_YOY_compile_agecomp,
  index_CHESMMAP_compile_agecomp,
  index_SEAMAP1_compile_agecomp
)

########## make input data file ########## 

input_data <- list()
input_data$ages = 1:7
input_data$years = 1985:2024 #length comps started in 1984 
input_data$lengths = seq(from = 1.5, to = 99.5, by = 2) # length bins
input_data$n_fleets = as.integer(3) # number of fleets
input_data$n_indices = as.integer(9) # number of surveys 
n_years = length(input_data$years)
n_ages = length(input_data$ages)
n_lengths = length(input_data$lengths)

##### catch and index info ##### 

#Agg Catch
input_data$agg_catch <- matrix(catch$catch, ncol = input_data$n_fleets, nrow = n_years) #Obs
input_data$catch_cv = matrix(catch$catch_cv, ncol = input_data$n_fleets, nrow = n_years) # Obs error

# Length comps (fishery): 

#code to reorder 
len_comps2 <- len_comps %>%
  mutate(year = rep(input_data$years, input_data$n_fleets)) %>%
  arrange(year, fleet)

input_data$catch_pal = array(as.matrix(len_comps2[,2:50]), dim = c(input_data$n_fleets, n_years, n_lengths)) #34 for 3cm, 100 for 1cm, 50 for 2cm
input_data$catch_NeffL = matrix(len_comps$neff, ncol = input_data$n_fleets, nrow = n_years) 

#Age comps (fishery):

#code to reorder 
catch_age_comps2 <- catch_age_comps %>%
  mutate(year = rep(input_data$years, input_data$n_fleets)) %>%
  arrange(year, fleet)

input_data$catch_paa = array(as.matrix(catch_age_comps2[2:8]), dim = c(input_data$n_fleets, n_years, n_ages)) # Obs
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

#not sure if this is right but going with it for now; check prepare_wham_input from ASAP read-in to see what it does with this <- turns to 0s?
indices_agecomp_bound2 <- indices_agecomp_bound %>%
  mutate(year = rep(input_data$years, input_data$n_indices)) %>%
  arrange(year, index_no)

input_data$index_paa = array(as.matrix(indices_agecomp_bound2[,4:10]), dim = c(input_data$n_indices, n_years, n_ages)) # Obs
input_data$index_paa[input_data$index_paa == -999] = 0 

input_data$index_Neff = matrix(indices_agecomp_bound$index_neff, ncol = input_data$n_indices, nrow = n_years)
input_data$index_Neff[input_data$index_Neff == 0] = -999 #this seems interchangeable

# switches for length and age data: don't have length data for indices yet so this stays off 

#catch paa
input_data$use_catch_paa = matrix(0, nrow = n_years, ncol = input_data$n_fleets) # 1 = fit, 0 = don't fit
#input_data$use_catch_paa[,1] <- 1

#catch pal 
input_data$use_catch_pal = matrix(1, nrow = n_years, ncol = input_data$n_fleets) # 1 = fit, 0 = don't fit
#input_data$use_catch_pal[,1] <- 0

#index paa
input_data$use_index_paa = matrix(1, nrow = n_years, ncol = input_data$n_indices) # 1 = fit, 0 = don't fit

#turn off ones wtih missing data 
original_missing <- index_cv_og == -999
input_data$use_index_paa[original_missing] <- 0

input_data$use_index_paa[,5] <- 0
input_data$use_index_paa[,7] <- 0
input_data$use_index_paa[,9] <- 0

#index pal <- doubt we will ever have this information 
input_data$use_index_pal = matrix(0, nrow = n_years, ncol = input_data$n_indices) # 1 = fit, 0 = don't fit

#### more information and parameters ####

#maturity 
maturity <- asap3$dat$maturity
input_data$maturity = as.matrix(maturity) # maturity-at-age

#weight-at-age matrices 
input_data$waa <- input_asap$data$waa 

# weight-at-age pointers information:
input_data$waa_pointer_fleets = c(1,2,2) #input_asap$data$waa_pointer_fleets; giving rec disc the same as rec land for now
input_data$waa_pointer_indices = input_asap$data$waa_pointer_indices
input_data$waa_pointer_totcatch = input_asap$data$waa_pointer_totcatch
input_data$waa_pointer_ssb = input_asap$data$waa_pointer_ssb
input_data$waa_pointer_jan1 = input_asap$data$waa_pointer_jan1

##selex pointers
input_data$selblock_pointer_fleets = input_asap$data$selblock_pointer_fleets #this is going to need to be changed later anyways 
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

#natural mortality 
M <- asap3$dat$M

saveRDS(input_data, "~/Desktop/WHAMdiscards/wham-recfish/bluefish_growth/bluefish_growth_inputdata_split.rds")

