
# WHAM-growth model runs fitting to scup catch-at-length data 

## runs
# scup_split_VBgrowth1 <- VB growth for age-length transition and WAA for biomass <- 3.51E-04
# scup_split_VBgrowth2 <- VB growth for age-length transition and biomass <- 2.32e-09 

# scup_split_Richardsgrowth1 <- Richards growth for age-length transition and WAA for biomass <- 1.21e-06 
# scup_split_Richardsgrowth2 <- Richards growth for age-length transition and biomass <- 1.47e-09 

# scup_split_LAA1 <- nonparametric LAA for age-length transition and WAA for biomass, all LAA pars fixed <- 1.54e-09 
# scup_split_LAA1_2 <- nonparametric LAA for age-length transition and WAA for biomass, some LAA pars estimated <- 2.30e-09 
# scup_split_LAA2 <- nonparametric LAA for age-length transition and biomass, all LAA pars fixed <- 2.82e-09
# scup_split_LAA2_2 <- nonparametric LAA for age-length transition and biomass, some LAA pars estimated <- 2.03e-09 

# scup_combined_VBgrowth1 <- VB growth for age-length transition and WAA for biomass <- 1.45e-10 
# scup_combined_VBgrowth2 <- VB growth for age-length transition and biomass <- 1.29e-10 

# scup_combined_Richardsgrowth1 <- Richards growth for age-length transition and WAA for biomass <- 6.48e-10 
# scup_combined_Richardsgrowth2 <- Richards growth for age-length transition and biomass <- 1.74e-03 

# scup_combined_LAA1 <- nonparametric LAA for age-length transition and WAA for biomass, all LAA pars fixed <- 1.17e-10 
# scup_combined_LAA1_2 <- nonparametric LAA for age-length transition and WAA for biomass, some LAA pars estimated <- 1.42e-10 
# scup_combined_LAA2 <- nonparametric LAA for age-length transition and biomass, all LAA pars fixed <- 1.44e-10 
# scup_combined_LAA2_2 <- nonparametric LAA for age-length transition and biomass, some LAA pars estimated <- 5.52e-11 

#pak::pkg_install("GiancarloMCorrea/wham@growth", lib = "~/Desktop/WHAM/WHAMgrowth")
library("wham", lib.loc = "~/Desktop/WHAM/WHAMgrowth")
#.libPaths(c("~/Desktop/WHAM/WHAMgrowth", .libPaths()))
library(readxl)
library(ggplot2)
library(dplyr)
library(readr) 
library(dplyr) 
library(tidyr) 
library(stringr) 
library(purrr)

#### split recreational landings and discards models ####

input_data <- readRDS("~/Desktop/WHAMdiscards/wham-recfish/scup_growth/scup_growth_inputdata_split.rds")#manually formed dataframe from scup_catchatlength.R or scup_catchatlength_split.R 

#switch
ReducedIndex = "Yes"

if(ReducedIndex == "Yes"){
  input_data$use_index_paa <- input_data$use_index_paa[,c(1:5,9:12)] #pull the index columns that you want 
  input_data$use_index_pal <- input_data$use_index_pal[,c(1:5,9:12)]
  input_data$use_indices <- input_data$use_indices[,c(1:5,9:12)]
  input_data$index_cv <- input_data$index_cv[,c(1:5,9:12)]
  input_data$agg_indices <- input_data$agg_indices[,c(1:5,9:12)]
  input_data$units_indices <- input_data$units_indices[c(1:5,9:12)]
  input_data$index_Neff <- input_data$index_Neff[,c(1:5,9:12)]
  input_data$n_indices <- 9 #this might not do anything
  input_data$fracyr_indices <- input_data$fracyr_indices[,c(1:5,9:12)]
  input_data$index_paa <- input_data$index_paa[c(1:5,9:12),,]
  input_data$waa_pointer_indices <- input_data$waa_pointer_indices[c(1:5,9:12)]
  input_data$selblock_pointer_indices <- input_data$selblock_pointer_indices[,c(1:5,9:12)] #if this works I'll also need to find some way to reassign selectivity pointers easily 
  input_data$q <- input_data$q[c(1:5,9:12)]
}

# create WHAM input 

# selectivity 

# VB growth for age-length transition and WAA for biomass (also works for nonparametric LAA 1)

selectivity1 <-list(model = list(
  "logistic",
  "age-specific",
  "len-double-normal","len-double-normal",
  "len-double-normal","len-double-normal",
  "age-specific","decreasing-logistic","age-specific",
  "decreasing-logistic","decreasing-logistic",
  "age-specific","age-specific","age-specific","age-specific"
),
fix_pars =  list(
  #fleets
  NULL,     #comm land 
  c(3,8),   #comm disc 
  c(2:4),   #rec land 
  NULL,     #rec land 
  c(1:2,4), #rec disc 
  c(1:2,4), #rec disc 
  
  #indices <- from ASAP except for NECFAL being decreasing logistic 
  c(1,4:8),          #NECWIN
  #c(1:2),           #NECSPR
  NULL,              #NECFAL
  c(1:7),            #CTDEEP spr
  NULL,              #CTDEEP fal
  NULL,              #NYDEC
  #c(1:8),           #MAFAL
  #c(1:8),           #NJKG
  #c(2:3),           #URIGSO
  c(1:8),            #VIMSYOY
  c(1:2,4:8),        #NEAMAP spr
  c(1:3,8),          #NEAMAP fal
  c(1,3:4)           #RIcoop
),
initial_pars = list(
  #fleets 
  
  c(2,0.3), 
  
  c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), 
  
  c(22,-2,4,4,-5,-2), 
  c(22,-2,4,4,-5,-2), 
  
  c(18,-2,4,4,-5,-2),
  c(20,-2,4,4,-5,-2), #20 is probably better for later blocks par 1 
  
  #indices
  c(0,1,1,0.1,0.1,0.1,0.1,0.1), #1 NECWIN
  #c(0,1,1,1,1,1,1,1),          #2 NECSPR
  c(2,0.3),                     #3 NECFAL
  c(0,1,1,1,1,1,1,1),           #4 CTDEEP spr
  c(2,0.3),                     #5 CTDEEP fal
  c(2,0.3),                     #6 NYDEC
  #c(1,1,1,0,0,0,0,0),          #8 MAFAL
  #c(1,1,1,0,0,0,0,0),          #11 NJKG
  #c(1,1,1,0,0,0,0,0),          #12 URIGSO
  c(1,0,0,0,0,0,0,0),           #14 VIMSYOY
  c(0,1,1,0,0,0,0,0),           #15 NEAMAP spr
  c(1,1,1,0,0,0,0,0),           #16 NEAMAP fal
  c(0.01,0.5,1,1,1,1,1,1)       #17 RIcoop
),
re = list(
  "none", 
  "none", 
  "none", "none",
  "none", "none",
  
  "none","none","none","none",
  "none","none","none","none",
  "none"
)
)

# VB growth for age-length transition and biomass, Richards growth 1 & nonparametric LAA 1

selectivity1 <-list(model = list(
  "logistic",
  "age-specific",
  "len-double-normal","len-double-normal",
  "len-double-normal","len-double-normal",
  "age-specific","decreasing-logistic","age-specific",
  "decreasing-logistic","decreasing-logistic",
  "age-specific","age-specific","age-specific","age-specific"
),
fix_pars =  list(
  #fleets
  NULL, #comm land 
  c(3,8), #comm disc 
  c(2:4), #rec land 
  c(2:4), #rec land 
  c(1:2,4), #rec disc 
  c(1:2,4), #rec disc 
  
  #indices <- from ASAP except for NECFAL being decreasing logistic 
  c(1,4:8), #NECWIN #originally 
  #c(1:2),    #NECSPR
  NULL,       #NECFAL
  c(1:7),     #CTDEEP spr
  NULL,       #CTDEEP fal
  NULL,       #NYDEC
  #c(1:8),    #MAFAL
  #c(1:8),    #NJKG
  #c(2:3),    #URIGSO
  c(1:8),     #VIMSYOY
  c(1:2,4:8), #NEAMAP spr
  c(1:3,8),   #NEAMAP fal
  c(1,3:4)    #RIcoop
),
initial_pars = list(
  #fleets <- reduced indices 
  
  c(2,0.3), 
  
  c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), 
  
  c(22,-2,4,4,-5,-2), 
  c(22,-2,4,4,-5,-2), 
  
  c(18,-2,4,4,-5,-2),
  c(20,-2,4,4,-5,-2), #20 is probably better for later blocks par 1 
  
  #indices
  c(0,1,1,0.1,0.1,0.1,0.1,0.1),           #1 NECWIN
  #c(0,1,1,1,1,1,1,1),                    #2 NECSPR
  c(2,0.3),                               #3 NECFAL
  c(0,1,1,1,1,1,1,1),                     #4 CTDEEP spr
  c(2,0.3), #c(1,1,1,1,1,0.03,0.03,0.03), #5 CTDEEP fal
  c(2,0.3), #c(1,1,1,0,0,0,0,0),          #6 NYDEC
  #c(1,1,1,0,0,0,0,0),                    #8 MAFAL
  #c(1,1,1,0,0,0,0,0),                    #11 NJKG
  #c(1,1,1,0,0,0,0,0),                    #12 URIGSO
  c(1,0,0,0,0,0,0,0),                     #14 VIMSYOY
  c(0,1,1,0,0,0,0,0),                     #15 NEAMAP spr
  c(1,1,1,0,0,0,0,0),                     #16 NEAMAP fal
  c(0.01,0.5,1,1,1,1,1,1)                 #17 RIcoop
),
re = list(
  "none", 
  "none", 
  "none", "none",
  "none", "none",
  
  "none","none","none","none",
  "none","none","none","none",
  "none"
)
)

# nonparametric LAA 2 and Richards growth 2

selectivity1 <-list(model = list(
  "logistic",
  "age-specific",
  "len-double-normal","len-double-normal",
  "len-double-normal","len-double-normal",
  "age-specific","decreasing-logistic","age-specific",
  "decreasing-logistic","decreasing-logistic",
  "age-specific","age-specific","age-specific","age-specific"
),
fix_pars =  list(
  #fleets
  NULL,     #comm land 
  c(3,8),   #comm disc 
  c(2:4),   #rec land 
  c(2:4),     #rec land 
  c(1:2,4), #rec disc 
  c(1:4), #rec disc 
  
  #indices <- from ASAP except for NECFAL being decreasing logistic 
  c(1,4:8),          #NECWIN
  #c(1:2),           #NECSPR
  NULL,              #NECFAL
  c(1:7),            #CTDEEP spr
  NULL,              #CTDEEP fal
  NULL,              #NYDEC
  #c(1:8),           #MAFAL
  #c(1:8),           #NJKG
  #c(2:3),           #URIGSO
  c(1:8),            #VIMSYOY
  c(1:2,4:8),        #NEAMAP spr
  c(1:3,8),          #NEAMAP fal
  c(1,3:4)           #RIcoop
),
initial_pars = list(
  #fleets 
  
  c(2,0.3), 
  
  c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), 
  
  c(22,-2,4,4,-5,-2), 
  c(22,-2,4,4,-5,-2), 
  
  c(18,-2,4,4,-5,-2),
  c(20,-2,4,4,-5,-2), #20 is probably better for later blocks par 1 
  
  #indices
  c(0,1,1,0.1,0.1,0.1,0.1,0.1), #1 NECWIN
  #c(0,1,1,1,1,1,1,1),          #2 NECSPR
  c(2,0.3),                     #3 NECFAL
  c(0,1,1,1,1,1,1,1),           #4 CTDEEP spr
  c(2,0.3),                     #5 CTDEEP fal
  c(2,0.3),                     #6 NYDEC
  #c(1,1,1,0,0,0,0,0),          #8 MAFAL
  #c(1,1,1,0,0,0,0,0),          #11 NJKG
  #c(1,1,1,0,0,0,0,0),          #12 URIGSO
  c(1,0,0,0,0,0,0,0),           #14 VIMSYOY
  c(0,1,1,0,0,0,0,0),           #15 NEAMAP spr
  c(1,1,1,0,0,0,0,0),           #16 NEAMAP fal
  c(0.01,0.5,1,1,1,1,1,1)       #17 RIcoop
),
re = list(
  "none", 
  "none", 
  "none", "none",
  "none", "none",
  
  "none","none","none","none",
  "none","none","none","none",
  "none"
)
)

## change selblock indexing from asap configurations

#if doing one per fleet 
input_data$selblock_pointer_fleets[,1] <- 1
input_data$selblock_pointer_fleets[,2] <- 2

#if doing 2 or 3 blocks for fleet 3 
input_data$selblock_pointer_fleets[,3][1:16] <- 3
input_data$selblock_pointer_fleets[,3][17:39] <- 4

#if doing 2 or 3 blocks for fleet 4
input_data$selblock_pointer_fleets[,4][1:16] <- 5
input_data$selblock_pointer_fleets[,4][17:39] <- 6

#indices (change starting index no. depending on how many landings blocks there are)
input_data$selblock_pointer_indices[,1] <- 7
input_data$selblock_pointer_indices[,2] <- 8
input_data$selblock_pointer_indices[,3] <- 9
input_data$selblock_pointer_indices[,4] <- 10
input_data$selblock_pointer_indices[,5] <- 11
input_data$selblock_pointer_indices[,6] <- 12
input_data$selblock_pointer_indices[,7] <- 13
input_data$selblock_pointer_indices[,8] <- 14
input_data$selblock_pointer_indices[,9] <- 15

#more convenient location to turn PAL and PAA on/off 
input_data$use_catch_pal[,3] <- 1
input_data$use_catch_pal[,4] <- 1

input_data$use_catch_paa[,3] <- 0
input_data$use_catch_paa[,4] <- 0

# VB growth for age-length transition and WAA for biomass (modified old name growth13_midpoint_binshift1)
input1 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0, 
                N1_pars = input_data$N1_ini
  ),
  selectivity = selectivity1,
  age_comp = "multinomial",
  growth = list(model = 'vB_classic', 
                init_vals = c(0.15, 47, 7), 
                est_pars =  c(1), 
                SD_vals = c(3,7),  
                SD_est = c(1:2),
                re = c("none", "none", "none")) 
)

# VB growth for age-length transition and biomass (modified old name scupgrowth8_3_binshift1)
input1 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0, 
                N1_pars = input_data$N1_ini
  ),
  selectivity = selectivity1,
  age_comp = "multinomial",
  growth = list(model = 'vB_classic', 
                init_vals = c(0.1768785, 35.4249434, 8.1187472), 
                est_pars =  c(1:2), 
                SD_vals = c(1,9), #c(1.058357,12.631419),  
                SD_est = c(1:2),
                re = c("none", "none", "none")), 
  LW = list(init_vals = c(9.368381e-07, 3.136318), re = c("none", "none"), est_pars = NULL) 
)

# Richards growth for age-length transition and WAA for biomass
input1 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0, 
                N1_pars = input_data$N1_ini
  ),
  selectivity = selectivity1,
  age_comp = "multinomial",
  growth = list(model = 'Richards', 
                init_vals = c(0.15, 47, 7, 1), 
                est_pars =  c(4), 
                SD_vals = c(3,7),  
                SD_est = c(1:2),
                re = c("none", "none", "none", "none")) 
)

# Richards growth for age-length transition and biomass 
input1 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0, 
                N1_pars = input_data$N1_ini
  ),
  selectivity = selectivity1,
  age_comp = "multinomial",
  growth = list(model = 'Richards', 
                init_vals = c(0.1768785, 35.4249434, 8.1187472, 0.5636227), #from previous Richards' growth run
                est_pars =  NULL, 
                SD_vals = c(1,9), #c(1.058357,12.631419),  
                SD_est = c(1:2),
                re = c("none", "none", "none", "none")), 
  LW = list(init_vals = c(9.368381e-07, 3.136318), re = c("none", "none"), est_pars = NULL) 
)

# Nonparametric LAA for age-length transition and WAA for biomass (modified old name scupgrowth4), fixing all LAA pars
input1 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0, 
                N1_pars = input_data$N1_ini
  ),
  selectivity = selectivity1,
  age_comp = "multinomial",
  LAA = list(LAA_vals = c(10.94942, 16.61677, 21.35465, 25.31549, 28.62672, 31.3949, 33.70908, 35.64372), re = c("none"), est_pars = NULL, SD_vals = c(1,9), SD_est = c(1:2))
)

# Nonparametric LAA for age-length transition and WAA for biomass (modified old name scupgrowth7), estimating some LAA pars
input1 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0, 
                N1_pars = input_data$N1_ini
  ),
  selectivity = selectivity1,
  age_comp = "multinomial",
  LAA = list(LAA_vals = c(10.94942, 16.61677, 21.35465, 25.31549, 28.62672, 31.3949, 33.70908, 35.64372), re = c("none"), est_pars = c(2,3,5), SD_vals = c(1,9), SD_est = c(1:2))
)

# Nonparametric LAA for age-length transition and biomass (modified old name scupgrowth5), fixing all LAA pars
input1 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0, 
                N1_pars = input_data$N1_ini
  ),
  selectivity = selectivity1,
  age_comp = "multinomial",
  LAA = list(LAA_vals = c(10.94942, 16.61677, 21.35465, 25.31549, 28.62672, 31.3949, 33.70908, 35.64372), re = c("none"), est_pars = NULL, SD_vals = c(2.319748e-60,1.270338e+01), SD_est = NULL), 
  LW = list(init_vals = c(9.368381e-07, 3.136318), re = c("none", "none"), est_pars = NULL)
)

# Nonparametric LAA for age-length transition and biomass (modified old name scupgrowth6), estimating some LAA pars
input1 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0, 
                N1_pars = input_data$N1_ini
  ),
  selectivity = selectivity1,
  age_comp = "multinomial",
  LAA = list(LAA_vals = c(10.94942, 16.61677, 21.35465, 25.31549, 28.62672, 31.3949, 33.70908, 35.64372), re = c("none"), est_pars = c(2,3,5), SD_vals = c(2.319748e-60, 1.808964e+01), SD_est = NULL), 
  LW = list(init_vals = c(9.368381e-07, 3.136318), re = c("none", "none"), est_pars = NULL)
)

#not sure where else to specify this
input1$par$mean_rec_pars <- input_asap$par$mean_rec_pars
input1$par$log_F1 <- input_asap$par$log_F1
input1$data$Fbar_ages <- 5

### pull better starting selectivity values ### 
my_modelsave2 <- readRDS("~/Desktop/WHAMdiscards/scup_growth2/scup_split_startingselex.rds") #from VBgrowth1 run 
#saveRDS(my_modelsave2, "~/Desktop/WHAMdiscards/scup_growth2/scup_split_startingselex.rds")

input1$par$logit_selpars[3,] <- my_modelsave2$rep$logit_selpars[3,] #extract transformed selectivity parameters 
input1$par$logit_selpars[4,] <- my_modelsave2$rep$logit_selpars[4,]
input1$par$logit_selpars[5,] <- my_modelsave2$rep$logit_selpars[5,]
input1$par$logit_selpars[6,] <- my_modelsave2$rep$logit_selpars[6,]

### run model ###

my_model1 = fit_wham(MakeADFun.silent = FALSE, input = input1, do.retro = FALSE, do.osa = FALSE) 
check_convergence(my_model1)

#plot_wham_output(my_model1, dir.main = "~/Desktop/WHAMdiscards/scup_growth2/scup_split_LAA2_2", out.type = "pdf")
#saveRDS(my_model1, "~/Desktop/WHAMdiscards/scup_growth2/scup_split_LAA2_2/scup_split_LAA2_2.rds")
#my_model1 <- readRDS("~/Desktop/WHAMdiscards/scup_growth2/scup_split_LAA2_2/scup_split_LAA2_2.rds")

peels <- retro(my_model1)
my_model1$peels <- peels

#### combined recreational landings and discards models ####

input_data <- readRDS("~/Desktop/WHAMdiscards/wham-recfish/scup_growth/scup_growth_inputdata_combined.rds") #manually formed dataframe from scup_catchatlength_combined.R 

#switch
ReducedIndex = "Yes"

if(ReducedIndex == "Yes"){
  input_data$use_index_paa <- input_data$use_index_paa[,c(1:5,9:12)] #pull the index columns that you want 
  input_data$use_index_pal <- input_data$use_index_pal[,c(1:5,9:12)]
  input_data$use_indices <- input_data$use_indices[,c(1:5,9:12)]
  input_data$index_cv <- input_data$index_cv[,c(1:5,9:12)]
  input_data$agg_indices <- input_data$agg_indices[,c(1:5,9:12)]
  input_data$units_indices <- input_data$units_indices[c(1:5,9:12)]
  input_data$index_Neff <- input_data$index_Neff[,c(1:5,9:12)]
  input_data$n_indices <- 9 #this might not do anything
  input_data$fracyr_indices <- input_data$fracyr_indices[,c(1:5,9:12)]
  input_data$index_paa <- input_data$index_paa[c(1:5,9:12),,]
  input_data$waa_pointer_indices <- input_data$waa_pointer_indices[c(1:5,9:12)]
  input_data$selblock_pointer_indices <- input_data$selblock_pointer_indices[,c(1:5,9:12)] #if this works I'll also need to find some way to reassign selectivity pointers easily 
  input_data$q <- input_data$q[c(1:5,9:12)]
}

#selectivity
selectivity1 <-list(model = list(
  "logistic",
  "len-double-normal","len-double-normal",
  
  "age-specific","decreasing-logistic","age-specific",
  "decreasing-logistic","decreasing-logistic",
  "age-specific","age-specific","age-specific","age-specific"#,"age-specific","age-specific"
),
fix_pars =  list(
  #fleets
  NULL,   #comm 
  c(2:4), #rec
  c(2:4), #rec
  
  #indices <- from ASAP except for NECFAL being decreasing logistic 
  c(1:2), #c(1,4:8),   #NECWIN
  #c(1:2),             #NECSPR
  NULL, #c(1,6:8),     #NECFAL
  c(1:7), #c(1:4),     #CTDEEP spr
  NULL, #c(1,6:8),     #CTDEEP fal
  NULL, #c(1,4:8),     #NYDEC
  #c(1:8),             #MAFAL
  #c(1:8),             #NJKG
  #c(2:3),             #URIGSO
  c(1:8),              #VIMSYOY
  c(1:2,4:8),          #NEAMAP spr
  c(1:3,8),            #NEAMAP fal
  c(1,3:4)             #RIcoop
),
initial_pars = list(
  #fleets <- reduced indices 
  
  c(2,0.3), 
  c(22,-2,4,4,-5,-2), 
  c(22,-2,4,4,-5,-2), 
  
  #indices
  c(0,1,1,0.1,0.1,0.1,0.1,0.1), #1 NECWIN
  #c(0,1,1,1,1,1,1,1), #3 NECSPR
  c(2,0.3), #3 NECFAL
  c(0,1,1,1,1,1,1,1), #4 CTDEEP spr
  c(2,0.3), #c(1,1,1,1,1,0.03,0.03,0.03), #5 CTDEEP fal
  c(2,0.3), #c(1,1,1,0,0,0,0,0), #6 NYDEC
  #c(1,1,1,0,0,0,0,0), #8 MAFAL
  #c(1,1,1,0,0,0,0,0), #11 NJKG
  #c(1,1,1,0,0,0,0,0), #12 URIGSO
  c(1,0,0,0,0,0,0,0), #14 VIMSYOY
  c(0,1,1,0,0,0,0,0), #15 NEAMAP spr
  c(1,1,1,0,0,0,0,0), #16 NEAMAP fal
  c(0.01,0.5,1,1,1,1,1,1) #17 RIcoop
),
re = list(
  "none", "none", "none",
  
  "none","none","none","none",
  "none","none","none","none",
  "none"
)
)

## change selblock indexing from asap configurations

#if doing one per fleet 
input_data$selblock_pointer_fleets[,1] <- 1

input_data$selblock_pointer_fleets[,2][1:16] <- 2
input_data$selblock_pointer_fleets[,2][17:39] <- 3

#indices (change starting index no. depending on how many landings blocks there are)
input_data$selblock_pointer_indices[,1] <- 4
input_data$selblock_pointer_indices[,2] <- 5
input_data$selblock_pointer_indices[,3] <- 6
input_data$selblock_pointer_indices[,4] <- 7
input_data$selblock_pointer_indices[,5] <- 8
input_data$selblock_pointer_indices[,6] <- 9
input_data$selblock_pointer_indices[,7] <- 10
input_data$selblock_pointer_indices[,8] <- 11
input_data$selblock_pointer_indices[,9] <- 12

#more convenient location to turn PAL and PAA on/off 
input_data$use_catch_pal[,1] <- 0
input_data$use_catch_pal[,2] <- 1

input_data$use_catch_paa[,1] <- 1
input_data$use_catch_paa[,2] <- 0

# VB growth for age-length transition and WAA for biomass
input1 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0, 
                N1_pars = input_data$N1_ini
  ),
  selectivity = selectivity1,
  age_comp = "multinomial",
  growth = list(model = 'vB_classic', 
                init_vals = c(0.15, 47, 7), 
                est_pars =  NULL, 
                SD_vals = c(3,7),  
                SD_est = c(1:2),
                re = c("none", "none", "none")) 
)

# VB growth for age-length transition and biomass 
input1 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0, 
                N1_pars = input_data$N1_ini
  ),
  selectivity = selectivity1,
  age_comp = "multinomial",
  growth = list(model = 'vB_classic', 
                init_vals = c(0.15, 47, 7), 
                est_pars =  NULL, 
                SD_vals = c(1,9), #c(1.058357,12.631419),  
                SD_est = c(1:2),
                re = c("none", "none", "none")), 
  LW = list(init_vals = c(9.368381e-07, 3.136318), re = c("none", "none"), est_pars = NULL) 
)

# Richards growth for age-length transition and WAA for biomass
input1 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0, 
                N1_pars = input_data$N1_ini
  ),
  selectivity = selectivity1,
  age_comp = "multinomial",
  growth = list(model = 'Richards', 
                init_vals = c(0.15, 47, 7, 3.808415e-04), #estimated from previous Richards' growth run
                est_pars =  NULL, 
                SD_vals = c(3,7),  
                SD_est = c(1:2),
                re = c("none", "none", "none", "none")) 
)

# Richards growth for age-length transition and biomass
input1 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0, 
                N1_pars = input_data$N1_ini
  ),
  selectivity = selectivity1,
  age_comp = "multinomial",
  growth = list(model = 'Richards', 
                init_vals = c(0.15, 47, 7, 1), 
                est_pars =  c(1:4), 
                SD_vals = c(1.058357,12.631419),  
                SD_est = c(1:2),
                re = c("none", "none", "none", "none")), 
  LW = list(init_vals = c(9.368381e-07, 3.136318), re = c("none", "none"), est_pars = NULL) 
)

#nonparametric LAA for age-length transition and WAA for biomass, fixing all LAA pars 
input1 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0, 
                N1_pars = input_data$N1_ini
  ),
  selectivity = selectivity1,
  age_comp = "multinomial",
  LAA = list(LAA_vals = c(10.94942, 16.61677, 21.35465, 25.31549, 28.62672, 31.3949, 33.70908, 35.64372), re = c("none"), est_pars = NULL, SD_vals = c(1,9), SD_est = c(1:2))
)

#nonparametric LAA for age-length transition and WAA for biomass, estimating some LAA pars 
input1 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0, 
                N1_pars = input_data$N1_ini
  ),
  selectivity = selectivity1,
  age_comp = "multinomial",
  LAA = list(LAA_vals = c(10.94942, 16.61677, 21.35465, 25.31549, 28.62672, 31.3949, 33.70908, 35.64372), re = c("none"), est_pars = c(2,3,5), SD_vals = c(1,9), SD_est = c(1:2))
)

#nonparametric LAA for age-length transition and for biomass, fixing all LAA pars 
input1 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0, 
                N1_pars = input_data$N1_ini
  ),
  selectivity = selectivity1,
  age_comp = "multinomial",
  LAA = list(LAA_vals = c(10.94942, 16.61677, 21.35465, 25.31549, 28.62672, 31.3949, 33.70908, 35.64372), re = c("none"), est_pars = NULL, SD_vals = c(1,9), SD_est = c(1:2)),
  LW = list(init_vals = c(9.368381e-07, 3.136318), re = c("none", "none"), est_pars = NULL)
)

#nonparametric LAA for age-length transition and for biomass, estimating some LAA pars 
input1 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0, 
                N1_pars = input_data$N1_ini
  ),
  selectivity = selectivity1,
  age_comp = "multinomial",
  LAA = list(LAA_vals = c(10.94942, 16.61677, 21.35465, 25.31549, 28.62672, 31.3949, 33.70908, 35.64372), re = c("none"), est_pars = c(2,4,5), SD_vals = c(1,9), SD_est = c(1:2)),
  LW = list(init_vals = c(9.368381e-07, 3.136318), re = c("none", "none"), est_pars = NULL)
)

#not sure where else to specify this
input1$par$mean_rec_pars <- input_asap$par$mean_rec_pars
input1$par$log_F1 <- input_asap$par$log_F1[c(1,3)] #this is also by fleet
input1$data$Fbar_ages <- 5

my_modelsave2 <- readRDS("~/Desktop/WHAMdiscards/scup_growth2/scup_combined_startingselex.rds") #from VBgrowth1 run 1.45e-10 
input1$par$logit_selpars[1,] <- my_modelsave2$rep$logit_selpars[1,] #extract transformed selectivity parameters 
input1$par$logit_selpars[2,] <- my_modelsave2$rep$logit_selpars[2,] 
input1$par$logit_selpars[3,] <- my_modelsave2$rep$logit_selpars[3,]

### run model ###

my_model1 = fit_wham(MakeADFun.silent = FALSE, input = input1, do.retro = FALSE, do.osa = FALSE) 
check_convergence(my_model1)

#plot_wham_output(my_model1, dir.main = "~/Desktop/WHAMdiscards/scup_growth2/scup_combined_LAA2_2", out.type = "pdf")
#saveRDS(my_model1, "~/Desktop/WHAMdiscards/scup_growth2/scup_combined_LAA2_2/scup_combined_LAA2_2.rds")
#my_model1 <- readRDS("~/Desktop/WHAMdiscards/scup_growth2/scup_combined_LAA2_2/scup_combined_LAA2_2.rds")

peels <- retro(my_model1)
my_model1$peels <- peels

