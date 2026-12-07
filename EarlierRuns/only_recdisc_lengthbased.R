
# models looking at the consequences of only having recreational discards be length-based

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

#### scup models, all split fleet ####

input_data <- readRDS("~/Desktop/WHAMdiscards/wham-recfish/scup_growth/scup_growth_inputdata_split.rds")#manually formed dataframe from scup_catchatlength.R or scup_catchatlength_split.R 

asap3 <- read_asap3_dat("~/Desktop/WHAMdiscards/scupdata/MTA2023_NEWSET_ESS_V1_1984.dat")

input_asap <- prepare_wham_input(asap3)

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

# selectivity 
selectivity1 <-list(model = list(
  "logistic",
  "age-specific",
  "logistic","logistic",
  "len-double-normal","len-double-normal",
  "age-specific","decreasing-logistic","age-specific",
  "decreasing-logistic","decreasing-logistic",
  "age-specific","age-specific","age-specific","age-specific"
),
fix_pars =  list(
  #fleets
  NULL, #comm land 
  c(3,8), #comm disc 
  NULL, #rec land 
  NULL, #rec land 
  c(1:4), #rec disc 
  c(1:2,4), #rec disc c(1:4) for LAA 2_2
  
  #indices <- from ASAP except for NECFAL being decreasing logistic 
  c(1:2,4:8), #NECWIN 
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
  
  c(2,0.3), 
  c(2,0.3), 
  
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
input_data$use_catch_pal[,3] <- 0
input_data$use_catch_pal[,4] <- 1

input_data$use_catch_paa[,3] <- 1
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
                SD_vals = c(1,9), 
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
  LAA = list(LAA_vals = c(10.94942, 16.61677, 21.35465, 25.31549, 28.62672, 31.3949, 33.70908, 35.64372), re = c("none"), est_pars = NULL, SD_vals = c(1,9), SD_est = c(1:2)), #SD_vals = c(2.319748e-60,1.270338e+01), SD_est = NULL), 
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
  LAA = list(LAA_vals = c(10.94942, 16.61677, 21.35465, 25.31549, 28.62672, 31.3949, 33.70908, 35.64372), re = c("none"), est_pars = c(2,3,5), SD_vals = c(1,9), SD_est = c(1:2)), #SD_vals = c(2.319748e-60,1.270338e+01), SD_est = NULL), 
  LW = list(init_vals = c(9.368381e-07, 3.136318), re = c("none", "none"), est_pars = NULL)
)

#not sure where else to specify this
input1$par$mean_rec_pars <- input_asap$par$mean_rec_pars
input1$par$log_F1 <- input_asap$par$log_F1
input1$data$Fbar_ages <- 5

### pull better starting selectivity values ### 
my_modelsave2 <- readRDS("~/Desktop/WHAMdiscards/scup_growth2/scup_split_startingselex.rds") #from VBgrowth1 run 
#saveRDS(my_modelsave2, "~/Desktop/WHAMdiscards/scup_growth2/scup_split_startingselex.rds")

#input1$par$logit_selpars[3,] <- my_modelsave2$rep$logit_selpars[3,] #extract transformed selectivity parameters 
#input1$par$logit_selpars[4,] <- my_modelsave2$rep$logit_selpars[4,]
input1$par$logit_selpars[5,] <- my_modelsave2$rep$logit_selpars[5,]
input1$par$logit_selpars[6,] <- my_modelsave2$rep$logit_selpars[6,]

### run model ###

my_model1 = fit_wham(MakeADFun.silent = FALSE, input = input1, do.retro = FALSE, do.osa = FALSE) 
check_convergence(my_model1)

#plot_wham_output(my_model1, dir.main = "~/Desktop/WHAMdiscards/scup_growth3/scup_recdisconly_LAA2_2", out.type = "pdf")
#saveRDS(my_model1, "~/Desktop/WHAMdiscards/scup_growth3/scup_recdisconly_LAA2_2/scup_recdisconly_LAA2_2.rds")
#my_model1 <- readRDS("~/Desktop/WHAMdiscards/scup_growth3/scup_recdisconly_LAA2_2/scup_recdisconly_LAA2_2.rds")

peels <- retro(my_model1)
my_model1$peels <- peels

#### bluefish models, all split fleet ####

input_data <- readRDS("~/Desktop/WHAMdiscards/wham-recfish/bluefish_growth/bluefish_growth_inputdata_split.rds") #manually formed dataframe from bluefish_catchatlength_split.R

asap3 <- read_asap3_dat("~/Desktop/WHAMdiscards/bluefishdata/BLF25.dat")

input_asap <- prepare_wham_input(asap3)

#switch
ReducedIndex = "No"

if(ReducedIndex == "Yes"){
  input_data$use_index_paa <- input_data$use_index_paa[,c(1:3)] #pull the index columns that you want 
  input_data$use_index_pal <- input_data$use_index_pal[,c(1:3)]
  input_data$use_indices <- input_data$use_indices[,c(1:3)]
  input_data$index_cv <- input_data$index_cv[,c(1:3)]
  input_data$agg_indices <- input_data$agg_indices[,c(1:3)]
  input_data$units_indices <- input_data$units_indices[c(1:3)]
  input_data$index_Neff <- input_data$index_Neff[,c(1:3)]
  input_data$n_indices <- 3
  input_data$fracyr_indices <- input_data$fracyr_indices[,c(1:3)]
  input_data$index_paa <- input_data$index_paa[c(1:3),,]
  input_data$waa_pointer_indices <- input_data$waa_pointer_indices[c(1:3)]
  input_data$selblock_pointer_indices <- input_data$selblock_pointer_indices[,c(1:3)] #if this works I'll also need to find some way to reassign selectivity pointers easily 
  input_data$q <- input_data$q[c(1:3)]
}

# create WHAM input 

#with length data
selectivity1 <-list(model = list(
  #fleets
  "age-specific","age-specific",
  "age-specific","age-specific","age-specific",
  "len-logistic","len-logistic",
  
  #index
  "age-specific","age-specific","logistic","age-specific","age-specific","age-specific","age-specific","age-specific","age-specific"
),
fix_pars =  list(
  #fleets
  c(2:3),
  c(3,7),
  c(3,7),
  c(3:4,7),
  c(3,7),
  NULL,
  NULL,
  
  #indices 
  c(1),
  c(1:2),
  NULL,
  c(1),
  c(1:6),
  c(3),
  c(1:6),
  c(1:2,5:7),
  c(1:6)
),
initial_pars = list(
  #fleets 
  asap3$dat$sel_ini[[1]][,1][1:7],
  asap3$dat$sel_ini[[2]][,1][1:7],
  asap3$dat$sel_ini[[3]][,1][1:7],
  asap3$dat$sel_ini[[4]][,1][1:7],
  asap3$dat$sel_ini[[5]][,1][1:7],
  
  c(40,0.3),
  c(40,0.3),
  
  #indices
  asap3$dat$index_sel_ini[[1]][,1][1:7],
  asap3$dat$index_sel_ini[[2]][,1][1:7], 
  asap3$dat$index_sel_ini[[3]][,1][8:9], #logistic
  asap3$dat$index_sel_ini[[4]][,1][1:7],
  asap3$dat$index_sel_ini[[5]][,1][1:7],
  asap3$dat$index_sel_ini[[6]][,1][1:7],
  asap3$dat$index_sel_ini[[7]][,1][1:7],
  asap3$dat$index_sel_ini[[8]][,1][1:7],
  asap3$dat$index_sel_ini[[9]][,1][1:7]
  
),
re = list(
  "none","none","none","none","none","none","none",
  "none","none","none","none","none","none","none","none","none"
)
)

#more convenient location to turn PAL and PAA on/off 

input_data$use_catch_pal[,1] <- 0
input_data$use_catch_pal[,2] <- 0
input_data$use_catch_pal[,3] <- 1

input_data$use_catch_paa[,1] <- 1
input_data$use_catch_paa[,2] <- 1
input_data$use_catch_paa[,3] <- 0

#reassign selblock pointers

input_data$selblock_pointer_fleets <- cbind(input_data$selblock_pointer_fleets, rep(6, nrow(input_data$selblock_pointer_fleets)))
input_data$selblock_pointer_fleets[,3][16:40] <- 7

input_data$selblock_pointer_indices[,1] <- 8
input_data$selblock_pointer_indices[,2] <- 9
input_data$selblock_pointer_indices[,3] <- 10
input_data$selblock_pointer_indices[,4] <- 11
input_data$selblock_pointer_indices[,5] <- 12
input_data$selblock_pointer_indices[,6] <- 13
input_data$selblock_pointer_indices[,7] <- 14
input_data$selblock_pointer_indices[,8] <- 15
input_data$selblock_pointer_indices[,9] <- 16

# bluefish_split_VBgrowth1 <- VB growth for age-length transition and WAA for biomass 
input2 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0,
                N1_pars = input_data$N1_ini),
  selectivity = selectivity1,
  age_comp = "multinomial",
  growth = list(model = 'vB_classic', 
                init_vals =c(0.254, 86, 7), 
                est_pars = c(1:3), 
                SD_vals = c(1,9), 
                SD_est = 1:2,
                re = c("none", "none", "none")) 
)

# bluefish_split_VBgrowth2 <- VB growth for age-length transition and biomass 
input2 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0,
                N1_pars = input_data$N1_ini),
  selectivity = selectivity1,
  age_comp = "multinomial",
  growth = list(model = 'vB_classic', 
                init_vals =c(0.254, 86, 7), 
                est_pars = c(1:3), 
                SD_vals = c(1,9), 
                SD_est = 1:2,
                re = c("none", "none", "none")), 
  LW = list(init_vals = c(8.200989e-02, 1.425864e-06), re = c("none", "none"), est_pars = NULL) #averaged assessment L-W: 0.0000126, 3, model-estimated L-W: 8.200989e-02, 1.425864e-06
)

# bluefish_split_Richardsgrowth1 <- Richards growth for age-length transition and WAA for biomass 
input2 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0,
                N1_pars = input_data$N1_ini),
  selectivity = selectivity1,
  age_comp = "multinomial",
  growth = list(model = 'Richards', 
                init_vals =c(0.254, 86, 13, 1), # estimated value of L1 from VB growth runs
                est_pars = c(4), 
                SD_vals = c(1,9), 
                SD_est = 1:2,
                re = c("none", "none", "none", "none")) 
)

# bluefish_split_Richardsgrowth2 <- Richards growth for age-length transition and biomass 
input2 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0,
                N1_pars = input_data$N1_ini),
  selectivity = selectivity1,
  age_comp = "multinomial",
  growth = list(model = 'Richards', 
                init_vals =c(0.254, 86, 13, 1), # estimated value of L1 from VB growth runs
                est_pars = c(1:2,4), 
                SD_vals = c(1,9), 
                SD_est = 1:2,
                re = c("none", "none", "none", "none")), 
  LW = list(init_vals = c(8.200989e-02, 1.425864e-06), re = c("none", "none"), est_pars = NULL) #averaged assessment L-W: 0.0000126, 3, model-estimated L-W: 
) #0.0000126, 3

# bluefish_split_LAA1 <- nonparametric LAA for age-length transition and WAA for biomass, fixing all LAA params
input2 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0,
                N1_pars = input_data$N1_ini),
  selectivity = selectivity1,
  age_comp = "multinomial",
  LAA = list(c(LAA_vals = 12.02514, 28.61831, 41.48949, 51.47356, 59.21813, 65.22552, 69.88541), re = c("none"), est_pars = NULL, SD_vals = c(1,9), SD_est = c(1:2))
)

# bluefish_split_LAA1_2 <- nonparametric LAA for age-length transition and WAA for biomass, estimating some LAA params
input2 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0,
                N1_pars = input_data$N1_ini),
  selectivity = selectivity1,
  age_comp = "multinomial",
  LAA = list(c(LAA_vals = 12.02514, 28.61831, 41.48949, 51.47356, 59.21813, 65.22552, 69.88541), re = c("none"), est_pars = c(1,3,5,7), SD_vals = c(1,9), SD_est = c(1:2))
)

# bluefish_split_LAA2 <- nonparametric LAA for age-length transition and L-W for biomass, fixing all LAA params
input2 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0,
                N1_pars = input_data$N1_ini),
  selectivity = selectivity1,
  age_comp = "multinomial",
  LAA = list(c(LAA_vals = 12.02514, 28.61831, 41.48949, 51.47356, 59.21813, 65.22552, 69.88541), re = c("none"), est_pars = NULL, SD_vals = c(1,9), SD_est = c(1:2)),
  LW = list(init_vals = c(8.200989e-02, 1.425864e-06), re = c("none", "none"), est_pars = NULL) 
)

# bluefish_split_LAA2_2 <- nonparametric LAA for age-length transition and L-W for biomass, estimating some LAA params
input2 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0,
                N1_pars = input_data$N1_ini),
  selectivity = selectivity1,
  age_comp = "multinomial",
  LAA = list(c(LAA_vals = 12.02514, 28.61831, 41.48949, 51.47356, 59.21813, 65.22552, 69.88541), re = c("none"), est_pars = c(1,3,5,7), SD_vals = c(1,9), SD_est = c(1:2)),
  LW = list(init_vals = c(8.200989e-02, 1.425864e-06), re = c("none", "none"), est_pars = NULL) 
)

#not sure where else to specify this
input2$par$mean_rec_pars <- input_asap$par$mean_rec_pars
input2$par$log_F1 <- c(-2.995732,-2.995732,-2.995732) #input_asap$par$log_F1 added extra fleet here 
input2$data$Fbar_ages <- c(2,3)
input2$par$M_a <- input_asap$par$M_a 

### pull better starting selectivity values ### 
# bluefish_recdisconly_Richards1
# bluefish_recdisconly_Richards2

#my_modelsave2 <- readRDS("~/Desktop/WHAMdiscards/bluefish_growth2/bluefish_split_VBgrowth1/bluefish_split_VBgrowth1.rds")

#extract transformed selectivity parameters 

#comm
#input2$par$logit_selpars[1,] <- my_modelsave2$rep$logit_selpars[1,] 
#input2$par$logit_selpars[2,] <- my_modelsave2$rep$logit_selpars[2,]

#rec
#input2$par$logit_selpars[3,] <- my_modelsave2$rep$logit_selpars[3,] 
#input2$par$logit_selpars[4,] <- my_modelsave2$rep$logit_selpars[4,]
#input2$par$logit_selpars[5,] <- my_modelsave2$rep$logit_selpars[5,]
input2$par$logit_selpars[6,] <- my_modelsave2$rep$logit_selpars[6,]
input2$par$logit_selpars[7,] <- my_modelsave2$rep$logit_selpars[7,]

fit_asap <- fit_wham(input2, do.retro = FALSE, do.osa = FALSE, do.sdrep = TRUE)
fit_asap$opt$convergence
check_convergence(fit_asap)

exp(fit_asap$parList$growth_a) 
exp(fit_asap$parList$LW_a) 
fit_asap$input$par$logit_selpars 

#plot_wham_output(fit_asap, dir.main = "~/Desktop/WHAMdiscards/bluefish_growth3/bluefish_recdisconly_LAA1_2", out.type = "pdf")
#saveRDS(fit_asap, "~/Desktop/WHAMdiscards/bluefish_growth3/bluefish_recdisconly_LAA1_2/bluefish_recdisconly_LAA1_2.rds")
#fit_asap <- readRDS("~/Desktop/WHAMdiscards/bluefish_growth3/bluefish_recdisconly_LAA1_2/bluefish_recdisconly_LAA1_2.rds")

peels <- retro(fit_asap)
fit_asap$peels <- peels
