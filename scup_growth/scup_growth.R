
#early WHAM-growth model runs fitting to scup catch-at-length data 

#pak::pkg_install("GiancarloMCorrea/wham@growth", lib = "~/Desktop/WHAM/WHAMgrowth")
library("wham", lib.loc = "~/Desktop/WHAM/WHAMgrowth")
library(readxl)
library(ggplot2)
library(dplyr)
library(readr) 
library(dplyr) 
library(tidyr) 
library(stringr) 
library(purrr)

input_data #manually formed dataframe from scup_catchatlength.R

#temporary workaround to toggle indices on and off until I figure out a better way to make use_indices from the manual data entry work for entire indices like it does when reading in ASAP file: 
#unfortunately if adding back more indices with this method you need to re-run scup_catchatlength.R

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

#growth13_midpoint <- VB growth for age-length transition and WAA for biomass

selectivity1 <-list(model = list(
  "logistic",#"logistic","logistic","logistic",
  "age-specific",#"age-specific","age-specific","age-specific",
  "len-double-normal","len-double-normal",#"len-double-normal","len-double-normal",
  "len-double-normal","len-double-normal",# "len-double-normal", "len-double-normal", 
  "age-specific","decreasing-logistic","age-specific",
  "decreasing-logistic","decreasing-logistic",
  "age-specific","age-specific","age-specific","age-specific"#,"age-specific","age-specific"
),
fix_pars =  list(
  #fleets
  NULL, #comm land 
  #NULL, #comm land 
  #NULL, #comm land 
  #NULL, #comm land 
  c(3,8), #comm disc 
  #c(3,8), #comm disc 
  #c(3,8), #comm disc 
  #c(3,8), #comm disc 
  c(2:4), #rec land 
  NULL, #rec land 
  #NULL, #rec land 
  #NULL, #rec land 
  c(1:2,4), #rec disc 
  c(1:2,4), #rec disc 
  #c(2:5), #rec disc 
  #c(2:4), #rec disc 
  #c(2), #rec disc 
  #c(3), #rec disc 
  #c(3), #rec disc 
  #c(3), #rec disc 
  
  #indices <- from ASAP except for NECFAL being decreasing logistic 
  c(1,4:8),         #NECWIN
  #c(1:2),             #NECSPR
  NULL, #c(1,6:8),   #NECFAL
  c(1:7), #c(1:4),            #CTDEEP spr
  NULL, #c(1,6:8),          #CTDEEP fal
  NULL, #c(1,4:8),          #NYDEC
  #c(1:8),            #MAFAL
  #c(1:8),            #NJKG
  #c(2:3),            #URIGSO
  c(1:8),            #VIMSYOY
  c(1:2,4:8),        #NEAMAP spr
  c(1:3,8),          #NEAMAP fal
  c(1,3:4)           #RIcoop
),
initial_pars = list(
  #fleets <- reduced indices 
  
  c(2,0.3), 
  #c(2,0.3),
  #c(2,0.3),
  #c(2,0.3),
  
  c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #3 comm disc 
  #c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #4 comm disc 
  #c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #10 comm disc 
  #c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #14 comm disc 
  
  #c(22,0.3), 
  #c(2,0.3), 
  
  c(22,-2,4,4,-5,-2), 
  c(22,-2,4,4,-5,-2), 
  #c(22,-2,4,4,-5,-2), 
  #c(22,-2,4,4,-5,-2), 
  
  #c(0.5,1,0.5,0.1,0.1,0.1,0.1,0.1),  #7 rec disc 
  #c(0.5,0.5,1,0.5,0.1,0.1,0.1,0.1), #8 rec disc (full SSM) 
  #c(0.5,0.5,1,1,0.1,0.1,0.1,0.1),    #12 rec disc
  #c(0.5,0.5,1,1,0.1,0.1,0.1,0.1),    #16 rec disc 
  
  c(18,-2,4,4,-5,-2),
  c(20,-2,4,4,-5,-2), #20 is probably better for later blocks par 1 
  #c(20,-2,4,4,-5,-2),
  #c(20,-2,4,4,-5,-2),
  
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
  "none", #"none", "none", "none", 
  "none", #"none", "none","none",
  "none", "none",#"none","none",
  "none", "none",# "none","none",
  
  "none","none","none","none",
  "none","none","none","none",
  "none"
)
)

#scupgrowth3_midpoint <- VB growth for age-length transition and biomass & scupgrowth4 <- Nonparametric LAA and WAA for biomass 

selectivity1 <-list(model = list(
  "logistic",#"logistic","logistic","logistic",
  "age-specific",#"age-specific","age-specific","age-specific",
  "len-double-normal","len-double-normal",#"len-double-normal","len-double-normal",
  "len-double-normal","len-double-normal",# "len-double-normal", "len-double-normal", 
  "age-specific","decreasing-logistic","age-specific",
  "decreasing-logistic","decreasing-logistic",
  "age-specific","age-specific","age-specific","age-specific"#,"age-specific","age-specific"
),
fix_pars =  list(
  #fleets
  NULL, #comm land 
  #NULL, #comm land 
  #NULL, #comm land 
  #NULL, #comm land 
  c(3,8), #comm disc 
  #c(3,8), #comm disc 
  #c(3,8), #comm disc 
  #c(3,8), #comm disc 
  c(2:4), #rec land 
  c(2:4), #rec land 
  #NULL, #rec land 
  #NULL, #rec land 
  c(1:2,4), #rec disc 
  c(1:2,4), #rec disc 
  #c(2:5), #rec disc 
  #c(2:4), #rec disc 
  #c(2), #rec disc 
  #c(3), #rec disc 
  #c(3), #rec disc 
  #c(3), #rec disc 
  
  #indices <- from ASAP except for NECFAL being decreasing logistic 
  c(1,4:8),         #NECWIN
  #c(1:2),             #NECSPR
  NULL, #c(1,6:8),   #NECFAL
  c(1:7), #c(1:4),            #CTDEEP spr
  NULL, #c(1,6:8),          #CTDEEP fal
  NULL, #c(1,4:8),          #NYDEC
  #c(1:8),            #MAFAL
  #c(1:8),            #NJKG
  #c(2:3),            #URIGSO
  c(1:8),            #VIMSYOY
  c(1:2,4:8),        #NEAMAP spr
  c(1:3,8),          #NEAMAP fal
  c(1,3:4)           #RIcoop
),
initial_pars = list(
  #fleets <- reduced indices 
  
  c(2,0.3), 
  #c(2,0.3),
  #c(2,0.3),
  #c(2,0.3),
  
  c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #3 comm disc 
  #c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #4 comm disc 
  #c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #10 comm disc 
  #c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #14 comm disc 
  
  #c(22,0.3), 
  #c(2,0.3), 
  
  c(22,-2,4,4,-5,-2), 
  c(22,-2,4,4,-5,-2), 
  #c(22,-2,4,4,-5,-2), 
  #c(22,-2,4,4,-5,-2), 
  
  #c(0.5,1,0.5,0.1,0.1,0.1,0.1,0.1),  #7 rec disc 
  #c(0.5,0.5,1,0.5,0.1,0.1,0.1,0.1), #8 rec disc (full SSM) 
  #c(0.5,0.5,1,1,0.1,0.1,0.1,0.1),    #12 rec disc
  #c(0.5,0.5,1,1,0.1,0.1,0.1,0.1),    #16 rec disc 
  
  c(18,-2,4,4,-5,-2),
  c(20,-2,4,4,-5,-2), #20 is probably better for later blocks par 1 
  #c(20,-2,4,4,-5,-2),
  #c(20,-2,4,4,-5,-2),
  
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
  "none", #"none", "none", "none", 
  "none", #"none", "none","none",
  "none", "none",#"none","none",
  "none", "none",# "none","none",
  
  "none","none","none","none",
  "none","none","none","none",
  "none"
)
) 

# sel block pointers

#if doing one per fleet 
input_data$selblock_pointer_fleets[,1] <- 1
input_data$selblock_pointer_fleets[,2] <- 2
##input_data$selblock_pointer_fleets[,3] <- 3
##input_data$selblock_pointer_fleets[,4] <- 4

#if doing 4 blocks for fleet 1
##input_data$selblock_pointer_fleets[,1][1:13] <- 1
##input_data$selblock_pointer_fleets[,1][14:22] <- 2
##input_data$selblock_pointer_fleets[,1][23:29] <- 3
##input_data$selblock_pointer_fleets[,1][30:39] <- 4

#if doing 4 blocks for fleet 2
##input_data$selblock_pointer_fleets[,2][1:13] <- 5
##input_data$selblock_pointer_fleets[,2][14:22] <- 6
##input_data$selblock_pointer_fleets[,2][23:29] <- 7
##input_data$selblock_pointer_fleets[,2][30:39] <- 8

#if previous fleet's blocks are reduced
#input_data$selblock_pointer_fleets[,3] <- 6#9

#if doing 4 blocks for fleet 3
##input_data$selblock_pointer_fleets[,3][1:16] <- 9#10
##input_data$selblock_pointer_fleets[,3][17:22] <- 10#11
##input_data$selblock_pointer_fleets[,3][23:29] <- 11#12
##input_data$selblock_pointer_fleets[,3][30:39] <- 12#13

#if doing 2 or 3 blocks for fleet 3 
input_data$selblock_pointer_fleets[,3][1:16] <- 3#11
input_data$selblock_pointer_fleets[,3][17:39] <- 4#12

#if previous fleet's blocks are reduced
##input_data$selblock_pointer_fleets[,4] <- 7

#if doing 4 blocks for fleet 4
##input_data$selblock_pointer_fleets[,4][1:16] <- 13#8
##input_data$selblock_pointer_fleets[,4][17:22] <- 14
##input_data$selblock_pointer_fleets[,4][23:29] <- 15
##input_data$selblock_pointer_fleets[,4][30:39] <- 16

#if doing 2 or 3 blocks for fleet 4
input_data$selblock_pointer_fleets[,4][1:16] <- 5
input_data$selblock_pointer_fleets[,4][17:39] <- 6

#indices (change starting index no. depending on how many landings blocks there are)
input_data$selblock_pointer_indices[,1] <- 7#17
input_data$selblock_pointer_indices[,2] <- 8#18
input_data$selblock_pointer_indices[,3] <- 9#19
input_data$selblock_pointer_indices[,4] <- 10#20
input_data$selblock_pointer_indices[,5] <- 11#21
input_data$selblock_pointer_indices[,6] <- 12#22
input_data$selblock_pointer_indices[,7] <- 13#23
input_data$selblock_pointer_indices[,8] <- 14#24
input_data$selblock_pointer_indices[,9] <- 15#25

#more convenient location to turn PAL and PAA on/off 
input_data$use_catch_pal[,3] <- 1
input_data$use_catch_pal[,4] <- 1

input_data$use_catch_paa[,3] <- 0
input_data$use_catch_paa[,4] <- 0

#growth13_midpoint <- VB growth for age-length transition and WAA for biomass
input1 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0, 
                N1_pars = input_data$N1_ini
  ),
  selectivity = selectivity1,
  age_comp = "multinomial",
  growth = list(model = 'vB_classic', 
                init_vals = c(0.15, 47, 7), #c(0.15, 47, 7),  
  est_pars =  NULL, #age_L1 may also be something we need to separately determine
  SD_vals = c(3,7),  # SD on L1, SD on plus group; originally 3 and 7 default 
  SD_est = c(1:2),
  re = c("none", "none", "none")) 
)

#scupgrowth3_midpoint <- VB growth for age-length transition and biomass 
input1 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0, 
                N1_pars = input_data$N1_ini
  ),
  selectivity = selectivity1,
  age_comp = "multinomial",
  growth = list(model = 'vB_classic', 
                init_vals = c(0.15, 47, 7), # #from benchmark scup VB parameters are k = 0.15, Linf = 46.6cm, and L1 can be subjectively picked I think 
  est_pars =  NULL, #age_L1 may also be something we need to separately determine
  SD_vals = c(1.058357,12.631419),  # SD on L1, SD on plus group; calculate what these are? originally 3 and 7 default 
  SD_est = NULL,
  re = c("none", "none", "none")), 
  LW = list(init_vals = c(9.368381e-07, 3.136318), re = c("none", "none"), est_pars = NULL) #from FishBase/NEFSC 0.01558, 3.140, estimated 9.368381e-07, 3.136318
)

#scupgrowth4 <- Nonparametric LAA and WAA for biomass 
input1 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0, 
                N1_pars = input_data$N1_ini
  ),
  selectivity = selectivity1,
  age_comp = "multinomial",
  LAA = list(c(10.94942,16.61677,21.35465,25.31549,28.62672,31.3949,33.70908,35.64372), re = c("none"), est_pars = NULL, SD_vals = c(1,9), SD_est = c(1:2))
  )

#not sure where else to specify this
input1$par$mean_rec_pars <- input_asap$par$mean_rec_pars
input1$par$log_F1 <- input_asap$par$log_F1
input1$data$Fbar_ages <- 5

# pull starting guesses for selectivity parameters from  previously estimated values 

#my_modelsave2 <- readRDS("~/Desktop/WHAMdiscards/scup_growth1/growth11/growth11_pullpars.rds") #this model didn't converge 
#grab previous model you want 

#if pulling for runs with only 2 rec land and 2 rec disc blocks w/4 comm blocks for model w/1 comm block
input1$par$logit_selpars[3,] <- my_modelsave2$rep$logit_selpars[9,] #extract transformed selectivity parameters 
input1$par$logit_selpars[4,] <- my_modelsave2$rep$logit_selpars[10,]
input1$par$logit_selpars[5,] <- my_modelsave2$rep$logit_selpars[11,]
input1$par$logit_selpars[6,] <- my_modelsave2$rep$logit_selpars[12,]

#input1$random = NULL

#set growth pars 
##input1$par$growth_a[1,] <- log(0.15)
##input1$par$growth_a[2,] <- log(47)
##input1$par$growth_a[3,] <- log(7)

#set LW pars
##input1$par$LW_a[1,] <- 0.01558
##input1$par$LW_a[1,] <- 3.140

### run model ###

my_model1 = fit_wham(MakeADFun.silent = FALSE, input = input1, do.retro = FALSE, do.osa = FALSE) #OSA is not working properly for wham-growth; I might need to find some way to integrate newer OSA .hpp and recompile  
check_convergence(my_model1)

#plot_wham_output(my_model1, dir.main = "~/Desktop/WHAMdiscards/scup_growth1/growth13_midpoint", out.type = "pdf") #should start doing pdf to save storage space
#saveRDS(my_model1, "~/Desktop/WHAMdiscards/scup_growth1/growth13_midpoint/growth13_midpoint.rds")
#my_model1 <- readRDS("~/Desktop/WHAMdiscards/scup_growth1/growth13_midpoint/growth13_midpoint.rds")

#my_model1 <- readRDS("~/Desktop/WHAMdiscards/scup_growth1/growth13_midpoint/growth13_midpoint.rds") 4.89e-06 
#my_model1 <- readRDS("~/Desktop/WHAMdiscards/scup_growth1/scupgrowth3_midpoint/scupgrowth3_midpoint.rds") 1.65e-08 
#my_model1 <- readRDS("~/Desktop/WHAMdiscards/scup_growth1/scupgrowth4/scupgrowth4.rds") 1.13e-07 
