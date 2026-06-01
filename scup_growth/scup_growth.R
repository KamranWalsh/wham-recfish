
#early WHAM-growth model runs fitting to scup catch-at-length data 

library(readxl)
library(wham)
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
selectivity1 <-list(model = list(
  "logistic","logistic","logistic","logistic",
  "age-specific","age-specific","age-specific","age-specific",
  "len-double-normal","len-double-normal","len-double-normal","len-double-normal",
  "len-double-normal", "len-double-normal", "len-double-normal", "len-double-normal", 
  "age-specific","decreasing-logistic","age-specific",
  "decreasing-logistic","decreasing-logistic",
  "age-specific","age-specific","age-specific","age-specific"#,"age-specific","age-specific"
),
fix_pars =  list(
  #fleets
  NULL, #comm land 
  NULL, #comm land 
  NULL, #comm land 
  NULL, #comm land 
  c(3,8), #comm disc 
  c(3,8), #comm disc 
  c(3,8), #comm disc 
  c(3,8), #comm disc 
  NULL, #rec land 
  NULL, #rec land 
  NULL, #rec land 
  NULL, #rec land 
  c(1:2,4), #rec disc 
  c(2:4), #rec disc 
  c(2:4), #rec disc 
  c(2:4), #rec disc 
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
  c(2,0.3),
  c(2,0.3),
  c(2,0.3),
  
  c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #3 comm disc 
  c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #4 comm disc 
  c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #10 comm disc 
  c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #14 comm disc 
  
  #c(22,0.3), 
  #c(2,0.3), 
  
  c(22,-2,4,4,-5,-2), 
  c(22,-2,4,4,-5,-2), 
  c(22,-2,4,4,-5,-2), 
  c(22,-2,4,4,-5,-2), 
  
  #c(0.5,1,0.5,0.1,0.1,0.1,0.1,0.1),  #7 rec disc 
  #c(0.5,0.5,1,0.5,0.1,0.1,0.1,0.1), #8 rec disc (full SSM) 
  #c(0.5,0.5,1,1,0.1,0.1,0.1,0.1),    #12 rec disc
  #c(0.5,0.5,1,1,0.1,0.1,0.1,0.1),    #16 rec disc 
  
  c(18,-2,4,4,-5,-2),
  c(20,-2,4,4,-5,-2), #20 is probably better for later blocks par 1 
  c(20,-2,4,4,-5,-2),
  c(20,-2,4,4,-5,-2),
  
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
  "none", "none", "none", "none", 
  "none", "none", "none","none",
  "none", "none","none","none",
  "none", "none", "none","none",
  
  "none","none","none","none",
  "none","none","none","none",
  "none"
)
)

# sel block pointers

#if doing one per fleet 
input_data$selblock_pointer_fleets[,1] <- 1
input_data$selblock_pointer_fleets[,2] <- 2
input_data$selblock_pointer_fleets[,3] <- 3
input_data$selblock_pointer_fleets[,4] <- 4

#if doing 4 blocks for fleet 1
input_data$selblock_pointer_fleets[,1][1:13] <- 1
input_data$selblock_pointer_fleets[,1][14:22] <- 2
input_data$selblock_pointer_fleets[,1][23:29] <- 3
input_data$selblock_pointer_fleets[,1][30:39] <- 4

#if doing 4 blocks for fleet 2
input_data$selblock_pointer_fleets[,2][1:13] <- 5
input_data$selblock_pointer_fleets[,2][14:22] <- 6
input_data$selblock_pointer_fleets[,2][23:29] <- 7
input_data$selblock_pointer_fleets[,2][30:39] <- 8

#if previous fleet's blocks are reduced
input_data$selblock_pointer_fleets[,3] <- 6#9

#if doing 4 blocks for fleet 3
input_data$selblock_pointer_fleets[,3][1:16] <- 9#10
input_data$selblock_pointer_fleets[,3][17:22] <- 10#11
input_data$selblock_pointer_fleets[,3][23:29] <- 11#12
input_data$selblock_pointer_fleets[,3][30:39] <- 12#13

#if doing 2 or 3 blocks for fleet 3 
input_data$selblock_pointer_fleets[,3][17:39] <- 7#11
input_data$selblock_pointer_fleets[,3][23:39] <- 8#12

#if previous fleet's blocks are reduced
input_data$selblock_pointer_fleets[,4] <- 7

#if doing 4 blocks for fleet 4
input_data$selblock_pointer_fleets[,4][1:16] <- 13#8
input_data$selblock_pointer_fleets[,4][17:22] <- 14
input_data$selblock_pointer_fleets[,4][23:29] <- 15
input_data$selblock_pointer_fleets[,4][30:39] <- 16

#if doing 2 or 3 blocks for fleet 4
input_data$selblock_pointer_fleets[,4][17:39] <- 8
input_data$selblock_pointer_fleets[,4][23:39] <- 9

#indices (change starting index no. depending on how many landings blocks there are)
input_data$selblock_pointer_indices[,1] <- 17
input_data$selblock_pointer_indices[,2] <- 18
input_data$selblock_pointer_indices[,3] <- 19
input_data$selblock_pointer_indices[,4] <- 20
input_data$selblock_pointer_indices[,5] <- 21
input_data$selblock_pointer_indices[,6] <- 22
input_data$selblock_pointer_indices[,7] <- 23
input_data$selblock_pointer_indices[,8] <- 24
input_data$selblock_pointer_indices[,9] <- 25

#more convenient location to turn PAL and PAA on/off 
input_data$use_catch_pal[,3] <- 1
input_data$use_catch_pal[,4] <- 1

input_data$use_catch_paa[,3] <- 0
input_data$use_catch_paa[,4] <- 0

#first trying models that just fit to length data while still using WAA for growth information
input1 = prepare_wham_input(basic_info = input_data,
                            selectivity = selectivity1,
                            #catchability = catchability, 
                            recruit_model = 2,
                            NAA_re = list(sigma="rec+1", cor="iid",
                                          N1_model = 0,
                                          #N1_model = 1,
                                          #N1_pars = c(100000,0)
                                          N1_pars = input_data$N1_ini
                            ), 
                            age_comp = "multinomial" 
) 

#not sure where else to specify this
input1$par$mean_rec_pars <- input_asap$par$mean_rec_pars
input1$par$log_F1 <- input_asap$par$log_F1
input1$data$Fbar_ages <- 5

# pull starting guesses for selectivity parameters from  previously estimated values 

#my_model_pullpars <- readRDS("~/Desktop/WHAMdiscards/scup_growth1/growth8.2/growth8.2.2/growth8.2.2_pullpars.rds") #this model didn't converge 
#my_modelsave <- my_model_pullpars #grab previous model you want 

#if pulling from runs without 4 comm land blocks (e.g. growth8.2.2_pullpars.rds)
input1$par$logit_selpars[9,] <- my_modelsave$rep$logit_selpars[6,] #extract transformed selectivity parameters 
input1$par$logit_selpars[10,] <- my_modelsave$rep$logit_selpars[7,]
input1$par$logit_selpars[11,] <- my_modelsave$rep$logit_selpars[8,]
input1$par$logit_selpars[12,] <- my_modelsave$rep$logit_selpars[9,]
input1$par$logit_selpars[13,] <- my_modelsave$rep$logit_selpars[10,]
input1$par$logit_selpars[14,] <- my_modelsave$rep$logit_selpars[11,]
input1$par$logit_selpars[15,] <- my_modelsave$rep$logit_selpars[12,]
input1$par$logit_selpars[16,] <- my_modelsave$rep$logit_selpars[13,]

#fix any length-based selectivity blocks/parameters if needed
input1$data$selpars_est[9,] <- 0
input1$data$selpars_est[10,] <- 0
input1$data$selpars_est[11,] <- 0
input1$data$selpars_est[12,] <- 0
input1$data$selpars_est[13,] <- 0
input1$data$selpars_est[14,] <- 0
input1$data$selpars_est[15,] <- 0
input1$data$selpars_est[16,] <- 0

#input1$random = NULL

### run model ###

my_model1 = wham::fit_wham(MakeADFun.silent = FALSE, input = input1, do.retro = FALSE, do.osa = FALSE) #OSA is not working properly for wham-growth; I might need to find some way to integrate newer OSA .hpp and recompile  
check_convergence(my_model1)

#plot_wham_output(my_model1, dir.main = "~/Desktop/WHAMdiscards/scup_growth1/growth9.6/growth9.6_moreindices4", out.type = "pdf") #should start doing pdf to save storage space

#saveRDS(my_model1, "~/Desktop/WHAMdiscards/scup_growth1/growth9.6/growth9.6_moreindices4/growth9.6_moreindices4.rds")
#my_model1 <- readRDS("~/Desktop/WHAMdiscards/scup_growth1/growth9.6/growth9.6_moreindices4/growth9.6_moreindices4.rds")

### run wiki for more recent runs 

#### growth9.6_moreindices4
# best wham-growth model I have so far
# fitting to rec landings + discards as PAL, commercial landings + discards as PAA
# selectivity of all rec fleets is length-based double normal, all parameters for recreational landings freely estimated and half of recreational discards parameters freely estimated
# starting/fixed parameter values taken from previous run 
# aside from length data and length-based selectivity, configuration is otherwise identical to attempt8.8.3_improverecdisc12.2

