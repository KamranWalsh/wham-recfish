
# WHAM-growth model runs fitting to bluefish catch-at-length data with only recreational catch as length-based
# v1 has both commercial fleet blocks asymptotic, v2 has second commercial fleet block age-specific with ASAP configurations

### notes 
# logisitc selectivity for comm fleets works better than ASAP age-structured configs 
# models with L-W biomass converge but have high mgcs 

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

#### combined recreational landings and discards models ####

input_data <- readRDS("~/Desktop/WHAMdiscards/wham-recfish/EarlierRuns/bluefish_growth/bluefish_growth_inputdata_combined.rds") #manually formed dataframe from bluefish_catchatlength.R or bluefish_catchatlength_combined.R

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
  "logistic",
  "age-specific",
  "len-logistic","len-logistic","len-logistic",
  
  #index
  "age-specific","age-specific","logistic","age-specific","age-specific","age-specific","age-specific","age-specific","age-specific"
),
fix_pars =  list(
  #fleets
  NULL,
  c(3,7), #all comm blocks asymptotic in V1
  NULL, 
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
  c(2,0.3),  #asap3$dat$sel_ini[[1]][,1][1:7],
  asap3$dat$sel_ini[[2]][,1][1:7],
  
  c(40,0.3),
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
  "none","none","none","none","none",
  "none","none","none","none","none","none","none","none","none"
)
)

#more convenient location to turn PAL and PAA on/off 

input_data$use_catch_pal[,1] <- 0
input_data$use_catch_pal[,2] <- 1

input_data$use_catch_paa[,1] <- 1
input_data$use_catch_paa[,2] <- 0

# bluefish_combined_VBgrowth1 <- VB growth for age-length transition and WAA for biomass 
input2 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0,
                N1_pars = input_data$N1_ini),
  selectivity = selectivity1,
  age_comp = "multinomial",
  growth = list(model = 'vB_classic', 
                init_vals =c(0.254, 86, 7), 
                est_pars = c(1,3), 
                SD_vals = c(1,9), 
                SD_est = 1:2,
                re = c("none", "none", "none")) 
)

# bluefish_combined_VBgrowth1 <- VB growth for age-length transition and WAA for biomass <- RE on k, Linf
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
                re = c("none", "none", "iid_y")) 
)

# bluefish_combined_VBgrowth2 <- VB growth for age-length transition and L-W for biomass 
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
  LW = list(init_vals = c(2.716083e-05, 2.088666), re = c("none", "none"), est_pars = NULL) #averaged assessment L-W: 0.0000126, 3, model-estimated L-W: 0.0002402598, 1.4884520810
)

# bluefish_combined_VBgrowth2 <- VB growth for age-length transition and L-W for biomass; RE on k 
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
                re = c("none", "iid_y", "none")), 
  LW = list(init_vals = c(2.716083e-05, 2.088666), re = c("none", "none"), est_pars = NULL) #averaged assessment L-W: 0.0000126, 3, model-estimated L-W: 0.0002402598, 1.4884520810
)

# bluefish_combined_Richardsgrowth1 <- Richards growth for age-length transition and WAA for biomass 
input2 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0,
                N1_pars = input_data$N1_ini),
  selectivity = selectivity1,
  age_comp = "multinomial",
  growth = list(model = 'Richards', 
                init_vals =c(0.254, 86, 7, 1), 
                est_pars = c(1:4),
                SD_vals = c(1,9), 
                SD_est = 1:2,
                re = c("none", "none", "none", "none")) 
)

# bluefish_combined_Richardsgrowth2 <- Richards growth for age-length transition biomass 
input2 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0,
                N1_pars = input_data$N1_ini),
  selectivity = selectivity1,
  age_comp = "multinomial",
  growth = list(model = 'Richards', 
                init_vals =c(0.254, 86, 7, 1), 
                est_pars = c(1:4), 
                SD_vals = c(1,9), 
                SD_est = 1:2,
                re = c("none", "none", "none", "none")), 
  LW = list(init_vals = c(2.716083e-05, 2.088666), re = c("none", "none"), est_pars = NULL) #averaged assessment L-W: 0.0000126, 3, model-estimated L-W: 0.0002402598, 1.4884520810
)

# bluefish_combined_LAA1 <- nonparametric LAA for age-length transition and WAA for biomass, fixing all LAA params
input2 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0,
                N1_pars = input_data$N1_ini),
  selectivity = selectivity1,
  age_comp = "multinomial",
  LAA = list(c(LAA_vals = 12.02514, 28.61831, 41.48949, 51.47356, 59.21813, 65.22552, 69.88541), re = c("none"), est_pars = NULL, SD_vals = c(1,9), SD_est = c(1:2))
)

# bluefish_combined_LAA1_2 <- nonparametric LAA for age-length transition and WAA for biomass, estimating some LAA params
input2 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0,
                N1_pars = input_data$N1_ini),
  selectivity = selectivity1,
  age_comp = "multinomial",
  LAA = list(c(LAA_vals = 12.02514, 28.61831, 41.48949, 51.47356, 59.21813, 65.22552, 69.88541), re = c("none"), est_pars = c(1,2,5,6), SD_vals = c(1,9), SD_est = c(1:2))
)

# bluefish_combined_LAA2 <- nonparametric LAA for age-length transition and L-W for biomass, fixing all LAA params
input2 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0,
                N1_pars = input_data$N1_ini),
  selectivity = selectivity1,
  age_comp = "multinomial",
  LAA = list(c(LAA_vals = 12.02514, 28.61831, 41.48949, 51.47356, 59.21813, 65.22552, 69.88541), re = c("none"), est_pars = NULL, SD_vals = c(1,9), SD_est = c(1:2)),
  LW = list(init_vals = c(2.716083e-05, 2.088666), re = c("none", "none"), est_pars = NULL) 
)

# bluefish_combined_LAA2_2 <- nonparametric LAA for age-length transition and L-W for biomass, estimating some LAA params
input2 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0,
                N1_pars = input_data$N1_ini),
  selectivity = selectivity1,
  age_comp = "multinomial",
  LAA = list(c(LAA_vals = 12.02514, 28.61831, 41.48949, 51.47356, 59.21813, 65.22552, 69.88541), re = c("none"), est_pars = c(1,2,5,6), SD_vals = c(1,9), SD_est = c(1:2)),
  LW = list(init_vals = c(2.716083e-05, 2.088666), re = c("none", "none"), est_pars = NULL) 
)

#not sure where else to specify this
input2$par$mean_rec_pars <- input_asap$par$mean_rec_pars
input2$par$log_F1 <- input_asap$par$log_F1
input2$data$Fbar_ages <- c(2,3)
input2$par$M_a <- input_asap$par$M_a

### pull better starting selectivity values ### 

# v1 
#bluefish_combined_Richards1_reclength
#bluefish_combined_Richards2_reclength

# v2
#bluefish_combined_Richards1_reclength2
#bluefish_combined_LAA1_reclength2
#bluefish_combined_LAA1_2_reclength2
#bluefish_combined_LAA2_reclength2
#bluefish_combined_LAA2_2_reclength2

#my_modelsave2 <- readRDS("~/Desktop/WHAMdiscards/bluefish_growth2_reclength/bluefish_combined_VBgrowth1_reclength/bluefish_combined_VBgrowth1_reclength.rds")
#my_modelsave2 <- readRDS("~/Desktop/WHAMdiscards/bluefish_growth2_reclength_2/bluefish_combined_VBgrowth1_reclength_2/bluefish_combined_VBgrowth1_reclength_2.rds")

#extract transformed selectivity parameters 

#comm
input2$par$logit_selpars[1,] <- my_modelsave2$rep$logit_selpars[1,] 
input2$par$logit_selpars[2,] <- my_modelsave2$rep$logit_selpars[2,]

#rec
input2$par$logit_selpars[3,] <- my_modelsave2$rep$logit_selpars[3,] 
input2$par$logit_selpars[4,] <- my_modelsave2$rep$logit_selpars[4,]
input2$par$logit_selpars[5,] <- my_modelsave2$rep$logit_selpars[5,]

### run model ###
fit_asap <- fit_wham(input2, do.retro = FALSE, do.osa = FALSE, do.sdrep = TRUE)
fit_asap$opt$convergence
check_convergence(fit_asap)

#plot_wham_output(fit_asap, dir.main = "~/Desktop/WHAMdiscards/bluefish_growth2_reclength_2/bluefish_combined_LAA2_2_reclength_2", out.type = "pdf")
#saveRDS(fit_asap, "~/Desktop/WHAMdiscards/bluefish_growth2_reclength_2/bluefish_combined_LAA2_2_reclength_2/bluefish_combined_LAA2_2_reclength_2.rds")
#fit_asap <- readRDS("~/Desktop/WHAMdiscards/bluefish_growth2_reclength_2/bluefish_combined_LAA2_2_reclength_2/bluefish_combined_LAA2_2_reclength_2.rds")

# high mgc v1
# vb growth 1, vb growth 2, richards growth 2, LAA 2_2

# high mgc v2
# LAA1_2 (not as bad)

peels <- retro(fit_asap)
fit_asap$peels <- peels

#### split recreational landings and discards models ####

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
  "logistic",
  "age-specific",
  "len-logistic","len-logistic","len-logistic",
  "len-logistic","len-logistic",
  
  #index
  "age-specific","age-specific","logistic","age-specific","age-specific","age-specific","age-specific","age-specific","age-specific"
),
fix_pars =  list(
  #fleets
  NULL, #c(1:2), #for VBgrowth2, LAA2_2
  c(3,7),
  NULL, 
  NULL, 
  NULL, 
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
  c(2,0.3),
  asap3$dat$sel_ini[[2]][,1][1:7],
  
  c(40,0.3),
  c(40,0.3),
  c(40,0.3),
  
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
input_data$use_catch_pal[,2] <- 1
input_data$use_catch_pal[,3] <- 1

input_data$use_catch_paa[,1] <- 1
input_data$use_catch_paa[,2] <- 0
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
                est_pars = c(1,3),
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
  LW = list(init_vals = c(3.002718e-01, 1.442461e-06), re = c("none", "none"), est_pars = NULL) #averaged assessment L-W: 0.0000126, 3, model-estimated L-W: 8.200989e-02, 1.425864e-06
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
                est_pars = c(1:2,4), 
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
  LW = list(init_vals = c(3.002718e-01, 1.442461e-06), re = c("none", "none"), est_pars = NULL) #averaged assessment L-W: 0.0000126, 3, model-estimated L-W: 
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
  LAA = list(c(LAA_vals = 12.02514, 28.61831, 41.48949, 51.47356, 59.21813, 65.22552, 69.88541), re = c("none"), est_pars = c(1,2,5,6), SD_vals = c(1,9), SD_est = c(1:2))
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
  LW = list(init_vals = c(3.002718e-01, 1.442461e-06), re = c("none", "none"), est_pars = NULL) 
)

# bluefish_split_LAA2_2 <- nonparametric LAA for age-length transition and L-W for biomass, estimating some LAA params
input2 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0,
                N1_pars = input_data$N1_ini),
  selectivity = selectivity1,
  age_comp = "multinomial",
  LAA = list(c(LAA_vals = 12.02514, 28.61831, 41.48949, 51.47356, 59.21813, 65.22552, 69.88541), re = c("none"), est_pars = c(1,2,5,6), SD_vals = c(1,9), SD_est = c(1:2)),
  LW = list(init_vals = c(3.002718e-01, 1.442461e-06), re = c("none", "none"), est_pars = NULL) 
)

#not sure where else to specify this
input2$par$mean_rec_pars <- input_asap$par$mean_rec_pars
input2$par$log_F1 <- c(-2.995732,-2.995732,-2.995732) #input_asap$par$log_F1 added extra fleet here 
input2$data$Fbar_ages <- c(2,3)
input2$par$M_a <- input_asap$par$M_a 

### pull better starting selectivity values ### 

#v1
#bluefish_split_LAA1_2_reclength

#v2
#bluefish_split_VBgrowth2_reclength2
#bluefish_split_LAA1_reclength
#bluefish_split_LAA1_2_reclength
#bluefish_split_LAA2_reclength

#my_modelsave2 <- readRDS("~/Desktop/WHAMdiscards/bluefish_growth2_reclength/bluefish_split_VBgrowth1_reclength/bluefish_split_VBgrowth1_reclength.rds")
#my_modelsave2 <- readRDS("~/Desktop/WHAMdiscards/bluefish_growth2_reclength_2/bluefish_split_VBgrowth1_reclength2/bluefish_split_VBgrowth1_reclength2.rds")

#extract transformed selectivity parameters 

#comm
input2$par$logit_selpars[1,] <- my_modelsave2$rep$logit_selpars[1,] 
input2$par$logit_selpars[2,] <- my_modelsave2$rep$logit_selpars[2,]

#rec
input2$par$logit_selpars[3,] <- my_modelsave2$rep$logit_selpars[3,] 
input2$par$logit_selpars[4,] <- my_modelsave2$rep$logit_selpars[4,]
input2$par$logit_selpars[5,] <- my_modelsave2$rep$logit_selpars[5,]
input2$par$logit_selpars[6,] <- my_modelsave2$rep$logit_selpars[6,]
input2$par$logit_selpars[7,] <- my_modelsave2$rep$logit_selpars[7,]

fit_asap <- fit_wham(input2, do.retro = FALSE, do.osa = FALSE, do.sdrep = TRUE)
fit_asap$opt$convergence
check_convergence(fit_asap)

#plot_wham_output(fit_asap, dir.main = "~/Desktop/WHAMdiscards/bluefish_growth2_reclength_2/bluefish_split_LAA2_2_reclength_2", out.type = "pdf")
#saveRDS(fit_asap, "~/Desktop/WHAMdiscards/bluefish_growth2_reclength_2/bluefish_split_LAA2_2_reclength_2/bluefish_split_LAA2_2_reclength_2.rds")
#fit_asap <- readRDS("~/Desktop/WHAMdiscards/bluefish_growth2_reclength_2/bluefish_split_LAA2_2_reclength_2/bluefish_split_LAA2_2_reclength_2.rds")

peels <- retro(fit_asap)
fit_asap$peels <- peels

#high mgc v1 
# VB growth 1, Richards 2, LAA1_2, LAA2_2

#high mgc v2
# Richards 1

peels <- retro(fit_asap)
fit_asap$peels <- peels

## notes
# needs comm asymptotic selectivity pars fixed for v2: split_VBgrowth2, split_LAA2_2
# the LAA ones for v2 seem to be pretty bad overall; v1 seemed better but high mgcs!
