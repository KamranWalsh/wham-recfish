
# WHAM-growth model runs fitting to bluefish catch-at-length data 

## runs 
# bluefish_combined_VBgrowth1 (same as old name growth1_5_2) <- VB growth for age-length transition and WAA for biomass <- 5.46e-12 
# bluefish_combined_VBgrowth2 (different starting selec params as old name bluefishgrowth2_10) <- VB growth for age-length transition and biomass <- 1.06e-11 

# bluefish_combined_Richardsgrowth1 <- Richards growth for age-length transition and WAA for biomass <- 3.63e-03 
# bluefish_combined_Richardsgrowth2 <- Richards growth for age-length transition and biomass <- 1.96e-11 

# bluefish_combined_LAA1 (equivalent to old name bluefishgrowth2_11) <- nonparametric LAA for age-length transition and WAA for biomass, all LAA pars fixed <- 2.58e-07 
# bluefish_combined_LAA1_2 (bluefishgrowth2_12 with some minor changes) <- nonparametric LAA for age-length transition and WAA for biomass, some LAA pars estimated <- 2.69e-10 
# bluefish_combined_LAA2 (equivalent to old name bluefishgrowth2_13) <- nonparametric LAA for age-length transition and biomass, all LAA pars fixed <- 9.68e-08 
# bluefish_combined_LAA2_2 (bluefishgrowth2_12 with some minor changes) <- nonparametric LAA for age-length transition and biomass, some LAA pars estimated <- 2.39e-12 

# bluefish_split_VBgrowth1 <- VB growth for age-length transition and WAA for biomass <- 1.40e-11 
# bluefish_split_VBgrowth2 <- VB growth for age-length transition and biomass <- 2.50E-10

# bluefish_split_Richardsgrowth1 <- Richards growth for age-length transition and WAA for biomass <- 1.52e-11 
# bluefish_split_Richardsgrowth2 <- Richards growth for age-length transition and biomass <- 3.76e-10 

# bluefish_split_LAA1 <- nonparametric LAA for age-length transition and WAA for biomass, all LAA pars fixed <- 1.46E-06
# bluefish_split_LAA1_2 <- nonparametric LAA for age-length transition and WAA for biomass, some LAA pars estimated <- 1.46E-11
# bluefish_split_LAA2 <-  nonparametric LAA for age-length transition and biomass, all LAA pars fixed <- 2.41E-05
# bluefish_split_LAA2_2 <- nonparametric LAA for age-length transition and biomass, some LAA pars estimated <- 3.84e-10 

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

input_data <- readRDS("~/Desktop/WHAMdiscards/wham-recfish/bluefish_growth/bluefish_growth_inputdata_combined.rds") #manually formed dataframe from bluefish_catchatlength.R or bluefish_catchatlength_combined.R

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
  "len-logistic","len-logistic","len-logistic","len-logistic","len-logistic",

  #index
  "age-specific","age-specific","logistic","age-specific","age-specific","age-specific","age-specific","age-specific","age-specific"
),
fix_pars =  list(
  #fleets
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
  c(26,0.3),
  c(26,0.3),
  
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

input_data$use_catch_pal[,1] <- 1
input_data$use_catch_pal[,2] <- 1

input_data$use_catch_paa[,1] <- 0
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
                est_pars = c(1:3), 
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
  LW = list(init_vals = c(0.0002402598, 1.4884520810), re = c("none", "none"), est_pars = NULL) #averaged assessment L-W: 0.0000126, 3, model-estimated L-W: 0.0002402598, 1.4884520810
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
  LW = list(init_vals = c(0.0002402598, 1.4884520810), re = c("none", "none"), est_pars = NULL) #averaged assessment L-W: 0.0000126, 3, model-estimated L-W: 0.0002402598, 1.4884520810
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
  LW = list(init_vals = c(0.0002402598, 1.4884520810), re = c("none", "none"), est_pars = NULL) #averaged assessment L-W: 0.0000126, 3, model-estimated L-W: 0.0002402598, 1.4884520810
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
  LAA = list(c(LAA_vals = 12.02514, 28.61831, 41.48949, 51.47356, 59.21813, 65.22552, 69.88541), re = c("none"), est_pars = c(1,3,5,7), SD_vals = c(1,9), SD_est = c(1:2))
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
  LW = list(init_vals = c(0.0002402598, 1.4884520810), re = c("none", "none"), est_pars = NULL) 
)

# bluefish_combined_LAA2_2 <- nonparametric LAA for age-length transition and L-W for biomass, estimating some LAA params
input2 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0,
                N1_pars = input_data$N1_ini),
  selectivity = selectivity1,
  age_comp = "multinomial",
  LAA = list(c(LAA_vals = 12.02514, 28.61831, 41.48949, 51.47356, 59.21813, 65.22552, 69.88541), re = c("none"), est_pars = c(1,3,5,7), SD_vals = c(1,9), SD_est = c(1:2)),
  LW = list(init_vals = c(0.0002402598, 1.4884520810), re = c("none", "none"), est_pars = NULL) 
)

#not sure where else to specify this
input2$par$mean_rec_pars <- input_asap$par$mean_rec_pars
input2$par$log_F1 <- input_asap$par$log_F1
input2$data$Fbar_ages <- c(2,3)
input2$par$M_a <- input_asap$par$M_a

### pull better starting selectivity values ### 
# bluefish_combined_VBgrowth2
# bluefish_combined_LAA2
# bluefish_combined_Richardsgrowth1

#my_modelsave2 <- readRDS("~/Desktop/WHAMdiscards/bluefish_growth2/bluefish_combined_VBgrowth1/bluefish_combined_VBgrowth1.rds")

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

exp(fit_asap$parList$growth_a)

#plot_wham_output(fit_asap, dir.main = "~/Desktop/WHAMdiscards/bluefish_growth2/bluefish_combined_VBgrowth2_reLinf", out.type = "pdf")
#saveRDS(fit_asap, "~/Desktop/WHAMdiscards/bluefish_growth2/bluefish_combined_VBgrowth2_reLinf/bluefish_combined_VBgrowth2_reLinf.rds")
#fit_asap <- readRDS("~/Desktop/WHAMdiscards/bluefish_growth2/bluefish_combined_VBgrowth2_reLinf/bluefish_combined_VBgrowth2_reLinf.rds")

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
  "len-logistic","len-logistic",
  "len-logistic","len-logistic","len-logistic",
  "len-logistic","len-logistic",

  #index
  "age-specific","age-specific","logistic","age-specific","age-specific","age-specific","age-specific","age-specific","age-specific"
),
fix_pars =  list(
  #fleets
  NULL,
  NULL, 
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
  c(26,0.3),
  c(26,0.3),
  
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

input_data$use_catch_pal[,1] <- 1
input_data$use_catch_pal[,2] <- 1
input_data$use_catch_pal[,3] <- 1

input_data$use_catch_paa[,1] <- 0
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
# bluefish_split_Richards1
# bluefish_split_Richards2
# bluefish_split_LAA1
# bluefish_split_LAA1_2
# bluefish_split_LAA2
# bluefish_split_LAA2_2

#my_modelsave2 <- readRDS("~/Desktop/WHAMdiscards/bluefish_growth2/bluefish_split_VBgrowth1/bluefish_split_VBgrowth1.rds")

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

exp(fit_asap$parList$growth_a) 
exp(fit_asap$parList$LW_a) 
fit_asap$input$par$logit_selpars 

#plot_wham_output(fit_asap, dir.main = "~/Desktop/WHAMdiscards/bluefish_growth2/bluefish_split_LAA2_2", out.type = "pdf")
#saveRDS(fit_asap, "~/Desktop/WHAMdiscards/bluefish_growth2/bluefish_split_LAA2_2/bluefish_split_LAA2_2.rds")
#fit_asap <- readRDS("~/Desktop/WHAMdiscards/bluefish_growth2/bluefish_split_LAA2_2/bluefish_split_LAA2_2.rds")

peels <- retro(fit_asap)
fit_asap$peels <- peels
