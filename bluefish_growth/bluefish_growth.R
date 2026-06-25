#early WHAM-growth model runs fitting to bluefish catch-at-length data 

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

input_data #manually formed dataframe from bluefish_catchatlength.R

# create WHAM input 

#with length data
selectivity1 <-list(model = list(
  #fleets
  "len-logistic","len-logistic","len-logistic","len-logistic","len-logistic",
  #"len-double-normal","len-double-normal","len-double-normal",#"len-double-normal","len-double-normal",
  
  #index
  "age-specific","age-specific","logistic","age-specific","age-specific","age-specific","age-specific","age-specific","age-specific"
),
fix_pars =  list(
  #fleets
  NULL,
  NULL, 
  NULL, #c(2:4),
  NULL, #c(2:4), 
  NULL, #c(2:4),
  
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
  
  #c(26,-3,4,4,-5,-2),#asap3$dat$sel_ini[[1]][,1][1:7],
  #c(26,-3,4,4,-5,-2),#asap3$dat$sel_ini[[2]][,1][1:7],
  
  #c(40,-3,4,4,-5,-2),#asap3$dat$sel_ini[[3]][,1][1:7],
  #c(40,-3,4,4,-5,-2),#asap3$dat$sel_ini[[4]][,1][1:7],
  #c(40,-3,4,4,-5,-2),#asap3$dat$sel_ini[[5]][,1][1:7],
  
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

#first trying models that just fit to length data while still using WAA for growth information

#growth1_5_2 <- VB growth for age-length transition and WAA for biomass 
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
                re = c("none", "none", "none"))#, 
)

#bluefishgrowth2_10 <- VB growth for age-length transition and biomass 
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
  LW = list(init_vals = c(0.0000126, 3), re = c("none", "none"), est_pars = NULL) #averaged assessment L-W: 0.0000126, 3, model-estimated L-W: 0.0002401833 1.4885431833
)

#bluefishgrowth2_11 (fixing all LAA) & 12 (fixing some LAA) <- nonparametric LAA for age-length transition and for biomass 

#bluefishgrowth2_11 
input2 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0,
                N1_pars = input_data$N1_ini),
  selectivity = selectivity1,
  age_comp = "multinomial",
  LAA = list(c(12.02514, 28.61831, 41.48949, 51.47356, 59.21813, 65.22552, 69.88541), re = c("none"), est_pars = NULL, SD_vals = c(1,9), SD_est = c(1:2))
)

#bluefishgrowth2_12 
input2 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0,
                N1_pars = input_data$N1_ini),
  selectivity = selectivity1,
  age_comp = "multinomial",
  LAA = list(c(12.02514, 28.61831, 41.48949, 51.47356, 59.21813, 65.22552, 69.88541), re = c("none"), est_pars = c(1,3,5,7), SD_vals = c(1,9), SD_est = c(1:2))
)

#bluefishgrowth2_13 (fixing all LAA) & 14 (fixing some LAA) <- nonparametric LAA for age-length transition and for biomass

#bluefishgrowth2_13 
input2 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0,
                N1_pars = input_data$N1_ini),
  selectivity = selectivity1,
  age_comp = "multinomial",
  LAA = list(c(12.02514, 28.61831, 41.48949, 51.47356, 59.21813, 65.22552, 69.88541), re = c("none"), est_pars = NULL, SD_vals = c(1,9), SD_est = c(1:2)),
  LW = list(init_vals = c(0.0000126, 3), re = c("none", "none"), est_pars = NULL) #averaged assessment L-W: 0.0000126, 3, model-estimated L-W: 0.0006110429 1.3463260491
)

#bluefishgrowth2_14
input2 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0,
                N1_pars = input_data$N1_ini),
  selectivity = selectivity1,
  age_comp = "multinomial",
  LAA = list(c(12.02514, 28.61831, 41.48949, 51.47356, 59.21813, 65.22552, 69.88541), re = c("none"), est_pars = c(1,3,5,7), SD_vals = c(1,9), SD_est = c(1:2)),
  LW = list(init_vals = c(0.0000126, 3), re = c("none", "none"), est_pars = NULL) #averaged assessment L-W: 0.0000126, 3, model-estimated L-W: 0.003653809 0.855521643
)

#not sure where else to specify this
input2$par$mean_rec_pars <- input_asap$par$mean_rec_pars
input2$par$log_F1 <- input_asap$par$log_F1
input2$data$Fbar_ages <- c(2,3)
input2$par$M_a <- input_asap$par$M_a #I guess do this for now until we figure out how to properly enter M into this version of WHAM without it defaulting to 0.2
#input1$random <- NULL

# pull starting guesses for selectivity parameters from previously estimated values for bluefishgrowth2_10 and bluefishgrowth2_13
#my_modelsave2 <- readRDS("~/Desktop/WHAMdiscards/bluefish_growth1/growth1/growth1_4/growth1_4_pullpars.rds")
#my_modelsave2 <- readRDS("~/Desktop/WHAMdiscards/bluefish_growth1/growth1/growth1_5/growth1_5_2/growth1_5_2.rds")

#comm
input2$par$logit_selpars[1,] <- my_modelsave2$rep$logit_selpars[1,] 
input2$par$logit_selpars[2,] <- my_modelsave2$rep$logit_selpars[2,]

#rec
##input2$par$logit_selpars[3,] <- my_modelsave2$rep$logit_selpars[3,] #extract transformed selectivity parameters 
##input2$par$logit_selpars[4,] <- my_modelsave2$rep$logit_selpars[4,]
##input2$par$logit_selpars[5,] <- my_modelsave2$rep$logit_selpars[5,]

### run model ###
fit_asap <- fit_wham(input2, do.retro = TRUE, do.osa = FALSE, do.sdrep = TRUE)
fit_asap$opt$convergence
check_convergence(fit_asap)

#plot_wham_output(fit_asap, dir.main = "~/Desktop/WHAMdiscards/bluefish_growth1/bluefish_growthmodels/bluefishgrowth2_12", out.type = "pdf")
#saveRDS(fit_asap, "~/Desktop/WHAMdiscards/bluefish_growth1/bluefish_growthmodels/bluefishgrowth2_12/bluefishgrowth2_12.rds")

#fit_asap <- readRDS("~/Desktop/WHAMdiscards/bluefish_growth1/growth1/growth1_5/growth1_5_2/growth1_5_2.rds") 6.51e-12
#fit_asap <- readRDS("~/Desktop/WHAMdiscards/bluefish_growth1/bluefish_growthmodels/bluefishgrowth2_10/bluefishgrowth2_10.rds") 1.23e-10, 8.41e-12  
#fit_asap <- readRDS("~/Desktop/WHAMdiscards/bluefish_growth1/bluefish_growthmodels/bluefishgrowth2_11/bluefishgrowth2_11.rds") 4.02e-07 
#fit_asap <- readRDS("~/Desktop/WHAMdiscards/bluefish_growth1/bluefish_growthmodels/bluefishgrowth2_12/bluefishgrowth2_12.rds") 9.06e-11 
#fit_asap <- readRDS("~/Desktop/WHAMdiscards/bluefish_growth1/bluefish_growthmodels/bluefishgrowth2_13/bluefishgrowth2_13.rds") 1.07e-05, 9.14e-08
#fit_asap <- readRDS("~/Desktop/WHAMdiscards/bluefish_growth1/bluefish_growthmodels/bluefishgrowth2_14/bluefishgrowth2_14.rds") 3.71e-12 


