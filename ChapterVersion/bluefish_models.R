
# code for bluefish WHAM-growth models 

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

####### age structured #######

##### combined fleets #####

### runs inventory 

#bluefish_combined_agestructured <- 8.85e-10 
#bluefish_split_agestructured <- 5.47e-10 

asap3 <- read_asap3_dat("~/Desktop/WHAMdiscards/bluefishdata/BLF25.dat")

selectivity1 <-list(model = list(
  #fleet
  "age-specific","age-specific","age-specific","age-specific","age-specific",
  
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
  
  #indices 
  c(1),
  c(1:2),
  c(2),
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

input_asap <- prepare_wham_input(asap3,
                                 NAA_re = list(sigma="rec+1", cor="iid"),
                                 selectivity = selectivity1,
                                 age_comp = "multinomial"
) 

fit_asap <- fit_wham(input_asap, do.retro = FALSE, do.osa = FALSE, do.sdrep = TRUE)
fit_asap$opt$convergence
check_convergence(fit_asap)

#plot_wham_output(fit_asap, dir.main = "~/Desktop/WHAMdiscards/ChapterVersion/bluefish/runs/bluefish_combined_agestructured", out.type = "pdf")
#saveRDS(fit_asap, "~/Desktop/WHAMdiscards/ChapterVersion/bluefish/runs/bluefish_combined_agestructured/bluefish_combined_agestructured.rds")
#fit_asap <- readRDS("~/Desktop/WHAMdiscards/ChapterVersion/bluefish/runs/bluefish_combined_agestructured/bluefish_combined_agestructured.rds")

peels <- retro(fit_asap)
fit_asap$peels <- peels

##### split fleets #####

input_asap <- prepare_wham_input(asap3)

input_data <- readRDS("~/Desktop/WHAMdiscards/ChapterVersion/bluefish/bluefish_growth_inputdata_split_updated.rds") 

selectivity1 <-list(model = list(
  #fleet
  "age-specific","age-specific","age-specific","age-specific","age-specific","age-specific","age-specific",
  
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
  
  c(3:5,7),
  c(3,7),
  
  
  #indices 
  c(1),
  c(1:2),
  c(2),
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
  asap3$dat$sel_ini[[3]][,1][1:7],
  asap3$dat$sel_ini[[4]][,1][1:7],
  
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
input_data$use_catch_pal[,3] <- 0

input_data$use_catch_paa[,1] <- 1
input_data$use_catch_paa[,2] <- 1
input_data$use_catch_paa[,3] <- 1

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

input2 <- prepare_wham_input(basic_info = input_data,
                             NAA_re = list(sigma="rec+1", cor="iid"),
                             selectivity = selectivity1,
                             age_comp = "multinomial"
) 

#not sure where else to specify this
input2$par$mean_rec_pars <- input_asap$par$mean_rec_pars
input2$par$log_F1 <- c(-2.995732,-2.995732,-2.995732) #input_asap$par$log_F1 added extra fleet here 
input2$data$Fbar_ages <- c(2,3)
input2$par$M_a <- input_asap$par$M_a 

fit_asap <- fit_wham(input2, do.retro = FALSE, do.osa = FALSE, do.sdrep = TRUE)
fit_asap$opt$convergence
check_convergence(fit_asap)

#plot_wham_output(fit_asap, dir.main = "~/Desktop/WHAMdiscards/ChapterVersion/bluefish/runs/bluefish_split_agestructured", out.type = "pdf")
#saveRDS(fit_asap, "~/Desktop/WHAMdiscards/ChapterVersion/bluefish/runs/bluefish_split_agestructured/bluefish_split_agestructured.rds")
#fit_asap <- readRDS("~/Desktop/WHAMdiscards/ChapterVersion/bluefish/runs/bluefish_split_agestructured/bluefish_split_agestructured.rds")

peels <- retro(fit_asap)
fit_asap$peels <- peels

####### length structured #######

##### combined fleets #####

### runs inventory 

# bluefish_combined_VBgrowth1 <- VB growth for age-length transition and WAA for biomass <- 1.24e-09 
# bluefish_combined_VBgrowth2 <- VB growth for age-length transition and biomass <- 1.14e-08 

# bluefish_combined_Richardsgrowth1 <- Richards growth for age-length transition and WAA for biomass <- 3.01e-08 
# bluefish_combined_Richardsgrowth2 <- Richards growth for age-length transition and biomass <- 1.04e-09 

# bluefish_combined_LAA1 <- nonparametric LAA for age-length transition and WAA for biomass, all LAA pars fixed <- 4.17e-07 
# bluefish_combined_LAA1_2 <- nonparametric LAA for age-length transition and WAA for biomass, some LAA pars estimated <- 8.54e-12 
# bluefish_combined_LAA2 <- nonparametric LAA for age-length transition and biomass, all LAA pars fixed <-  2.32e-07 
# bluefish_combined_LAA2_2 <- nonparametric LAA for age-length transition and biomass, some LAA pars estimated <- 5.08e-10 

# bluefish_split_VBgrowth1 <- VB growth for age-length transition and WAA for biomass <- 2.51e-11 
# bluefish_split_VBgrowth2 <- VB growth for age-length transition and biomass <- 8.67e-12 

# bluefish_split_Richardsgrowth1 <- Richards growth for age-length transition and WAA for biomass <- 1.51e-11 
# bluefish_split_Richardsgrowth2 <- Richards growth for age-length transition and biomass <- 5.44e-11 

# bluefish_split_LAA1 <- nonparametric LAA for age-length transition and WAA for biomass, all LAA pars fixed <- 1.68e-07 
# bluefish_split_LAA1_2 <- nonparametric LAA for age-length transition and WAA for biomass, some LAA pars estimated <- 5.38e-11 
# bluefish_split_LAA2 <- nonparametric LAA for age-length transition and biomass, all LAA pars fixed <- 1.71e-07 
# bluefish_split_LAA2_2 <- nonparametric LAA for age-length transition and biomass, some LAA pars estimated <- 4.05e-06 

input_data <- readRDS("~/Desktop/WHAMdiscards/ChapterVersion/bluefish/bluefish_growth_inputdata_combined_updated.rds")

asap3 <- read_asap3_dat("~/Desktop/WHAMdiscards/bluefishdata/BLF25.dat")

input_asap <- prepare_wham_input(asap3)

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
  NULL, #c(1:2), #for LAA2_2 
  c(3,7),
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
  LW = list(init_vals = c(2.440038e-05, 2.084530e+00), re = c("none", "none"), est_pars = NULL) #LW parameters from a previous run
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
  LW = list(init_vals = c(2.440038e-05, 2.084530e+00), re = c("none", "none"), est_pars = NULL)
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
  LAA = list(c(LAA_vals = 12.02514, 28.61831, 41.48949, 51.47356, 59.21813, 65.22552, 69.88541), re = c("none"), est_pars = c(2,3,5,6), SD_vals = c(1,9), SD_est = c(1:2))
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
  LW = list(init_vals = c(2.440038e-05, 2.084530e+00), re = c("none", "none"), est_pars = NULL) 
)

# bluefish_combined_LAA2_2 <- nonparametric LAA for age-length transition and L-W for biomass, estimating some LAA params
input2 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0,
                N1_pars = input_data$N1_ini),
  selectivity = selectivity1,
  age_comp = "multinomial",
  LAA = list(c(LAA_vals = 12.02514, 28.61831, 41.48949, 51.47356, 59.21813, 65.22552, 69.88541), re = c("none"), est_pars = c(2,3,5,6), SD_vals = c(1,9), SD_est = c(1:2)),
  LW = list(init_vals = c(2.440038e-05, 2.084530e+00), re = c("none", "none"), est_pars = NULL) 
)

#not sure where else to specify this
input2$par$mean_rec_pars <- input_asap$par$mean_rec_pars
input2$par$log_F1 <- input_asap$par$log_F1
input2$data$Fbar_ages <- c(2,3)
input2$par$M_a <- input_asap$par$M_a

### pull better starting selectivity values ###
my_modelsave2 <- readRDS("~/Desktop/WHAMdiscards/ChapterVersion/bluefish/runs/bluefish_combined_VBgrowth1/bluefish_combined_VBgrowth1.rds")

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

#plot_wham_output(fit_asap, dir.main = "~/Desktop/WHAMdiscards/ChapterVersion/bluefish/runs/bluefish_combined_LAA2_2", out.type = "pdf")
#saveRDS(fit_asap, "~/Desktop/WHAMdiscards/ChapterVersion/bluefish/runs/bluefish_combined_LAA2_2/bluefish_combined_LAA2_2.rds")
#fit_asap <- readRDS("~/Desktop/WHAMdiscards/ChapterVersion/bluefish/runs/bluefish_combined_LAA2_2/bluefish_combined_LAA2_2.rds")

peels <- retro(fit_asap)
fit_asap$peels <- peels

##### split fleets #####

input_data <- readRDS("~/Desktop/WHAMdiscards/ChapterVersion/bluefish/bluefish_growth_inputdata_split_updated.rds")

asap3 <- read_asap3_dat("~/Desktop/WHAMdiscards/bluefishdata/BLF25.dat")

input_asap <- prepare_wham_input(asap3)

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
  NULL, #c(1:2), #for Richards1, LAA2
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
#input_data$selblock_pointer_fleets[,2][16:40] <- 4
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
  LW = list(init_vals = c(2.440038e-05, 2.084530e+00), re = c("none", "none"), est_pars = NULL) 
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
  LW = list(init_vals = c(2.440038e-05, 2.084530e+00), re = c("none", "none"), est_pars = NULL)
) 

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
  LAA = list(c(LAA_vals = 12.02514, 28.61831, 41.48949, 51.47356, 59.21813, 65.22552, 69.88541), re = c("none"), est_pars = c(2,3,5,6), SD_vals = c(1,9), SD_est = c(1:2))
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
  LW = list(init_vals = c(2.440038e-05, 2.084530e+00), re = c("none", "none"), est_pars = NULL) 
)

# bluefish_split_LAA2_2 <- nonparametric LAA for age-length transition and L-W for biomass, estimating some LAA params
input2 = prepare_wham_input( 
  basic_info = input_data,
  NAA_re = list(sigma="rec+1", cor="iid",
                N1_model = 0,
                N1_pars = input_data$N1_ini),
  selectivity = selectivity1,
  age_comp = "multinomial",
  LAA = list(c(LAA_vals = 12.02514, 28.61831, 41.48949, 51.47356, 59.21813, 65.22552, 69.88541), re = c("none"), est_pars = c(2,3,5,6), SD_vals = c(1,9), SD_est = c(1:2)),
  LW = list(init_vals = c(2.440038e-05, 2.084530e+00), re = c("none", "none"), est_pars = NULL) 
)

#not sure where else to specify this
input2$par$mean_rec_pars <- input_asap$par$mean_rec_pars
input2$par$log_F1 <- c(-2.995732,-2.995732,-2.995732) #input_asap$par$log_F1 added extra fleet here 
input2$data$Fbar_ages <- c(2,3)
input2$par$M_a <- input_asap$par$M_a 

### pull better starting selectivity values ###
my_modelsave2 <- readRDS("~/Desktop/WHAMdiscards/ChapterVersion/bluefish/runs/bluefish_split_VBgrowth1/bluefish_split_VBgrowth1.rds")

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

#plot_wham_output(fit_asap, dir.main = "~/Desktop/WHAMdiscards/ChapterVersion/bluefish/runs/bluefish_split_LAA2_2", out.type = "pdf")
#saveRDS(fit_asap, "~/Desktop/WHAMdiscards/ChapterVersion/bluefish/runs/bluefish_split_LAA2_2/bluefish_split_LAA2_2.rds")
#fit_asap <- readRDS("~/Desktop/WHAMdiscards/ChapterVersion/bluefish/runs/bluefish_split_LAA2_2/bluefish_split_LAA2_2.rds")

peels <- retro(fit_asap)
fit_asap$peels <- peels

