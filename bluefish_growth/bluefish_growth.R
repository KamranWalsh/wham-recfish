#early WHAM-growth model runs fitting to bluefish catch-at-length data 

library(readxl)
library(wham)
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
  #"len-double-normal","len-double-normal","len-double-normal","len-double-normal","len-double-normal",
  
  #index
  "age-specific","age-specific","logistic","age-specific","age-specific","age-specific","age-specific","age-specific","age-specific"
),
fix_pars =  list(
  #fleets
  NULL, #c(2:3),
  NULL, #c(3,7),
  NULL, #c(3,7),
  NULL, #c(3:4,7),
  NULL, #c(3,7),
  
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

#these need to be changed if you aren't keeping a sequential number of indices <- figure out some alternative for hard coding

#input_data$selblock_pointer_fleets[,1] <- 1
#input_data$selblock_pointer_fleets[,2][1:15] <- 3
#input_data$selblock_pointer_fleets[,2][16:26] <- 4
#input_data$selblock_pointer_fleets[,2][27:40] <- 4

#input_data$selblock_pointer_fleets[,2][1:5] <- 3
#input_data$selblock_pointer_fleets[,2][6:15] <- 4
#input_data$selblock_pointer_fleets[,2][16:26] <- 5
#input_data$selblock_pointer_fleets[,2][27:40] <- 6

#input_data$selblock_pointer_indices[,1] <- 5
#input_data$selblock_pointer_indices[,2] <- 6
#input_data$selblock_pointer_indices[,3] <- 7
#input_data$selblock_pointer_indices[,4] <- 8
#input_data$selblock_pointer_indices[,5] <- 9
#input_data$selblock_pointer_indices[,6] <- 10
#input_data$selblock_pointer_indices[,7] <- 11
#input_data$selblock_pointer_indices[,8] <- 12
#input_data$selblock_pointer_indices[,9] <- 13

#more convenient location to turn PAL and PAA on/off 

input_data$use_catch_pal[,1] <- 1
input_data$use_catch_pal[,2] <- 1

input_data$use_catch_paa[,1] <- 0
input_data$use_catch_paa[,2] <- 0

#first trying models that just fit to length data while still using WAA for growth information

input1 = prepare_wham_input(basic_info = input_data, 
                            selectivity = selectivity1,
                            recruit_model = 2,
                            NAA_re = list(sigma="rec+1", cor="iid", #2dar1 in assessment/age structured model 
                                          N1_model = 0,
                                          M = M,
                                          N1_pars = input_data$N1_ini
                            ), 
                            age_comp = "multinomial" 
) 

#not sure where else to specify this
input1$par$mean_rec_pars <- input_asap$par$mean_rec_pars
input1$par$log_F1 <- input_asap$par$log_F1
input1$data$Fbar_ages <- c(2,3)
input1$par$M_a <- input_asap$par$M_a #I guess do this for now until we figure out how to properly enter M into this version of WHAM without it defaulting to 0.2
#input1$random <- NULL

# pull starting guesses for selectivity parameters from  previously estimated values 
#my_modelsave <- readRDS("~/Desktop/WHAMdiscards/bluefish_growth1/growth6/growth6_3/growth6_3.rds")
#my_modelsave <- fit_asap

#comm
input1$par$logit_selpars[1,] <- my_modelsave$input$par$logit_selpars[1,] #my_modelsave$rep$logit_selpars[1,]
input1$par$logit_selpars[2,] <- my_modelsave$input$par$logit_selpars[2,] #my_modelsave$rep$logit_selpars[2,]

#rec
input1$par$logit_selpars[3,] <- my_modelsave$input$par$logit_selpars[3,] #my_modelsave$rep$logit_selpars[3,] #extract transformed selectivity parameters 
input1$par$logit_selpars[4,] <- my_modelsave$input$par$logit_selpars[4,] #my_modelsave$rep$logit_selpars[4,]
input1$par$logit_selpars[5,] <- my_modelsave$input$par$logit_selpars[5,] #my_modelsave$rep$logit_selpars[5,]

### run model ###
#plot_wham_output(fit_asap, dir.main = "~/Desktop/WHAMdiscards/bluefish_growth1/growth6/growth6_3", out.type = "pdf")
#saveRDS(fit_asap, "~/Desktop/WHAMdiscards/bluefish_growth1/growth6/growth6_3/growth6_3.rds")
#fit_asap <- readRDS("~/Desktop/WHAMdiscards/bluefish_growth1/growth6/growth6_3/growth6_3.rds")


