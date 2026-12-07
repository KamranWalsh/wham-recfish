
# code for "control" age-structured bluefish model 
# modifying/making some simplifications to current WHAM model 

#pak::pkg_install("GiancarloMCorrea/wham@growth", lib = "~/Desktop/WHAM/WHAMgrowth")
library("wham", lib.loc = "~/Desktop/WHAM/WHAMgrowth") # syntax below would change depending on whether this was WHAM-growth or most recent WHAM 

### recreational landings and discards combined ###

# any of these work, going with attempt5 (now bluefish_agestructured) since most similar to current bluefish WHAM-growth models
#attempt1 <- rec iid, multinomial; only NEC survey and MRIP CPUE 
#attempt2 <- rec iid, all surveys read in 
#attempt3 <- rec+1 and 2dar1, NEC and MRIP CPUE
#attempt4 <- rec+1 and 2dar1, all surveys
#attempt5 <- rec+1 and iid, all surveys read in <- now bluefish_combined_agestructured
#attempt6 <- attempt5 with reduced fleet sel blocks 

asap3 <- read_asap3_dat("~/Desktop/WHAMdiscards/bluefishdata/BLF25.dat")

#asap3$dat$use_index_acomp <- c(1,0,1,0,0,0,0,0,0)

#asap3$dat$use_index <- c(1,0,1,0,0,0,0,0,0)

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

#asap3$dat$sel_block_assign[[2]][1:15] <- 3
#asap3$dat$sel_block_assign[[2]][16:40] <- 4

#asap3$dat$n_fleet_sel_blocks <- 4

input_asap <- prepare_wham_input(asap3,
                                 NAA_re = list(sigma="rec+1", cor="iid"),
                                 selectivity = selectivity1,
                                 age_comp = "multinomial"
) 

fit_asap <- fit_wham(input_asap, do.retro = TRUE, do.osa = FALSE, do.sdrep = TRUE)
fit_asap$opt$convergence
check_convergence(fit_asap)

#saveRDS(fit_asap, "~/Desktop/WHAMdiscards/bluefish1/attempt1/attempt1.rds")
#fit_asap <- readRDS("~/Desktop/WHAMdiscards/bluefish1/bluefish_combined_agestructured/bluefish_combined_agestructured.rds")
#plot_wham_output(fit_asap, dir.main = "~/Desktop/WHAMdiscards/bluefish1/attempt1", out.type = "pdf")

### recreational landings and discards split into separate fleets ###

input_asap <- prepare_wham_input(asap3) #same asap file 

input_data <- readRDS("~/Desktop/WHAMdiscards/wham-recfish/bluefish_growth/bluefish_growth_inputdata_split.rds") #manually formed dataframe from scup_catchatlength_combined.R 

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

peels <- retro(fit_asap)
fit_asap$peels <- peels

#plot_wham_output(fit_asap, dir.main = "~/Desktop/WHAMdiscards/bluefish1/bluefish_split_agestructured", out.type = "pdf")
#saveRDS(fit_asap, "~/Desktop/WHAMdiscards/bluefish1/bluefish_split_agestructured/bluefish_split_agestructured.rds")
#fit_asap <- readRDS("~/Desktop/WHAMdiscards/bluefish1/bluefish_split_agestructured/bluefish_split_agestructured.rds")


