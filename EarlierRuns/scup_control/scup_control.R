
# code for "control" age-structured scup model 

#pak::pkg_install("GiancarloMCorrea/wham@growth", lib = "~/Desktop/WHAM/WHAMgrowth")
library("wham", lib.loc = "~/Desktop/WHAM/WHAMgrowth")
#library(wham) # syntax below would change depending on whether this was WHAM-growth or most recent WHAM 

### recreational landings and discards split into separate fleets ###

### run wiki for more recent runs 

#. scup_agestructured (old name attempt8.8.3_improverecdisc12)
#     after 4/9/26 meeting (selectivity switch "attempt8.8.3_improverecdisc12")
#     assessment indices but remove aggregate indices NECSPR, URIGSO, MAFALKG, NJKG, and make CTFAL, NYDEC decreasing logistic 
#     logistic comm and rec landing fleet blocks
#     initial_pars fleet block 8 age 3 = 1
#     in older WHAM growth version for some reason NEAMAP fal selectivity parameter age 3 also needs to be fixed (haven't checked to see if other configurations can be run in WHAM-growth without changing anything except attempt8.8.3_improverecdisc10)
#. attempt8.8.3_improverecdisc12.2 = to have the same index selectivity configuration as WHAM-growth configuration growth9.6_moreindices4, change CTSPR to 1:7 and NEAMAP fall to c(1:3,8) when running age-structured model in WHAM-growth 

#. scup_split_agestructured <- (old name attempt9)
#.   simplify fleet sel blocks <- 1 block for comm land and comm disc, 2 blocks for rec land and rec disc 
#.   some changes made to index sel pars for convergence 

#. scup_combined_agestructured
#.  attempt9 with recreational landings and discards combined into aggregate catch

asap3 <- read_asap3_dat("~/Desktop/WHAMdiscards/scupdata/MTA2023_NEWSET_ESS_V1_1984.dat")

#indices = "attempt8.8.3_improverecdisc12" #switch for different index assumptions

asap3$dat$use_index_acomp <- c(1,0,1,1,1,1,0,0,0,0,0,0,0,1,1,1,1)

asap3$dat$use_index <- c(1,0,1,1,1,1,0,0,0,0,0,0,0,1,1,1,1)

#. attempt8.8.3_improverecdisc12.2
  #reduced indices
  selectivity1 <-list(model = list(
    #fleet
    "logistic","logistic","age-specific","age-specific",
    "logistic","logistic","age-specific","age-specific",
    "logistic","age-specific","logistic","age-specific",
    "logistic","age-specific","logistic","age-specific",
    
    #index
    "age-specific",#"age-specific",
    "decreasing-logistic","age-specific", 
    "decreasing-logistic","decreasing-logistic",#"age-specific","age-specific",
    "age-specific","age-specific","age-specific","age-specific"#,"age-specific"
  ),
  fix_pars =  list(
    #fleets
    
    #blocks <- updated ones (reduced indices full SSM)
    NULL, #c(4:8), #1 comm land 
    NULL, #c(4:8), #2 comm land 
    c(3),   #3 comm disc 
    c(3,8), #4 comm disc  
    NULL, #c(4:5,8), #5 rec land 
    NULL, #c(5:8), #6 rec land 
    c(2),   #7 rec disc 
    c(3), #8 rec disc 
    NULL, #c(4:8), #9 comm land 
    c(3),   #10 comm disc 
    NULL, #c(4:8), #11 rec land 
    c(3), #12 rec disc 
    NULL, #c(5:8), #13 comm land 
    c(3),   #14 comm disc 
    NULL, #c(5:8), #15 rec land 
    c(3), #16 rec disc 
    
    #indices <- from ASAP except for NECFAL being decreasing logistic 
    c(1,4:8),         #NECWIN
    #c(1:2),             #NECSPR
    NULL, #c(1,6:8),   #NECFAL
    c(1:7),            #CTDEEP spr
    NULL, #c(1,6:8),          #CTDEEP fal
    NULL, #c(1,4:8),          #NYDEC
    #c(1:8),            #MAFAL
    #c(1:8),            #NJKG
    #c(2:3),            #URIGSO
    c(1:8),            #VIMSYOY
    c(1:2,4:8),        #NEAMAP spr
    c(1:3,8),          #NEAMAP fal; fix age 3 as well in WHAM-growth for now   
    c(1,3:4)           #RIcoop
    
  ),
  initial_pars = list(
    #fleets <- reduced indices 
    
    c(2,0.3), #c(0.05,0.2,0.5,1,1,1,1,1),         #1 comm land 
    c(2,0.3), #c(0.05,0.2,0.5,1,1,1,1,1),         #2 comm land 
    c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #3 comm disc 
    c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #4 comm disc 
    c(2,0.3), #c(0.05,0.2,0.5,1,1,1,1,1),         #5 rec land 
    c(2,0.3), #c(0.05,0.2,0.5,1,1,1,1,1),         #6 rec land 
    c(0.5,1,0.5,0.1,0.1,0.1,0.1,0.1),  #7 rec disc 
    c(0.5,0.5,1,0.5,0.1,0.1,0.1,0.1), #8 rec disc (full SSM) (age 3 changed from 1 to 0.5 because some of the earlier configurations with all the blocks needed it to run)
    #c(0.5,0.5,1,0.1,0.1,0.1,0.1,0.1),  #8 rec disc (SCAA)
    c(2,0.3), #c(0.05,0.2,0.5,1,1,1,1,1),         #9 comm land 
    c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #10 comm disc 
    c(2,0.3), #c(0.05,0.2,0.5,1,1,1,1,1),         #11 rec land 
    c(0.5,0.5,1,1,0.1,0.1,0.1,0.1),    #12 rec disc 
    c(2,0.3), #c(0.05,0.2,0.5,1,1,1,1,1),         #13 comm land 
    c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #14 comm disc 
    c(2,0.3), #c(0.05,0.2,0.5,1,1,1,1,1),         #15 rec land 
    c(0.5,0.5,1,1,0.1,0.1,0.1,0.1),    #16 rec disc 
    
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
    "none", "none", "none", "none",
    "none", "none", "none", "none",
    "none", "none", "none", "none",
    
    "none", "none" , "none", "none",
    "none", "none","none", "none",
    "none"#, "none","none", "none", "none"
  )
  )

#for assessment sel blocks
asap3$dat$sel_block_assign[[3]][1:16] <- 5 
asap3$dat$sel_block_assign[[4]][1:16] <- 7

#attempt9 

selectivity1 <-list(model = list(
  #fleet
  
  "logistic", "age-specific", "logistic", "logistic", 
  "age-specific", "age-specific", 
  
  #index
  "age-specific",#"age-specific",
  "decreasing-logistic","age-specific", 
  "decreasing-logistic","decreasing-logistic",#"age-specific","age-specific",
  "age-specific","age-specific","age-specific","age-specific"#,"age-specific"
),
fix_pars =  list(
  #fleets
  
  #more blocks to mess with 
  NULL,
  c(3),
  NULL,
  NULL,
  c(2),
  c(3),
  
  #indices
  c(1:2), #c(1,4:8),         #NECWIN
  #c(1:2),             #NECSPR
  NULL, #c(1,6:8),   #NECFAL
  c(1:4),            #CTDEEP spr
  NULL, #c(1:8), # c(1,6:8),          #CTDEEP fal
  NULL, #c(1:8), # c(1,4:8),          #NYDEC
  #c(1:8),            #MAFAL
  #c(1:8),            #NJKG
  #c(2:3),            #URIGSO
  c(1:8),            #VIMSYOY
  c(1:2,4:8),        #NEAMAP spr
  c(1:3,8),          #NEAMAP fal
  c(1,3:4)           #RIcoop
  
  
),
initial_pars = list(
  #fleets
  c(2,0.3), 
  c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1),
  c(2,0.3),
  c(2,0.3),
  c(0.5,1,0.5,0.1,0.1,0.1,0.1,0.1), 
  c(0.5,0.5,1,0.5,0.1,0.1,0.1,0.1),
  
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
  "none", "none",
  
  "none", "none", "none", "none",
  "none", "none","none", "none",
  "none"
)
)

#for reduced sel blocks
asap3$dat$sel_block_assign[[1]][1:39] <- 1
asap3$dat$sel_block_assign[[2]][1:39] <- 2
asap3$dat$sel_block_assign[[3]][1:16] <- 3
asap3$dat$sel_block_assign[[3]][17:39] <- 4
asap3$dat$sel_block_assign[[4]][1:16] <- 5
asap3$dat$sel_block_assign[[4]][17:39] <- 6

asap3$dat$n_fleet_sel_blocks <- 6

input_asap <- prepare_wham_input(asap3,
                                 selectivity = selectivity1,
                                 #catchability = catchability, 
                                 recruit_model = 2,
                                 #M = M,
                                 NAA_re = list(sigma="rec+1", cor="iid", #all of these more recent configurations I've been running as full SSM
                                               N1_model = 0 #"age-specific-fe" if more recent WHAM
                                 ), 
                                 age_comp = "multinomial" 
) 

fit_asap <- fit_wham(input_asap, do.retro = FALSE, do.osa = TRUE, do.sdrep = TRUE, do.check = TRUE)
fit_asap$opt$convergence
check_convergence(fit_asap)

#plot_wham_output(fit_asap, dir.main = "~/Desktop/WHAMdiscards/scup2/attempt8.8.3_improverecdisc12.2", out.type = "pdf")
#fit_asap <- readRDS("~/Desktop/WHAMdiscards/scup2/scup_split_agestructured/scup_split_agestructured.rds")
#saveRDS(fit_asap, "~/Desktop/WHAMdiscards/scup2/scup_split_agestructured/scup_split_agestructured.rds")

### recreational landings and discards combined ###

input_asap <- prepare_wham_input(asap3) #same asap file 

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

selectivity1 <-list(model = list(
  #fleet
  
  "logistic", "logistic", "logistic",
  
  #index
  "age-specific",#"age-specific",
  "decreasing-logistic","age-specific", 
  "decreasing-logistic","decreasing-logistic",#"age-specific","age-specific",
  "age-specific","age-specific","age-specific","age-specific"#,"age-specific"
),
fix_pars =  list(
  #fleets
  
  #more blocks to mess with 
  NULL,
  NULL,
  NULL,
  
  #indices
  c(1:2), #c(1,4:8),         #NECWIN
  #c(1:2),             #NECSPR
  NULL, #c(1,6:8),   #NECFAL
  c(1:7),            #CTDEEP spr
  NULL, #c(1:8), # c(1,6:8),          #CTDEEP fal
  NULL, #c(1:8), # c(1,4:8),          #NYDEC
  #c(1:8),            #MAFAL
  #c(1:8),            #NJKG
  #c(2:3),            #URIGSO
  c(1:8),            #VIMSYOY
  c(1:2,4:8),        #NEAMAP spr
  c(1:3,8),          #NEAMAP fal
  c(1,3:4)           #RIcoop
  
  
),
initial_pars = list(
  #fleets
  c(2,0.3), 
  c(2,0.3),
  c(2,0.3),
  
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
  
  "none", "none", "none", "none",
  "none", "none","none", "none",
  "none"
)
)

# sel block pointers

#if doing one per fleet 
input_data$selblock_pointer_fleets[,1] <- 1
input_data$selblock_pointer_fleets[,2] <- 2

input_data$selblock_pointer_fleets[,2][1:16] <- 2
input_data$selblock_pointer_fleets[,2][17:39] <- 3

#indices (change starting index no. depending on how many landings blocks there are)
input_data$selblock_pointer_indices[,1] <- 4#3
input_data$selblock_pointer_indices[,2] <- 5#4
input_data$selblock_pointer_indices[,3] <- 6#5
input_data$selblock_pointer_indices[,4] <- 7#6
input_data$selblock_pointer_indices[,5] <- 8#7
input_data$selblock_pointer_indices[,6] <- 9#8
input_data$selblock_pointer_indices[,7] <- 10#9
input_data$selblock_pointer_indices[,8] <- 11#10
input_data$selblock_pointer_indices[,9] <- 12#11

#more convenient location to turn PAL and PAA on/off 
input_data$use_catch_pal[,1] <- 0
input_data$use_catch_pal[,2] <- 0

input_data$use_catch_paa[,1] <- 1
input_data$use_catch_paa[,2] <- 1

#prepare wham input file 
input1 <- prepare_wham_input(basic_info = input_data,
                             selectivity = selectivity1,
                             #catchability = catchability, 
                             recruit_model = 2,
                             #M = M,
                             NAA_re = list(sigma="rec+1", cor="iid", #all of these more recent configurations I've been running as full SSM
                                           N1_model = 0 #"age-specific-fe" if more recent WHAM
                             ), 
                             age_comp = "multinomial" 
) 

#not sure where else to specify this
input1$par$mean_rec_pars <- input_asap$par$mean_rec_pars
input1$par$log_F1 <- input_asap$par$log_F1[c(1,3)] #this is also by fleet
input1$data$Fbar_ages <- 5

### run model ###

my_model1 = fit_wham(MakeADFun.silent = FALSE, input = input1, do.retro = TRUE, do.osa = FALSE) #OSA is not working properly for wham-growth; I might need to find some way to integrate newer OSA .hpp and recompile  
check_convergence(my_model1)

#plot_wham_output(my_model1, dir.main = "~/Desktop/WHAMdiscards/scup2/scup_agestructured_combined", out.type = "pdf")
#saveRDS(my_model1, "~/Desktop/WHAMdiscards/scup2/scup_combined_agestructured/scup_combined_agestructured.rds")
#my_model <- readRDS("~/Desktop/WHAMdiscards/scup2/scup_combined_agestructured/scup_combined_agestructured.rds")

