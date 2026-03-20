
# code for "control" age-structured scup model 
# simplified version with only NECWIN and NECFAL converges and has good fit/diagnostics with the fleet selectivity below, but has large retrospective pattern that treating all NAA as RE only marginally improves 
# using all 12 assessment surveys dramatically improves retrospective pattern, especially with all NAA as RE, but has convergence issues unless most selectivity params are fixed

library(wham) #make sure this is WHAM-growth or else some of the syntax below needs to be updated 

#read data 
asap3 <- read_asap3_dat("~/Desktop/WHAMdiscards/scupdata/MTA2023_NEWSET_ESS_V1_1984.dat")

asap3$dat$use_index_acomp <- c(1,0,1,0,0,0,0,0,0,0,0,0,0,0,0,0)

asap3$dat$use_index <- c(1,0,1,0,0,0,0,0,0,0,0,0,0,0,0,0)

#selectivity <- for NECWIN and FALL only
selectivity1 <-list(model = list(
  #fleet
  "age-specific","age-specific","age-specific","age-specific",
  "age-specific","age-specific","age-specific","age-specific",
  "age-specific","age-specific","age-specific","age-specific",
  "age-specific","age-specific","age-specific","age-specific",
  
  #index
  "age-specific","decreasing-logistic"#,"age-specific","age-specific",
  #"age-specific","age-specific","age-specific","age-specific",
  #"age-specific","age-specific","age-specific","age-specific"
),
fix_pars =  list(
  #fleets
  
  #blocks 
  c(4:6), #1 comm land 
  c(4:6), #2 comm land 
  c(3),   #3 comm disc 
  c(3:8), #4 comm disc 
  c(4:8), #5 rec land 
  c(4:7), #6 rec land 
  c(2),   #7 rec disc 
  c(2:8), #8 rec disc 
  c(4:6), #9 comm land 
  c(3),   #10 comm disc 
  c(4:7), #11 rec land 
  c(3:8), #12 rec disc 
  c(4:6), #13 comm land 
  c(3),   #14 comm disc 
  c(4:6), #15 rec land 
  c(3:7), #16 rec disc 

  #indices <- from ASAP except for NECFAL being decreasing logistic 
  c(1:2,4:8),         #NECWIN
  NULL#, #c(1,6:8),   #NECFAL
  #c(1:4),            #CTDEEP spr
  #c(1,6:8),          #CTDEEP fal
  #c(1,4:8),          #NYDEC
  #c(1:8),            #MAFAL
  #c(1:8),            #NJKG
  #c(2:8),            #URIGSO
  #c(1:8),            #VIMSYOY
  #c(1:2,4:8),        #NEAMAP spr
  #c(1,4:8),          #NEAMAP fal
  #c(1,3:4)           #RIcoop
  
),
re = list(
  #fleets
  "none", "none", "none", "none",
  "none", "none", "none", "none",
  "none", "none", "none", "none",
  "none", "none", "none", "none",
  
  #indices
  "none", "none"#,"none", "none",
  #"none", "none","none", "none",
  #"none", "none","none", "none"
)
)

#try this to test 
selectivity1 <-list(model = list(
  #fleet
  "age-specific","age-specific","age-specific","age-specific",
  "age-specific","age-specific","age-specific","age-specific",
  "age-specific","age-specific","age-specific","age-specific",
  "age-specific","age-specific","age-specific","age-specific",
  
  #index
  "age-specific","decreasing-logistic"#,"age-specific","age-specific",
  #"age-specific","age-specific","age-specific","age-specific",
  #"age-specific","age-specific","age-specific","age-specific"
),
fix_pars =  list(
  #fleets
  
  #blocks 
  c(4:6), #1 comm land 
  c(4:6), #2 comm land 
  c(3),   #3 comm disc 
  c(3:8), #4 comm disc 
  c(4:8), #5 rec land 
  c(4:7), #6 rec land 
  c(2),   #7 rec disc 
  c(2:8), #8 rec disc 
  c(4:6), #9 comm land 
  c(3),   #10 comm disc 
  c(4:7), #11 rec land 
  c(3:8), #12 rec disc 
  c(4:6), #13 comm land 
  c(3),   #14 comm disc 
  c(4:6), #15 rec land 
  c(3:7), #16 rec disc 
  
  #indices <- from ASAP except for NECFAL being decreasing logistic 
  c(1:2,4:8),         #NECWIN
  NULL #c(1,6:8)#,           #NECFAL
  #c(1:4),            #CTDEEP spr
  #c(1,6:8),          #CTDEEP fal
  #c(1,4:8),          #NYDEC
  #c(1:8),            #MAFAL
  #c(1:8),            #NJKG
  #c(2:8),            #URIGSO
  #c(1:8),            #VIMSYOY
  #c(1:2,4:8),        #NEAMAP spr
  #c(1,4:8),          #NEAMAP fal
  #c(1,3:4)           #RIcoop
  
),
re = list(
  #fleets
  "none", "none", "none", "none",
  "none", "none", "none", "none",
  "none", "none", "none", "none",
  "none", "none", "none", "none",
  
  #indices
  "none", "none"#,"none", "none",
  #"none", "none","none", "none",
  #"none", "none","none", "none"
),
initial_pars = list(
  #fleets
  c(0.05,0.2,0.5,1,1,1,1,1),         #1 comm land 
  c(0.05,0.2,0.5,1,1,1,1,1),         #2 comm land 
  c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #3 comm disc 
  c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #4 comm disc 
  c(0.05,0.2,0.5,1,1,1,1,1),         #5 rec land 
  c(0.05,0.2,0.5,1,1,1,1,1),         #6 rec land 
  c(0.5,1,0.5,0.1,0.1,0.1,0.1,0.1),  #7 rec disc 
  c(0.5,1,0.5,0.1,0.1,0.1,0.1,0.1),  #8 rec disc 
  c(0.05,0.2,0.5,1,1,1,1,1),         #9 comm land 
  c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #10 comm disc 
  c(0.05,0.2,0.5,1,1,1,1,1),         #11 rec land 
  c(0.5,1,1,0.5,0.1,0.1,0.1,0.1),    #12 rec disc 
  c(0.05,0.2,0.5,1,1,1,1,1),         #13 comm land 
  c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #14 comm disc 
  c(0.05,0.2,0.5,1,1,1,1,1),         #15 rec land 
  c(0.5,1,1,0.5,0.1,0.1,0.1,0.1),    #16 rec disc 
  
  #indices
  c(0,1,1,0.1,0.1,0.1,0.1,0.1), #1 NECWIN
  c(2,0.3)#, #3 NECFAL
  #c(0,1,1,1,1,1,1,1), #4 CTDEEP spr
  #c(1,1,1,1,1,0.03,0.03,0.03), #5 CTDEEP fal
  #c(1,1,1,0,0,0,0,0), #6 NYDEC
  #c(1,1,1,0,0,0,0,0), #8 MAFAL
  #c(1,1,1,0,0,0,0,0), #11 NJKG
  #c(1,1,1,0,0,0,0,0), #12 URIGSO
  #c(1,0,0,0,0,0,0,0), #14 VIMSYOY
  #c(0,1,1,0,0,0,0,0), #15 NEAMAP spr
  #c(1,1,1,0,0,0,0,0), #16 NEAMAP fal
  #c(0.01,0.5,1,1,1,1,1,1) #17 RIcoop
)
)

#selectivity <- this configuration for all surveys converges when initial pars for older ages in landing blocks are lowered; for rec+1 the last comm land and rec land sel blocks need to be fixed at 4:8 
selectivity1 <-list(model = list(
  #fleet
  
  "age-specific","age-specific","age-specific","age-specific",
  "age-specific","age-specific","age-specific","age-specific",
  "age-specific","age-specific","age-specific","age-specific",
  "age-specific","age-specific","age-specific","age-specific",
  
  #index
  "age-specific","decreasing-logistic","age-specific","age-specific",
  "age-specific","age-specific","age-specific","age-specific",
  "age-specific","age-specific","age-specific","age-specific"
),
fix_pars =  list(
  #fleets
  
  #blocks
  c(4:5), #1 comm land 
  c(1:7), #2 comm land 
  c(3:8), #3 comm disc 
  c(3), #4 comm disc 
  c(4:8), #5 rec land 
  c(4:7), #6 rec land 
  c(2), #7 rec disc 
  c(2:8), #8 rec disc 
  c(4:5), #9 comm land 
  c(3), #10 comm disc 
  c(4:7), #11 rec land 
  c(3:8), #12 rec disc 
  c(4:7), #13 comm land 
  c(3), #14 comm disc 
  c(4:7), #15 rec land 
  c(3:7), #16 rec disc 
  
  #indices
  c(1:2,4:8),        #NECWIN
  #c(1:2),           #NECSPR
  NULL, #c(1,6:8),   #NECFAL
  c(1:4),            #CTDEEP spr
  c(1,6:8),          #CTDEEP fal
  c(1,4:8),          #NYDEC
  c(1:8),            #MAFAL
  c(1:8),            #NJKG
  c(2:8),            #URIGSO
  c(1:8),            #VIMSYOY
  c(1:2,4:8),        #NEAMAP spr
  c(1,4:8),          #NEAMAP fal
  c(1,3:4)           #RIcoop
  
),
initial_pars = list(
  #fleets
  c(0.05,0.2,0.5,1,1,1,0.5,0.5),         #1 comm land 
  c(0.05,0.2,0.5,1,1,1,0.5,0.5),         #2 comm land 
  c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #3 comm disc 
  c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #4 comm disc 
  c(0.05,0.2,0.5,1,1,1,1,1),         #5 rec land 
  c(0.05,0.2,0.5,1,1,1,0.5,0.5),         #6 rec land 
  c(0.5,1,0.5,0.1,0.1,0.1,0.1,0.1),  #7 rec disc 
  c(0.5,1,0.5,0.1,0.1,0.1,0.1,0.1),  #8 rec disc 
  c(0.05,0.2,0.5,1,1,1,0.5,0.5),         #9 comm land 
  c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #10 comm disc 
  c(0.05,0.2,0.5,1,1,1,0.5,0.5),         #11 rec land 
  c(0.5,1,1,0.5,0.1,0.1,0.1,0.1),    #12 rec disc 
  c(0.05,0.2,0.5,1,1,1,0.5,0.5),         #13 comm land 
  c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #14 comm disc 
  c(0.05,0.2,0.5,1,1,1,0.5,0.5),         #15 rec land 
  c(0.5,1,1,0.5,0.1,0.1,0.1,0.1),    #16 rec disc 
  
  #indices
  c(0,1,1,0.1,0.1,0.1,0.1,0.1), #1 NECWIN
  c(2,0.3), #3 NECFAL
  c(0,1,1,1,1,1,1,1), #4 CTDEEP spr
  c(1,1,1,1,1,0.03,0.03,0.03), #5 CTDEEP fal
  c(1,1,1,0,0,0,0,0), #6 NYDEC
  c(1,1,1,0,0,0,0,0), #8 MAFAL
  c(1,1,1,0,0,0,0,0), #11 NJKG
  c(1,1,1,0,0,0,0,0), #12 URIGSO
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
  
  "none", "none","none", "none",
  "none", "none","none", "none",
  "none", "none","none", "none"
)
)


catchability = list(re = c("none", "none"))

#prepare input file 
input_asap <- prepare_wham_input(asap3,
                                 selectivity = selectivity1,
                                 #catchability = catchability, 
                                 recruit_model = 2,
                                 NAA_re = list(sigma="rec", cor="iid",
                                               N1_model = 0 #age-specific-fe in later versions of WHAM 
                                 ), 
                                 age_comp = "multinomial" 
) 

fit_asap <- fit_wham(input_asap, do.retro = FALSE, do.osa = FALSE, do.sdrep = TRUE, do.check = TRUE)
fit_asap$opt$convergence
check_convergence(fit_asap)

#saveRDS(fit_asap, "~/Desktop/WHAMdiscards/scup2/attempt8.8.4/attempt8.8.4.rds")
#fit_asap <- readRDS("~/Desktop/WHAMdiscards/scup2/attempt8.8.4/attempt8.8.4.rds")
#plot_wham_output(fit_asap, dir.main = "~/Desktop/WHAMdiscards/scup2/attempt8.8.4", out.type = "pdf") #should start doing pdf to save storage space

