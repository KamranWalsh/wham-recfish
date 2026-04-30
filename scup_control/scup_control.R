
# code for "control" age-structured scup model 
# simplified version with only NECWIN and NECFAL converges and has good fit/diagnostics with the fleet selectivity below, but has large retrospective pattern that treating all NAA as RE only marginally improves 
# using all 12 assessment surveys dramatically improves retrospective pattern, especially with all NAA as RE, but has convergence issues unless most selectivity params are fixed

library(wham) # syntax below would change depending on whether this was WHAM-growth or most recent WHAM 

##############################################
############### earlier runs #################
##############################################

#read data 
asap3 <- read_asap3_dat("~/Desktop/WHAMdiscards/scupdata/MTA2023_NEWSET_ESS_V1_1984.dat")

asap3$dat$use_index_acomp <- c(1,0,1,0,0,0,0,0,0,0,0,0,0,0,0,0,0)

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

#try this to test initial pars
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

##############################################
############### more recent runs #############
##############################################

### run wiki for more recent runs 

#. attempt8.8.3_improverecdisc4
#     fleet selectivity for indices == "reduced" 
#     3 NEC indices, URIGSO, NEAMAP SPR + FAL, estimate PAA only for NEC surveys 
#     initial_pars fleet block 8 age 3 = 0.5 

#. attempt8.8.3_improverecdisc5
#     attempt8.8.3_improverecdisc4 with all landings blocks logistic 

#. attempt8.8.3_improverecdisc6
#     only one sel block for each landings fleet (logistic), iid RE on rec landings 

#. attempt8.8.3_improverecdisc7
#     only one block for each fleet (landing = logistic, discards = double logistic), iid RE on all fleets 

#. attempt8.8.3_improverecdisc8 
#     attempt8.8.3_improverecdisc6 with rest of assessment surveys added (no PAA except NEC)
#     RE on comm landings block
#     initial_pars fleet block 8 age 3 = 1 

#. attempt8.8.3_improverecdisc9 
#     attempt8.8.3_improverecdisc4 with rest of assessment sureys added back in 
#     initial_pars fleet block 8 age 3 = 1 

#. attempt8.8.3_improverecdisc10 
#     attempt8.8.3_improverecdisc9 with PAA estimated for all indices except CTFAL and NYDEC 

#. attempt8.8.3_improverecdisc11 
#     attempt8.8.3_improverecdisc10 with all landings blocks as logistic 
#     initial_pars fleet block 8 age 3 = 0.5

#. attempt8.8.3_improverecdisc12
#     after 4/9/26 meeting (selectivity switch "attempt8.8.3_improverecdisc12")
#     remove aggregate indices NECSPR, URIGSO, MAFALKG, NJKG, and make CTFAL, NYDEC decreasing logistic 
#     logistic comm and rec landing fleet blocks
#     initial_pars fleet block 8 age 3 = 1
#     in older WHAM growth version for some reason NEAMAP fal selectivity parameter age 3 also needs to be fixed (haven't checked to see if other configurations can be run in WHAM-growth without changing anything except attempt8.8.3_improverecdisc10)
#. attempt8.8.3_improverecdisc12.2 = to have the same index selectivity configuration as WHAM-growth configuration growth9.6_moreindices4, change CTSPR to 1:7 and NEAMAP fal to c(1:3,8) when running age-structured model in WHAM-growth 

asap3 <- read_asap3_dat("~/Desktop/WHAMdiscards/scupdata/MTA2023_NEWSET_ESS_V1_1984.dat")

indices = "attempt8.8.3_improverecdisc12" #switch for different index assumptions

asap3$dat$use_index_acomp <- c(1,0,1,1,0,0,0,0,0,0,0,0,0,1,1,1,1)

asap3$dat$use_index <- c(1,1,1,1,1,1,0,1,0,0,1,1,0,1,1,1,1)

if(indices == "all"){
  #reduced indices
  selectivity1 <-list(model = list(
    #fleet
    "age-specific","age-specific","age-specific","age-specific",
    "age-specific","age-specific","age-specific","age-specific",
    "age-specific","age-specific","age-specific","age-specific",
    "age-specific","age-specific","age-specific","age-specific",
    
    #index
    "age-specific","age-specific","decreasing-logistic","age-specific", 
    "age-specific","age-specific","age-specific","age-specific",
    "age-specific","age-specific","age-specific","age-specific","age-specific"
  ),
  fix_pars =  list(
    #fleets
    
    #blocks <- updated ones (reduced indices full SSM)
    c(4:8), #1 comm land 
    c(4:8), #2 comm land 
    c(3),   #3 comm disc 
    c(3,8), #4 comm disc  
    c(4:5,8), #5 rec land 
    c(5:8), #6 rec land 
    c(2),   #7 rec disc 
    c(3), #8 rec disc 
    c(4:8), #9 comm land 
    c(3),   #10 comm disc 
    c(4:8), #11 rec land 
    c(3), #12 rec disc 
    c(5:8), #13 comm land 
    c(3),   #14 comm disc 
    c(5:8), #15 rec land 
    c(3), #16 rec disc 
    
    #indices <- from ASAP except for NECFAL being decreasing logistic 
    c(1,4:8),         #NECWIN
    c(1:2),             #NECSPR
    NULL, #c(1,6:8),   #NECFAL
    c(1:4),            #CTDEEP spr
    c(1,6:8),          #CTDEEP fal
    c(1,4:8),          #NYDEC
    c(1:8),            #MAFAL
    c(1:8),            #NJKG
    c(2:3),            #URIGSO
    c(1:8),            #VIMSYOY
    c(1:2,4:8),        #NEAMAP spr
    c(1:2,4:8),          #NEAMAP fal
    c(1,3:4)           #RIcoop
    
  ),
  initial_pars = list(
    #fleets <- reduced indices 
    
    c(0.05,0.2,0.5,1,1,1,1,1),         #1 comm land 
    c(0.05,0.2,0.5,1,1,1,1,1),         #2 comm land 
    c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #3 comm disc 
    c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #4 comm disc 
    c(0.05,0.2,0.5,1,1,1,1,1),         #5 rec land 
    c(0.05,0.2,0.5,1,1,1,1,1),         #6 rec land 
    c(0.5,1,0.5,0.1,0.1,0.1,0.1,0.1),  #7 rec disc 
    c(0.5,0.5,1,0.5,0.1,0.1,0.1,0.1), #8 rec disc (full SSM) (age 3 changed from 1 to 0.5 because some of the earlier configurations with all the blocks needed it to run)
    #c(0.5,0.5,1,0.1,0.1,0.1,0.1,0.1),  #8 rec disc (SCAA)
    c(0.05,0.2,0.5,1,1,1,1,1),         #9 comm land 
    c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #10 comm disc 
    c(0.05,0.2,0.5,1,1,1,1,1),         #11 rec land 
    c(0.5,0.5,1,1,0.1,0.1,0.1,0.1),    #12 rec disc 
    c(0.05,0.2,0.5,1,1,1,1,1),         #13 comm land 
    c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #14 comm disc 
    c(0.05,0.2,0.5,1,1,1,1,1),         #15 rec land 
    c(0.5,0.5,1,1,0.1,0.1,0.1,0.1),    #16 rec disc 
    
    #indices
    c(0,1,1,0.1,0.1,0.1,0.1,0.1), #1 NECWIN
    c(0,1,1,1,1,1,1,1), #3 NECSPR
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
    
    "none", "none", "none", "none",
    "none", "none","none", "none",
    "none", "none","none", "none", "none"
  )
  )
}

asap3$dat$use_index_acomp <- c(1,0,1,1,1,1,0,0,0,0,0,0,0,1,1,1,1)

asap3$dat$use_index <- c(1,0,1,1,1,1,0,0,0,0,0,0,0,1,1,1,1)

if(indices == "attempt8.8.3_improverecdisc12"){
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
    c(1:4),            #CTDEEP spr
    NULL, #c(1,6:8),          #CTDEEP fal
    NULL, #c(1,4:8),          #NYDEC
    #c(1:8),            #MAFAL
    #c(1:8),            #NJKG
    #c(2:3),            #URIGSO
    c(1:8),            #VIMSYOY
    c(1:2,4:8),        #NEAMAP spr
    c(1:2,4:8),          #NEAMAP fal; fix age 3 as well in WHAM-growth for now   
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
}

#trying different logistic selectivities/blocks (remove the [[1]] from asap3[[1]] if using WHAM-growth)

if(indices == "re_sel"){
  asap3[[1]]$dat$sel_block_assign[[1]] <- rep(1, times = 39) #only keeping one block per fleet 
  
  #asap3[[1]]$dat$sel_block_assign[[1]][1:13] <- 1    #having 4 blocks per fleet 
  #asap3[[1]]$dat$sel_block_assign[[1]][14:22] <- 11
  #asap3[[1]]$dat$sel_block_assign[[1]][23:29] <- 12
  #asap3[[1]]$dat$sel_block_assign[[1]][30:39] <- 13
  
  #asap3[[1]]$dat$sel_block_assign[[2]] <- rep(2, times = 39) #only keeping one block per fleet 
  
  asap3[[1]]$dat$sel_block_assign[[2]][1:13] <- 2     #having 4 blocks per fleet 
  asap3[[1]]$dat$sel_block_assign[[2]][14:22] <- 3
  asap3[[1]]$dat$sel_block_assign[[2]][23:29] <- 7
  asap3[[1]]$dat$sel_block_assign[[2]][30:39] <- 9
  
  asap3[[1]]$dat$sel_block_assign[[3]] <- rep(4, times = 39) #only keeping one block per fleet 
  
  #asap3[[1]]$dat$sel_block_assign[[3]] <- rep(4, times = 39)
  
  #asap3[[1]]$dat$sel_block_assign[[4]] <- rep(4, times = 39)
  
  asap3[[1]]$dat$sel_block_assign[[4]][1:16] <- 5    #having 4 blocks per fleet (changes block time series of blocks 1 and 2 from ASAP file version)
  asap3[[1]]$dat$sel_block_assign[[4]][17:22] <- 6
  asap3[[1]]$dat$sel_block_assign[[4]][23:29] <- 8
  asap3[[1]]$dat$sel_block_assign[[4]][30:39] <- 10
  
  asap3[[1]]$dat$n_fleet_sel_blocks <- 10 #change this depending on how many blocks you end up with 
}

#turn fleets blocks on and off to match what's defined in the function above 
if(indices == "re_sel"){
  #reduced indices
  selectivity1 <-list(model = list(
    #fleet
    "logistic","age-specific","age-specific",
    "logistic","age-specific","age-specific",
    "age-specific","age-specific","age-specific",
    "age-specific", #"logistic","logistic","logistic",
    
    #index
    "age-specific","age-specific","decreasing-logistic","age-specific", 
    "age-specific","age-specific","age-specific","age-specific",
    "age-specific","age-specific","age-specific","age-specific","age-specific"
  ),
  fix_pars =  list(
    #fleets
    
    #blocks <- updated ones (reduced indices full SSM)
    NULL, #c(4:8), #1 comm land 
    c(3),   #3 comm disc now 2
    c(3,8), #4 comm disc now 3
    NULL, #c(4:5,8), #5 rec land now 4
    c(2),   #7 rec disc now 5
    c(3), #8 rec disc now 6
    c(3),   #10 comm disc now 7
    c(3), #12 rec disc now 8
    c(3),   #14 comm disc now 9 
    c(3), #16 rec disc now 10
    
    #extra sel blocks that can be assigned
    #NULL, #11 comm land 
    #NULL, #12 comm land 
    #NULL, #13 comm land 
    
    #indices <- from ASAP except for NECFAL being decreasing logistic 
    c(1,4:8),         #NECWIN now 11
    c(1:2),             #NECSPR now 12
    NULL, #c(1,6:8),   #NECFAL now 13
    c(1:4),            #CTDEEP spr
    c(1,6:8),          #CTDEEP fal
    c(1,4:8),          #NYDEC
    c(1:8),            #MAFAL
    c(1:8),            #NJKG
    c(2:3),            #URIGSO now 14
    c(1:8),            #VIMSYOY
    c(1:2,4:8),        #NEAMAP spr now 15
    c(1:2,4:8),          #NEAMAP fall now 16
    c(1,3:4)           #RIcoop
    
  ),
  initial_pars = list(
    #fleets <- reduced indices 
    
    c(2,0.3),#c(0.05,0.2,0.5,1,1,1,1,1),         #1 comm land 
    c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #3 comm disc now 2
    c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #4 comm disc now 3
    c(2,0.3), #c(0.05,0.2,0.5,1,1,1,1,1),         #5 rec land now 4
    c(0.5,1,0.5,0.1,0.1,0.1,0.1,0.1),  #7 rec disc now 5
    c(0.5,0.5,1,0.5,0.1,0.1,0.1,0.1), #8 rec disc (full SSM) now 6 (age 3 changed from 1 to 0.5 because some of the earlier configurations with all the blocks needed it to run)
    c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #10 comm disc now 7
    c(0.5,0.5,1,1,0.1,0.1,0.1,0.1),    #12 rec disc now 8
    c(0.25,0.5,1,0.1,0.1,0.1,0.1,0.1), #14 comm disc now 9
    c(0.5,0.5,1,1,0.1,0.1,0.1,0.1),    #16 rec disc now 10
    
    #indices
    c(0,1,1,0.1,0.1,0.1,0.1,0.1), #1 NECWIN now 11
    c(0,1,1,1,1,1,1,1), #3 NECSPR now 12
    c(2,0.3), #3 NECFAL now 13
    c(0,1,1,1,1,1,1,1), #4 CTDEEP spr
    c(1,1,1,1,1,0.03,0.03,0.03), #5 CTDEEP fal
    c(1,1,1,0,0,0,0,0), #6 NYDEC
    c(1,1,1,0,0,0,0,0), #8 MAFAL
    c(1,1,1,0,0,0,0,0), #11 NJKG
    c(1,1,1,0,0,0,0,0), #12 URIGSO now 14
    c(1,0,0,0,0,0,0,0), #14 VIMSYOY
    c(0,1,1,0,0,0,0,0), #15 NEAMAP spr now 15
    c(1,1,1,0,0,0,0,0), #16 NEAMAP fal now 16
    c(0.01,0.5,1,1,1,1,1,1) #17 RIcoop
  ),
  re = list(
    "iid", "none", "none",
    "iid","none", "none",
    "none", "none", "none", "none",
    
    "none", "none", "none",
    "none", "none", "none", "none",
    "none", "none","none", "none",
    "none", "none"#,"none", "none"
  )
  )
}

#varies permutations of these either don't work or work but don't seem to change much  
#catchability = list(re = c("iid", "iid","iid", "none","none", "none"))
#M <- list(re_model=matrix("iid_y",1,1))

# change rec landing and discard blocks  (if not using indices == "re_sel")
asap3$dat$sel_block_assign[[3]][1:16] <- 5 # doesn't seem to change much compared to discards aside lower mgc; marginally helps convergence with all 12 indices
asap3$dat$sel_block_assign[[4]][1:16] <- 7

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

fit_asap <- fit_wham(input_asap, do.retro = TRUE, do.osa = TRUE, do.sdrep = TRUE, do.check = TRUE)
fit_asap$opt$convergence
check_convergence(fit_asap)

#plot_wham_output(fit_asap, dir.main = "~/Desktop/WHAMdiscards/scup2/attempt8.8.3_improverecdisc12.2", out.type = "pdf")
#fit_asap <- readRDS("~/Desktop/WHAMdiscards/scup2/attempt8.8.3_improverecdisc12.2/attempt8.8.3_improverecdisc12.2.rds")
#saveRDS(fit_asap, "~/Desktop/WHAMdiscards/scup2/attempt8.8.3_improverecdisc12.2/attempt8.8.3_improverecdisc12.2.rds")

fit_asap <- make_osa_residuals3(fit_asap)

nrow(fit_asap$OSA.agecomp)

