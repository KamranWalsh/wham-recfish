
# code for "control" age-structured bluefish model 
# modifying/making some simplifications to current WHAM model 

#pak::pkg_install("GiancarloMCorrea/wham@growth", lib = "~/Desktop/WHAM/WHAMgrowth")
library("wham", lib.loc = "~/Desktop/WHAM/WHAMgrowth") # syntax below would change depending on whether this was WHAM-growth or most recent WHAM 

#attempt1 <- rec iid, multinomial; only NEC survey and MRIP CPUE 
#attempt2 <- rec iid, all surveys read in 
#attempt3 <- rec+1 and 2dar1, NEC and MRIP CPUE
#attempt4 <- rec+1 and 2dar1, all surveys
#attempt5 <- rec+1 and iid, all surveys read in 

asap3 <- read_asap3_dat("~/Desktop/WHAMdiscards/bluefishdata/BLF25.dat")

asap3$dat$use_index_acomp <- c(1,0,1,0,0,0,0,0,0)

asap3$dat$use_index <- c(1,0,1,0,0,0,0,0,0)

asap3$dat$sel_ini

input_asap <- prepare_wham_input(asap3,
                                 NAA_re = list(sigma="rec+1", cor="iid"),
                                 #selectivity = selectivity1,
                                 age_comp = "multinomial"
) 

fit_asap <- fit_wham(input_asap, do.retro = TRUE, do.osa = FALSE, do.sdrep = TRUE)
fit_asap$opt$convergence
check_convergence(fit_asap)

#saveRDS(fit_asap, "~/Desktop/WHAMdiscards/bluefish1/attempt1/attempt1.rds")
#fit_asap <- readRDS("~/Desktop/WHAMdiscards/bluefish1/attempt1/attempt1.rds")
#plot_wham_output(fit_asap, dir.main = "~/Desktop/WHAMdiscards/bluefish1/attempt1", out.type = "pdf")
