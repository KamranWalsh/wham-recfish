
# code for simulation testing using modified version of WHAM self_test function 

# changes made to this in cluster version since uploading

library(dplyr)
library(ggplot2)
library("wham", lib.loc = "~/Desktop/WHAM/WHAMgrowth")
library(snowfall)

args <- commandArgs(trailingOnly = TRUE)
if (length(args) == 0) {
  stop("Error: No Slurm Array Task ID provided to the script.", call. = FALSE)
}

sim_idx <- as.integer(args[1])

# modified self_test function to be compatible with WHAMgrowth
self_test <- function(fit_RDS = NULL, n = 10, seeds = NULL, which_seeds = NULL, conditional = TRUE, map_change = NULL, do_parallel = TRUE, n_cores  = NULL, 
                      res_dir = NULL, wham_location = NULL, test_dir = NULL, save_inputs = FALSE){
  
  if(is.null(fit_RDS)) stop("Provide fit_RDS, an RDS file name for a fitted WHAM model.")
  if(!is.null(res_dir)) {
    message("res_dir is provided, so self test files will be saved to ", res_dir, ". \n")
  }
  #if(is.null(wham_location)) wham_location <- system.file(package="wham")
  if(is.null(which_seeds)) which_seeds <- 1:n
  is_snowfall <- require("snowfall")
  is_parallel <- require("parallel")
  
  mod <- readRDS(fit_RDS)
  sim_type <- "sim"
  if(conditional) sim_type <- "cond_sim"
  
  if(is.null(seeds)) {
    set.seed(8675309)
    seeds <- sample(0:1e9, n)
  }
  if(!all(which_seeds %in% 1:length(seeds))) stop("some of which_seeds are outside 1 to n.")
  
  if(do_parallel){
    if(is_snowfall & is_parallel){
      if(is.null(n_cores)) n_cores <- parallel::detectCores()/2
      if(!is.null(res_dir)) snowfall::sfInit(parallel=TRUE, cpus=n_cores, slaveOutfile=file.path(res_dir,"self_test_log.txt"))
      snowfall::sfExportAll()
      sim_res <- snowfall::sfLapply(which_seeds, function(i){
        if(is.null(test_dir)) library(wham, lib.loc = wham_location)
        else pkgload::load_all(test_dir)
        fit <- readRDS(fit_RDS)
        sim_input <- fit$input
        sim_input$par <- fit$parList
        sim_input$data$do_SPR_BRPs[] <- 0
        sim_input$random <- NULL # so fit_wham doesn't try to do inner optimization
        if(conditional){
          temp <- grep(glob2rx("do_simulate_*_re"), names(sim_input$data), value = TRUE)
          # temp <- c("do_simulate_Ecov_re", "do_simulate_L_re", "do_simulate_M_re", "do_simulate_mu_prior_re", "do_simulate_mu_re", "do_simulate_N_re",
          #           "do_simulate_q_prior_re", "do_simulate_q_re", "do_simulate_sel_re")
          sim_input$data[temp] <- rep(list(0), length(temp))
          #sim_input$data[temp] <- lapply(temp, function(x) sim_input$data[[x]][] <- 0)
        }
        if(!is.null(map_change)) sim_input$map[names(map_change)] <- map_change
        sim_mod <- fit_wham(sim_input, do.fit = FALSE, MakeADFun.silent = FALSE)
        set.seed(seeds[i])
        sim_input$data <- sim_mod$simulate(complete=TRUE)
        sim_input$random <- fit$input$random #set random correctly for estimation
        x <- try(fit_wham(sim_input, do.sdrep = FALSE, do.retro = FALSE, do.osa = FALSE, MakeADFun.silent = FALSE))
        out <- list(obj = NA, 
                    par = rep(NA,length(sim_mod$par)), 
                    grad = rep(NA, length(sim_mod$par)), 
                    SSB = matrix(NA,NROW(sim_mod$rep$SSB),NCOL(sim_mod$rep$SSB)), 
                    F = rep(NA,length(sim_mod$rep$FAA_tot)), 
                    NAA = array(NA, dim = dim(sim_mod$rep$NAA)))
        if(!is.null(x$opt)){
          out$obj <- x$opt$obj
          out$par <- x$opt$par
          out$grad <- x$final_gradient
          out$SSB <- x$rep$SSB
          out$F <- x$rep$FAA_tot
          out$NAA <- x$rep$NAA
        }
        out$seed <- seeds[i]
        if(!is.null(res_dir)){
          if(save_inputs) saveRDS(sim_input, file.path(res_dir, paste0(sim_type, "_input_", i, ".RDS")))
          saveRDS(out, file.path(res_dir, paste0(sim_type, "_", i, ".RDS")))
        }
        return(out)
      })
      snowfall::sfStop()
    } else stop("To do self test fits in parallel, install the snowfall and parallel packages. Otherwise, set do_parallel = FALSE.")
  } else{
    if(!(is_snowfall & is_parallel)) message("If snowfall and parallel packages are installed, self test can be fit in parallel. \n")
    sim_res <- list()
    for(i in 1:length(which_seeds)){
      fit <- readRDS(fit_RDS)
      sim_input <- fit$input
      sim_input$par <- fit$parList
      sim_input$data$do_SPR_BRPs[] <- 0
      sim_input$random <- NULL # so fit_wham doesn't try to do inner optimization
      if(conditional){
        temp <- grep(glob2rx("do_simulate_*_re"), names(sim_input$data), value = TRUE)
        # temp <- c("do_simulate_Ecov_re", "do_simulate_L_re", "do_simulate_M_re", "do_simulate_mu_prior_re", "do_simulate_mu_re", "do_simulate_N_re",
        #           "do_simulate_q_prior_re", "do_simulate_q_re", "do_simulate_sel_re")
        sim_input$data[temp] <- rep(list(0), length(temp))
        # sim_input$data[temp] <- lapply(temp, function(x) sim_input$data[[x]][] <- 0)
      }
      if(!is.null(map_change)) sim_input$map[names(map_change)] <- map_change
      sim_mod <- fit_wham(sim_input, do.fit = FALSE, MakeADFun.silent = FALSE)
      set.seed(seeds[i])
      sim_input$data <- sim_mod$simulate(complete=TRUE)
      sim_input$random <- fit$input$random #set random correctly for estimation
      x <- try(fit_wham(sim_input, do.sdrep = FALSE, do.retro = FALSE, do.osa = FALSE, MakeADFun.silent = FALSE))
      out <- list(obj = NA, 
                  par = rep(NA,length(sim_mod$par)), 
                  grad = rep(NA, length(sim_mod$par)), 
                  SSB = matrix(NA,NROW(sim_mod$rep$SSB),NCOL(sim_mod$rep$SSB)), 
                  F = rep(NA,length(sim_mod$rep$FAA_tot)), 
                  NAA = array(NA, dim = dim(sim_mod$rep$NAA)))
      if(!(is.character(x) | is.null(x$opt))){
        out$obj <- x$opt$obj
        out$par <- x$opt$par
        out$grad <- x$final_gradient
        out$SSB <- x$rep$SSB
        out$F <- x$rep$FAA_tot
        out$NAA <- x$rep$NAA
      }
      out$seed <- seeds[i]
      sim_res[[i]] <- out
      if(!is.null(res_dir)){
        if(save_inputs) saveRDS(sim_input, file.path(res_dir, paste0(sim_type, "_input_", seeds, ".RDS")))
        saveRDS(out, file.path(res_dir, paste0(sim_type, "_", seeds, ".RDS")))
      }
    }
  }
  return(list(self_test_results = sim_res, seeds = seeds))
}

#set seed
i <- sim_idx+1

#run self_test function 

MODEL_NAME <- "scup_combined_LAA1" 

cat(paste0("Starting ", MODEL_NAME, " | Task ID: ", sim_idx, "\n"))

output_dir <- paste0("results_", MODEL_NAME)
if(!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

self_test_res <- self_test(fit_RDS = file.path("~/Desktop/WHAMdiscards/bluefish_growth2/bluefish_combined_VBgrowth1/bluefish_combined_VBgrowth1.rds"), 
                           n = 1, seeds = i, res_dir = output_dir,
                           do_parallel = FALSE, conditional = F)

cat(paste0("Finished ", MODEL_NAME, " Task ID: ", sim_idx, ". Saved to ", output_file, "\n"))

