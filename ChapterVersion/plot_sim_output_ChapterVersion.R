
# code for plotting and visualizing simulation output from WHAM modified self_test function methodology 

library(dplyr)
library(ggplot2)
library(tidyverse)
library("wham", lib.loc = "~/Desktop/WHAM/WHAMgrowth")

nsim <- 100
nyears <- 40 #40 for bluefish, 41 for scup

# function for splicing together runs 
read_sim <- function(dir_path) {
  ids <- 1:100
  files <- file.path(dir_path, paste0("sim_", ids, ".rds"))
  existing_files <- Filter(file.exists, files)
  sims_raw <- lapply(existing_files, readRDS)
  sims_clean <- lapply(sims_raw, function(x) {
    list(
      obj  = x$obj,
      par  = x$par,
      grad = x$grad,
      SSB  = x$SSB,
      F    = x$F,
      NAA  = x$NAA
    )
  })
  seeds <- sapply(sims_raw, function(x) x$seed)
  list(
    sims = sims_clean,
    seeds = seeds
  )
}

# function for splicing together input data sets
read_sim_inputs <- function(dir_path) {
  ids <- 1:100
  files <- file.path(dir_path, paste0("sim_input_", ids, ".rds"))
  existing_files <- Filter(file.exists, files)
  sims_raw <- lapply(existing_files, readRDS)
  seeds <- sapply(sims_raw, function(x) x$seed)
  list(
    sims = sims_raw,
    seeds = seeds
  )
}

#for conditional = FALSE
sim <- read_sim("~/Desktop/WHAMdiscards/ChapterVersion/SimTrial1/bluefish_split_LAA2_2") #change wd as needed

#for data 
sim_input <- read_sim_inputs("~/Desktop/WHAMdiscards/ChapterVersion/SimTrial1/bluefish_split_LAA2_2") #change wd as needed

fit_asap <- readRDS("~/Desktop/WHAMdiscards/ChapterVersion/bluefish/bluefish_output/bluefish_split_LAA2_2.rds")
# recover truth 

#original fitted model values 
true_f = fit_asap$rep$FAA_tot[,1]
true_ssb = sapply(sim_input$sims, function(x) x$data$SSB)
true_rec = sapply(sim_input$sims, function(x) x$data$NAA[,1])

#estimated values 
est_ssb = sapply(sim$sims, function(x) return(x$SSB))
est_f = sapply(sim$sims, function(x) return(x$F[,1]))
est_rec = sapply(sim$sims, function(x) x$NAA[,1])

# filter out failed sims

# for scup_split_LAA1_2_2025 
## est_f <- est_f[, -c(55)] 
## est_ssb <- est_ssb[, -c(55)] 
## true_ssb <- true_ssb[, -c(55)] 
## est_rec <- est_rec[, -c(55)] 
## true_rec <- true_rec[, -c(55)]

# for scup_split_LAA2_2_2025 
## est_f <- est_f[, -c(55)] 
## est_ssb <- est_ssb[, -c(55)] 
## true_ssb <- true_ssb[, -c(55)] 
## est_rec <- est_rec[, -c(55)] 
## true_rec <- true_rec[, -c(55)]

# for scup_combined_LAA1_2_2025 
## est_f <- est_f[, -c(17,40,55,66,74,88)] 
## est_ssb <- est_ssb[, -c(17,40,55,66,74,88)] 
## true_ssb <- true_ssb[, -c(17,40,55,66,74,88)] 
## est_rec <- est_rec[, -c(17,40,55,66,74,88)] 
## true_rec <- true_rec[, -c(17,40,55,66,74,88)]

# for bluefish_combined_LAA1
## est_f <- est_f[, -c(70)] 
## est_ssb <- est_ssb[, -c(70)] 
## true_ssb <- true_ssb[, -c(70)] 
## est_rec <- est_rec[, -c(70)] 
## true_rec <- true_rec[, -c(70)]

# for bluefish_split_LAA2
## est_f <- est_f[, -c(69)] 
## est_ssb <- est_ssb[, -c(69)] 
## true_ssb <- true_ssb[, -c(69)] 
## est_rec <- est_rec[, -c(69)] 
## true_rec <- true_rec[, -c(69)]

# for bluefish_split_LAA2_2
## est_f <- est_f[, -c(88)] 
## est_ssb <- est_ssb[, -c(88)] 
## true_ssb <- true_ssb[, -c(88)] 
## est_rec <- est_rec[, -c(88)] 
## true_rec <- true_rec[, -c(88)]

#calculate relative error 
SSB_rel_resid = est_ssb/true_ssb - 1
F_rel_resid = est_f/true_f - 1
Rec_rel_resid = est_rec/true_rec - 1

resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim)
resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim)
resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim)

#plot ssb test
plot(fit_asap$years, apply(SSB_rel_resid,1,mean), ylim = c(-0.2,0.2),
     ylab = "Estimated Relative Bias SSB", xlab = "Year")
lines(fit_asap$years, resid_cis_SSB[,1])
lines(fit_asap$years, resid_cis_SSB[,2])
abline(h = 0, lty = 2)

#plot f test
plot(fit_asap$years, apply(F_rel_resid,1,mean), ylim = c(-0.2,0.2), 
     ylab = "Estimated Relative Bias F", xlab = "Year")
lines(fit_asap$years, resid_cis_F[,1])
lines(fit_asap$years, resid_cis_F[,2])
abline(h = 0, lty = 2)

#plot rec test 
plot(fit_asap$years, apply(Rec_rel_resid,1,mean), ylim = c(-0.2,0.2), 
     ylab = "Estimated Relative Bias Recruitment", xlab = "Year")
lines(fit_asap$years, resid_cis_rec[,1])
lines(fit_asap$years, resid_cis_rec[,2])
abline(h = 0, lty = 2)

### ones with bad sims 
#scup_split_LAA1_2_2025
#scup_split_LAA2_2_2025
#scup_combined_LAA1_2_2025
#bluefish_combined_LAA1
#bluefish_combined_LAA2
#bluefish_split_LAA1
#bluefish_split_LAA2
#bluefish_split_LAA2_2

# convenience function for rapid plotting 

#scup models 
model_names <- c(
  "scup_split_agestructured_2025",
  "scup_combined_agestructured_2025",
  "scup_combined_VBgrowth1_2025",
  "scup_combined_VBgrowth2_2025",
  "scup_combined_Richards1_2025",
  "scup_combined_Richards2_2025",
  "scup_combined_LAA1_2025",
  "scup_combined_LAA1_2_2025",
  "scup_combined_LAA2_2025",
  "scup_combined_LAA2_2_2025",
  "scup_split_VBgrowth1_2025",
  "scup_split_VBgrowth2_2025",
  "scup_split_Richards1_2025",
  "scup_split_Richards2_2025",
  "scup_split_LAA1_2025",
  "scup_split_LAA1_2_2025",
  "scup_split_LAA2_2025",
  "scup_split_LAA2_2_2025"
)

#bluefish models 
model_names <- c(
  "bluefish_combined_agestructured",
  "bluefish_combined_VBgrowth1",
  "bluefish_combined_VBgrowth2",
  "bluefish_combined_Richards1",
  "bluefish_combined_Richards2",
  "bluefish_combined_LAA1",
  "bluefish_combined_LAA1_2",
  "bluefish_combined_LAA2",
  "bluefish_combined_LAA2_2",
  "bluefish_split_agestructured",
  "bluefish_split_VBgrowth1",
  "bluefish_split_VBgrowth2",
  "bluefish_split_Richards1",
  "bluefish_split_Richards2",
  "bluefish_split_LAA1",
  "bluefish_split_LAA1_2",
  "bluefish_split_LAA2",
  "bluefish_split_LAA2_2"
)

#setwd 
setwd("~/Desktop/WHAMdiscards/ChapterVersion/SimTrial1/")

# Base directories (update if needed)
sim_base_dir <- "~/Desktop/WHAMdiscards/ChapterVersion/SimTrial1/"
rds_base_dir <- "~/Desktop/WHAMdiscards/ChapterVersion/bluefish/bluefish_output/"

# Main loop over all models <- form list 
results_list <- setNames(lapply(model_names, function(mod) {
  
  sim       <- read_sim(paste0(sim_base_dir, mod))
  sim_input <- read_sim_inputs(paste0(sim_base_dir, mod))
  fit_asap  <- readRDS(paste0(rds_base_dir, mod, ".rds"))
  
  nyears <- length(fit_asap$years)
  nsim   <- length(sim$sims)
  
  # extract observed and predicted values 
  true_f   <- fit_asap$rep$FAA_tot[, 1]
  true_ssb <- sapply(sim_input$sims, function(x) x$data$SSB)
  true_rec <- sapply(sim_input$sims, function(x) x$data$NAA[, 1])
  
  est_ssb  <- sapply(sim$sims, function(x) x$SSB)
  est_f    <- sapply(sim$sims, function(x) x$F[, 1])
  est_rec  <- sapply(sim$sims, function(x) x$NAA[, 1])
  
  # removing problematic sims
  
  if (mod == "scup_split_LAA1_2_2025") {est_f <- est_f[, -c(55)]; est_ssb <- est_ssb[, -c(55)]; true_ssb <- true_ssb[, -c(55)]; est_rec <- est_rec[, -c(55)]; true_rec <- true_rec[, -c(55)]}
  if (mod == "scup_split_LAA2_2_2025") {est_f <- est_f[, -c(55)]; est_ssb <- est_ssb[, -c(55)]; true_ssb <- true_ssb[, -c(55)]; est_rec <- est_rec[, -c(55)]; true_rec <- true_rec[, -c(55)]}
  if (mod == "scup_combined_LAA1_2_2025") {est_f <- est_f[, -c(17,40,55,66,74,88)]; est_ssb <- est_ssb[, -c(17,40,55,66,74,88)]; true_ssb <- true_ssb[, -c(17,40,55,66,74,88)]; est_rec <- est_rec[, -c(17,40,55,66,74,88)]; true_rec <- true_rec[, -c(17,40,55,66,74,88)]}
  if (mod == "bluefish_combined_LAA1") {est_f <- est_f[, -c(70)]; est_ssb <- est_ssb[, -c(70)]; true_ssb <- true_ssb[, -c(70)]; est_rec <- est_rec[, -c(70)]; true_rec <- true_rec[, -c(70)]}
  if (mod == "bluefish_split_LAA2") {est_f <- est_f[, -c(69)]; est_ssb <- est_ssb[, -c(69)]; true_ssb <- true_ssb[, -c(69)]; est_rec <- est_rec[, -c(69)]; true_rec <- true_rec[, -c(69)]}
  if (mod == "bluefish_split_LAA2_2") {est_f <- est_f[, -c(88)]; est_ssb <- est_ssb[, -c(88)]; true_ssb <- true_ssb[, -c(88)]; est_rec <- est_rec[, -c(88)]; true_rec <- true_rec[, -c(88)]}
  
  #calculate relative error 
  SSB_rel_resid <- est_ssb / true_ssb - 1
  F_rel_resid   <- est_f / true_f - 1
  Rec_rel_resid <- est_rec / true_rec - 1
  
  # removing problematic sims
  
  if (mod == "scup_split_LAA1_2_2025") {resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1); 
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1); 
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  if (mod == "scup_split_LAA2_2_2025") {resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1); 
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1); 
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  if (mod == "scup_combined_LAA1_2_2025") {resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-6); 
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-6); 
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-6)}
  if (mod == "bluefish_combined_LAA1") {resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1); 
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1); 
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  if (mod == "bluefish_split_LAA2") {resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1); 
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1); 
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  if (mod == "bluefish_split_LAA2_2") {resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1); 
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1); 
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  
  # cis
  resid_cis_SSB <- apply(SSB_rel_resid, 1, mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim)
  resid_cis_F   <- apply(F_rel_resid, 1, mean)   + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim)
  resid_cis_rec <- apply(Rec_rel_resid, 1, mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim)
  
  # plots
  
  png(filename = paste0(mod, "_SSB_bias.png"), width = 800, height = 600)
  plot(fit_asap$years, apply(SSB_rel_resid, 1, mean), ylim = c(-0.2, 0.2), 
       ylab = "Estimated Relative Bias SSB", xlab = "Year", main = paste("SSB Bias -", mod))
  lines(fit_asap$years, resid_cis_SSB[, 1])
  lines(fit_asap$years, resid_cis_SSB[, 2])
  abline(h = 0, lty = 2)
  dev.off()
  
  png(filename = paste0(mod, "_F_bias.png"), width = 800, height = 600)
  plot(fit_asap$years, apply(F_rel_resid, 1, mean), ylim = c(-0.2, 0.2), 
       ylab = "Estimated Relative Bias F", xlab = "Year", main = paste("F Bias -", mod))
  lines(fit_asap$years, resid_cis_F[, 1])
  lines(fit_asap$years, resid_cis_F[, 2])
  abline(h = 0, lty = 2)
  dev.off()
  
  png(filename = paste0(mod, "_Recruitment_bias.png"), width = 800, height = 600)
  plot(fit_asap$years, apply(Rec_rel_resid, 1, mean), ylim = c(-0.2, 0.2), 
       ylab = "Estimated Relative Bias Recruitment", xlab = "Year", main = paste("Recruitment Bias -", mod))
  lines(fit_asap$years, resid_cis_rec[, 1])
  lines(fit_asap$years, resid_cis_rec[, 2])
  abline(h = 0, lty = 2)
  dev.off()
  
  # form list 
  return(list(
    SSB_rel_resid = SSB_rel_resid,
    F_rel_resid   = F_rel_resid,
    Rec_rel_resid = Rec_rel_resid,
    resid_cis_SSB = resid_cis_SSB,
    resid_cis_F   = resid_cis_F,
    resid_cis_rec = resid_cis_rec
  ))
}), model_names)

saveRDS(results_list, "~/Desktop/WHAMdiscards/ChapterVersion/SimTrial1/bluefish_results_list.rds")

# Main loop over all models <- form dataframe 
results_df <- do.call(rbind, lapply(model_names, function(mod) {
  
  sim       <- read_sim(paste0(sim_base_dir, mod))
  sim_input <- read_sim_inputs(paste0(sim_base_dir, mod))
  fit_asap  <- readRDS(paste0(rds_base_dir, mod, ".rds"))
  
  nyears <- length(fit_asap$years)
  nsim   <- length(sim$sims)
  
  # extract observed and predicted values 
  true_f   <- fit_asap$rep$FAA_tot[, 1]
  true_ssb <- sapply(sim_input$sims, function(x) x$data$SSB)
  true_rec <- sapply(sim_input$sims, function(x) x$data$NAA[, 1])
  
  est_ssb  <- sapply(sim$sims, function(x) x$SSB)
  est_f    <- sapply(sim$sims, function(x) x$F[, 1])
  est_rec  <- sapply(sim$sims, function(x) x$NAA[, 1])
  
  # removing problematic sims
  
  if (mod == "scup_split_LAA1_2_2025") {est_f <- est_f[, -c(55)]; est_ssb <- est_ssb[, -c(55)]; true_ssb <- true_ssb[, -c(55)]; est_rec <- est_rec[, -c(55)]; true_rec <- true_rec[, -c(55)]}
  if (mod == "scup_split_LAA2_2_2025") {est_f <- est_f[, -c(55)]; est_ssb <- est_ssb[, -c(55)]; true_ssb <- true_ssb[, -c(55)]; est_rec <- est_rec[, -c(55)]; true_rec <- true_rec[, -c(55)]}
  if (mod == "scup_combined_LAA1_2_2025") {est_f <- est_f[, -c(17,40,55,66,74,88)]; est_ssb <- est_ssb[, -c(17,40,55,66,74,88)]; true_ssb <- true_ssb[, -c(17,40,55,66,74,88)]; est_rec <- est_rec[, -c(17,40,55,66,74,88)]; true_rec <- true_rec[, -c(17,40,55,66,74,88)]}
  if (mod == "bluefish_combined_LAA1") {est_f <- est_f[, -c(70)]; est_ssb <- est_ssb[, -c(70)]; true_ssb <- true_ssb[, -c(70)]; est_rec <- est_rec[, -c(70)]; true_rec <- true_rec[, -c(70)]}
  if (mod == "bluefish_split_LAA2") {est_f <- est_f[, -c(69)]; est_ssb <- est_ssb[, -c(69)]; true_ssb <- true_ssb[, -c(69)]; est_rec <- est_rec[, -c(69)]; true_rec <- true_rec[, -c(69)]}
  if (mod == "bluefish_split_LAA2_2") {est_f <- est_f[, -c(88)]; est_ssb <- est_ssb[, -c(88)]; true_ssb <- true_ssb[, -c(88)]; est_rec <- est_rec[, -c(88)]; true_rec <- true_rec[, -c(88)]}
  
  #calculate relative error 
  SSB_rel_resid <- est_ssb / true_ssb - 1
  F_rel_resid   <- est_f / true_f - 1
  Rec_rel_resid <- est_rec / true_rec - 1
  
  # removing problematic sims
  
  if (mod == "scup_split_LAA1_2_2025") {resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1); 
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1); 
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  if (mod == "scup_split_LAA2_2_2025") {resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1); 
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1); 
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  if (mod == "scup_combined_LAA1_2_2025") {resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-6); 
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-6); 
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-6)}
  if (mod == "bluefish_combined_LAA1") {resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1); 
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1); 
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  if (mod == "bluefish_split_LAA2") {resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1); 
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1); 
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  if (mod == "bluefish_split_LAA2_2") {resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1); 
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1); 
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}

  # cis
  resid_cis_SSB <- apply(SSB_rel_resid, 1, mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim)
  resid_cis_F   <- apply(F_rel_resid, 1, mean)   + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim)
  resid_cis_rec <- apply(Rec_rel_resid, 1, mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim)
  
  # plots
  
  png(filename = paste0(mod, "_SSB_bias.png"), width = 800, height = 600)
  plot(fit_asap$years, apply(SSB_rel_resid, 1, mean), ylim = c(-0.2, 0.2), 
       ylab = "Estimated Relative Bias SSB", xlab = "Year", main = paste("SSB Bias -", mod))
  lines(fit_asap$years, resid_cis_SSB[, 1])
  lines(fit_asap$years, resid_cis_SSB[, 2])
  abline(h = 0, lty = 2)
  dev.off()
  
  png(filename = paste0(mod, "_F_bias.png"), width = 800, height = 600)
  plot(fit_asap$years, apply(F_rel_resid, 1, mean), ylim = c(-0.2, 0.2), 
       ylab = "Estimated Relative Bias F", xlab = "Year", main = paste("F Bias -", mod))
  lines(fit_asap$years, resid_cis_F[, 1])
  lines(fit_asap$years, resid_cis_F[, 2])
  abline(h = 0, lty = 2)
  dev.off()
  
  png(filename = paste0(mod, "_Recruitment_bias.png"), width = 800, height = 600)
  plot(fit_asap$years, apply(Rec_rel_resid, 1, mean), ylim = c(-0.2, 0.2), 
       ylab = "Estimated Relative Bias Recruitment", xlab = "Year", main = paste("Recruitment Bias -", mod))
  lines(fit_asap$years, resid_cis_rec[, 1])
  lines(fit_asap$years, resid_cis_rec[, 2])
  abline(h = 0, lty = 2)
  dev.off()
  
  # form data frame 
  data.frame(
    model      = mod,
    metric     = rep(c("SSB", "F", "Recruitment"), each = nyears),
    # year       = rep(years, times = 3),
    mean_bias  = c(
      apply(SSB_rel_resid, 1, mean),
      apply(F_rel_resid, 1, mean),
      apply(Rec_rel_resid, 1, mean)
    ),
    ci_lower   = c(resid_cis_SSB[, 1], resid_cis_F[, 1], resid_cis_rec[, 1]),
    ci_upper   = c(resid_cis_SSB[, 2], resid_cis_F[, 2], resid_cis_rec[, 2]),
    stringsAsFactors = FALSE
  )
}))

saveRDS(results_df, "~/Desktop/WHAMdiscards/ChapterVersion/SimTrial1/bluefish_results_df.rds")

## plots

### all bluefish

bluefish_models <- readRDS("~/Desktop/WHAMdiscards/ChapterVersion/SimTrial1/bluefish_results_df.rds")

bluefish_models_SSB <- bluefish_models %>% filter(metric == "SSB")
bluefish_models_F <- bluefish_models %>% filter(metric == "F")
bluefish_models_Rec <- bluefish_models %>% filter(metric == "Recruitment") 

bluefish_models_names <- c(unique(bluefish_models$model[grep("bluefish", bluefish_models$model, ignore.case = TRUE)]))

combined_models <- unique(bluefish_models_names[grep("combined", bluefish_models_names, ignore.case = TRUE)]) 
split_models   <- unique(bluefish_models_names[grep("split", bluefish_models_names, ignore.case = TRUE)])

sep_xintercept <- length(combined_models) + 0.5

model_colors <- c(
  setNames(rep("white", length(combined_models)), combined_models),
  setNames(rep("gray", length(split_models)), split_models)
)

custom_x_labels <- c(
  "bluefish_split_agestructured" = "Age structured",
  "bluefish_split_VBgrowth1" = "VB growth 1",
  "bluefish_split_VBgrowth2" = "VB growth 2",
  "bluefish_split_Richards1" = "Richards 1",
  "bluefish_split_Richards2" = "Richards 2", 
  "bluefish_split_LAA1" = "Nonpar. LAA 1",
  "bluefish_split_LAA1_2" = "Nonpar. LAA 1_2",
  "bluefish_split_LAA2" = "Nonpar. LAA 2",
  "bluefish_split_LAA2_2" = "Nonpar. LAA 2_2",
  "bluefish_combined_agestructured" = "Age structured",
  "bluefish_combined_VBgrowth1" = "VB growth 1",
  "bluefish_combined_VBgrowth2" = "VB growth 2",
  "bluefish_combined_Richards1" = "Richards 1",
  "bluefish_combined_Richards2" = "Richards 2", 
  "bluefish_combined_LAA1" = "Nonpar. LAA 1",
  "bluefish_combined_LAA1_2" = "Nonpar. LAA 1_2",
  "bluefish_combined_LAA2" = "Nonpar. LAA 2",
  "bluefish_combined_LAA2_2" = "Nonpar. LAA 2_2"
)

#  boxplot relative error ssb

ggplot(bluefish_models_SSB, aes(x = model, y = mean_bias, fill = model)) +
  geom_boxplot(alpha = 0.7, outlier.size = 1.5) +
  scale_fill_manual(values = model_colors) +
  scale_x_discrete(labels = custom_x_labels) +
  geom_vline(xintercept = sep_xintercept, linetype = "dashed", color = "gray30", linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray30", linewidth = 0.8) + 
  annotate("text", x = length(combined_models) / 2 + 0.5, y = max(bluefish_models_SSB$mean_bias, na.rm = TRUE), 
           label = "Combined Models", fontface = "bold", vjust = -0.5) +
  annotate("text", x = length(combined_models) + (length(split_models) / 2) + 0.5, y = max(bluefish_models_SSB$mean_bias, na.rm = TRUE), 
           label = "Split Models", fontface = "bold", vjust = -0.5) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) + 
  labs(
    title = "Relative SSB Error Across Years: Bluefish",
    x = "Model Name",
    y = "Relative Residuals"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none" 
  )

#  boxplot relative error F

ggplot(bluefish_models_F, aes(x = model, y = mean_bias, fill = model)) +
  geom_boxplot(alpha = 0.7, outlier.size = 1.5) +
  scale_fill_manual(values = model_colors) +
  scale_x_discrete(labels = custom_x_labels) +
  geom_vline(xintercept = sep_xintercept, linetype = "dashed", color = "gray30", linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray30", linewidth = 0.8) + 
  annotate("text", x = length(combined_models) / 2 + 0.5, y = max(bluefish_models_F$mean_bias, na.rm = TRUE), 
           label = "Combined Models", fontface = "bold", vjust = -0.5) +
  annotate("text", x = length(combined_models) + (length(split_models) / 2) + 0.5, y = max(bluefish_models_F$mean_bias, na.rm = TRUE), 
           label = "Split Models", fontface = "bold", vjust = -0.5) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) + 
  #ylim(-0.2,1)+
  labs(
    title = "Relative F Error Across Years: Bluefish",
    x = "Model Name",
    y = "Relative Residuals"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none" 
  )

#  boxplot relative error recruitment 

ggplot(bluefish_models_Rec, aes(x = model, y = mean_bias, fill = model)) +
  geom_boxplot(alpha = 0.7, outlier.size = 1.5) +
  scale_fill_manual(values = model_colors) +
  scale_x_discrete(labels = custom_x_labels) +
  geom_vline(xintercept = sep_xintercept, linetype = "dashed", color = "gray30", linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray30", linewidth = 0.8) + 
  annotate("text", x = length(combined_models) / 2 + 0.5, y = max(bluefish_models_Rec$mean_bias, na.rm = TRUE), 
           label = "Combined Models", fontface = "bold", vjust = -0.5) +
  annotate("text", x = length(combined_models) + (length(split_models) / 2) + 0.5, y = max(bluefish_models_Rec$mean_bias, na.rm = TRUE), 
           label = "Split Models", fontface = "bold", vjust = -0.5) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) + 
  labs(
    title = "Relative Recruitment Error Across Years: Bluefish",
    x = "Model Name",
    y = "Relative Residuals"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none" 
  )

### all scup

scup_models <- readRDS("~/Desktop/WHAMdiscards/ChapterVersion/SimTrial1/scup_results_df.rds")

scup_models_SSB <- scup_models %>% filter(metric == "SSB")
scup_models_F <- scup_models %>% filter(metric == "F")
scup_models_Rec <- scup_models %>% filter(metric == "Recruitment") 

scup_models_names <- c(unique(scup_models$model[grep("scup", scup_models$model, ignore.case = TRUE)]))

combined_models <- unique(scup_models_names[grep("combined", scup_models_names, ignore.case = TRUE)]) 
split_models   <- unique(scup_models_names[grep("split", scup_models_names, ignore.case = TRUE)])

sep_xintercept <- length(combined_models) + 0.5

model_colors <- c(
  setNames(rep("white", length(combined_models)), combined_models),
  setNames(rep("gray", length(split_models)), split_models)
)

custom_x_labels <- c(
  "scup_split_agestructured_2025" = "Age structured",
  "scup_split_VBgrowth1_2025" = "VB growth 1",
  "scup_split_VBgrowth2_2025" = "VB growth 2",
  "scup_split_Richards1_2025" = "Richards 1",
  "scup_split_Richards2_2025" = "Richards 2", 
  "scup_split_Richards2_2_2025" = "Richards 2_2", 
  "scup_split_LAA1_2025" = "Nonpar. LAA 1",
  "scup_split_LAA1_2_2025" = "Nonpar. LAA 1_2",
  "scup_split_LAA2_2025" = "Nonpar. LAA 2",
  "scup_split_LAA2_2_2025" = "Nonpar. LAA 2_2",
  "scup_combined_agestructured_2025" = "Age structured",
  "scup_combined_VBgrowth1_2025" = "VB growth 1",
  "scup_combined_VBgrowth2_2025" = "VB growth 2",
  "scup_combined_Richards1_2025" = "Richards 1",
  "scup_combined_Richards2_2025" = "Richards 2", 
  "scup_combined_LAA1_2025" = "Nonpar. LAA 1",
  "scup_combined_LAA1_2_2025" = "Nonpar. LAA 1_2",
  "scup_combined_LAA2_2025" = "Nonpar. LAA 2",
  "scup_combined_LAA2_2_2025" = "Nonpar. LAA 2_2"
)

# boxplot relative error SSB

ggplot(scup_models_SSB, aes(x = model, y = mean_bias, fill = model)) +
  geom_boxplot(alpha = 0.7, outlier.size = 1.5) +
  scale_fill_manual(values = model_colors) +
  scale_x_discrete(labels = custom_x_labels) +
  geom_vline(xintercept = sep_xintercept, linetype = "dashed", color = "gray30", linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray30", linewidth = 0.8) + 
  annotate("text", x = length(combined_models) / 2 + 0.5, y = max(scup_models_SSB$mean_bias, na.rm = TRUE), 
           label = "Combined Models", fontface = "bold", vjust = -0.5) +
  annotate("text", x = length(combined_models) + (length(split_models) / 2) + 0.5, y = max(scup_models_SSB$mean_bias, na.rm = TRUE), 
           label = "Split Models", fontface = "bold", vjust = -0.5) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) + 
  labs(
    title = "Relative SSB Error Across Years: Scup",
    x = "Model Name",
    y = "Relative Residuals"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none" 
  )

# boxplot relative error F

ggplot(scup_models_F, aes(x = model, y = mean_bias, fill = model)) +
  geom_boxplot(alpha = 0.7, outlier.size = 1.5) +
  scale_fill_manual(values = model_colors) +
  scale_x_discrete(labels = custom_x_labels) +
  geom_vline(xintercept = sep_xintercept, linetype = "dashed", color = "gray30", linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray30", linewidth = 0.8) + 
  annotate("text", x = length(combined_models) / 2 + 0.5, y = max(scup_models_F$mean_bias, na.rm = TRUE), 
           label = "Combined Models", fontface = "bold", vjust = -0.5) +
  annotate("text", x = length(combined_models) + (length(split_models) / 2) + 0.5, y = max(scup_models_F$mean_bias, na.rm = TRUE), 
           label = "Split Models", fontface = "bold", vjust = -0.5) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) + 
  #ylim(-0.2,1)+
  labs(
    title = "Relative F Error Across Years: Scup",
    x = "Model Name",
    y = "Relative Residuals"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none" 
  )

#  boxplot relative error recruitment 

ggplot(scup_models_Rec, aes(x = model, y = mean_bias, fill = model)) +
  geom_boxplot(alpha = 0.7, outlier.size = 1.5) +
  scale_fill_manual(values = model_colors) +
  scale_x_discrete(labels = custom_x_labels) +
  geom_vline(xintercept = sep_xintercept, linetype = "dashed", color = "gray30", linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray30", linewidth = 0.8) + 
  annotate("text", x = length(combined_models) / 2 + 0.5, y = max(scup_models_Rec$mean_bias, na.rm = TRUE), 
           label = "Combined Models", fontface = "bold", vjust = -0.5) +
  annotate("text", x = length(combined_models) + (length(split_models) / 2) + 0.5, y = max(scup_models_Rec$mean_bias, na.rm = TRUE), 
           label = "Split Models", fontface = "bold", vjust = -0.5) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) + 
  labs(
    title = "Relative Recruitment Error Across Years: Scup",
    x = "Model Name",
    y = "Relative Residuals"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none" 
  )

## combined only 

combined_scup_models <- scup_models %>% 
  filter(str_detect(model, regex("combined", ignore_case = TRUE)))
combined_bluefish_models <- bluefish_models %>% 
  filter(str_detect(model, regex("combined", ignore_case = TRUE)))

combined_models <- rbind(combined_scup_models, combined_bluefish_models)

combined_models_SSB <- combined_models %>% filter(metric == "SSB")
combined_models_F <- combined_models %>% filter(metric == "F")
combined_models_Recruitment <- combined_models %>% filter(metric == "Recruitment")

bluefish_models_name <- unique(combined_models_SSB$model[grep("bluefish", combined_models_SSB$model, ignore.case = TRUE)]) 
scup_models_names     <- unique(combined_models_SSB$model[grep("scup", combined_models_SSB$model, ignore.case = TRUE)])

sep_xintercept <- length(scup_models_names) + 0.5

model_colors <- c(
  setNames(rep("steelblue", length(bluefish_models_name)), bluefish_models_name),
  setNames(rep("gold", length(scup_models_names)), scup_models_names)
)

custom_x_labels <- c(
  "bluefish_combined_agestructured" = "Age structured",
  "bluefish_combined_VBgrowth1" = "VB growth 1",
  "bluefish_combined_VBgrowth2" = "VB growth 2",
  "bluefish_combined_Richards1" = "Richards 1",
  "bluefish_combined_Richards2" = "Richards 2", 
  "bluefish_combined_LAA1" = "Nonpar. LAA 1",
  "bluefish_combined_LAA1_2" = "Nonpar. LAA 1_2",
  "bluefish_combined_LAA2" = "Nonpar. LAA 2",
  "bluefish_combined_LAA2_2" = "Nonpar. LAA 2_2",
  "scup_combined_agestructured_2025" = "Age structured",
  "scup_combined_VBgrowth1_2025" = "VB growth 1",
  "scup_combined_VBgrowth2_2025" = "VB growth 2",
  "scup_combined_Richards1_2025" = "Richards 1",
  "scup_combined_Richards2_2025" = "Richards 2", 
  "scup_combined_LAA1_2025" = "Nonpar. LAA 1",
  "scup_combined_LAA1_2_2025" = "Nonpar. LAA 1_2",
  "scup_combined_LAA2_2025" = "Nonpar. LAA 2",
  "scup_combined_LAA2_2_2025" = "Nonpar. LAA 2_2"
)

# boxplot relative error SSB

ggplot(combined_models_SSB, aes(x = model, y = mean_bias, fill = model)) +
  geom_boxplot(alpha = 0.7, outlier.size = 1.5) +
  scale_fill_manual(values = model_colors) +
  scale_x_discrete(labels = custom_x_labels) +
  geom_vline(xintercept = sep_xintercept, linetype = "dashed", color = "gray30", linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray30", linewidth = 0.8) + 
  annotate("text", x = length(bluefish_models_name) / 2 + 0.5, y = max(combined_models_SSB$mean_bias, na.rm = TRUE), 
           label = "Bluefish Models", fontface = "bold", vjust = -0.5) +
  annotate("text", x = length(bluefish_models_name) + (length(scup_models_names) / 2) + 0.5, y = max(combined_models_SSB$mean_bias, na.rm = TRUE), 
           label = "Scup Models", fontface = "bold", vjust = -0.5) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) + 
  labs(
    title = "Relative SSB Error Across Years: Combined Fleets",
    x = "Model Name",
    y = "Relative Residuals"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none" 
  )


# boxplot relative error F

ggplot(combined_models_F, aes(x = model, y = mean_bias, fill = model)) +
  geom_boxplot(alpha = 0.7, outlier.size = 1.5) +
  scale_fill_manual(values = model_colors) +
  scale_x_discrete(labels = custom_x_labels) +
  geom_vline(xintercept = sep_xintercept, linetype = "dashed", color = "gray30", linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray30", linewidth = 0.8) + 
  annotate("text", x = length(bluefish_models_name) / 2 + 0.5, y = max(combined_models_F$mean_bias, na.rm = TRUE), 
           label = "Bluefish Models", fontface = "bold", vjust = -0.5) +
  annotate("text", x = length(bluefish_models_name) + (length(scup_models_names) / 2) + 0.5, y = max(combined_models_F$mean_bias, na.rm = TRUE), 
           label = "Scup Models", fontface = "bold", vjust = -0.5) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) + 
  labs(
    title = "Relative F Error Across Years: Combined Fleets",
    x = "Model Name",
    y = "Relative Residuals"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none" 
  )

#  boxplot relative error recruitment 

ggplot(combined_models_Recruitment, aes(x = model, y = mean_bias, fill = model)) +
  geom_boxplot(alpha = 0.7, outlier.size = 1.5) +
  scale_fill_manual(values = model_colors) +
  scale_x_discrete(labels = custom_x_labels) +
  geom_vline(xintercept = sep_xintercept, linetype = "dashed", color = "gray30", linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray30", linewidth = 0.8) + 
  annotate("text", x = length(bluefish_models_name) / 2 + 0.5, y = max(combined_models_Recruitment$mean_bias, na.rm = TRUE), 
           label = "Bluefish Models", fontface = "bold", vjust = -0.5) +
  annotate("text", x = length(bluefish_models_name) + (length(scup_models_names) / 2) + 0.5, y = max(combined_models_Recruitment$mean_bias, na.rm = TRUE), 
           label = "Scup Models", fontface = "bold", vjust = -0.5) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) + 
  labs(
    title = "Relative Rec Error Across Years: Combined Fleets",
    x = "Model Name",
    y = "Relative Residuals"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none" 
  )

## split only 

split_scup_models <- scup_models %>% 
  filter(str_detect(model, regex("split", ignore_case = TRUE)))
split_bluefish_models <- bluefish_models %>% 
  filter(str_detect(model, regex("split", ignore_case = TRUE)))

split_models <- rbind(split_scup_models, split_bluefish_models)

split_models_SSB <- split_models %>% filter(metric == "SSB")
split_models_F <- split_models %>% filter(metric == "F")
split_models_Recruitment <- split_models %>% filter(metric == "Recruitment")

bluefish_models_name <- unique(split_models_SSB$model[grep("bluefish", split_models_SSB$model, ignore.case = TRUE)]) 
scup_models_names     <- unique(split_models_SSB$model[grep("scup", split_models_SSB$model, ignore.case = TRUE)])

sep_xintercept <- length(scup_models_names) + 0.5

model_colors <- c(
  setNames(rep("steelblue", length(bluefish_models_name)), bluefish_models_name),
  setNames(rep("gold", length(scup_models_names)), scup_models_names)
)

custom_x_labels <- c(
  "bluefish_split_agestructured" = "Age structured",
  "bluefish_split_VBgrowth1" = "VB growth 1",
  "bluefish_split_VBgrowth2" = "VB growth 2",
  "bluefish_split_Richards1" = "Richards 1",
  "bluefish_split_Richards2" = "Richards 2", 
  "bluefish_split_LAA1" = "Nonpar. LAA 1",
  "bluefish_split_LAA1_2" = "Nonpar. LAA 1_2",
  "bluefish_split_LAA2" = "Nonpar. LAA 2",
  "bluefish_split_LAA2_2" = "Nonpar. LAA 2_2",
  "scup_split_agestructured_2025" = "Age structured",
  "scup_split_VBgrowth1_2025" = "VB growth 1",
  "scup_split_VBgrowth2_2025" = "VB growth 2",
  "scup_split_Richards1_2025" = "Richards 1",
  "scup_split_Richards2_2025" = "Richards 2", 
  "scup_split_LAA1_2025" = "Nonpar. LAA 1",
  "scup_split_LAA1_2_2025" = "Nonpar. LAA 1_2",
  "scup_split_LAA2_2025" = "Nonpar. LAA 2",
  "scup_split_LAA2_2_2025" = "Nonpar. LAA 2_2"
)

# boxplot relative error SSB

ggplot(split_models_SSB, aes(x = model, y = mean_bias, fill = model)) +
  geom_boxplot(alpha = 0.7, outlier.size = 1.5) +
  scale_fill_manual(values = model_colors) +
  scale_x_discrete(labels = custom_x_labels) +
  geom_vline(xintercept = sep_xintercept, linetype = "dashed", color = "gray30", linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray30", linewidth = 0.8) + 
  annotate("text", x = length(bluefish_models_name) / 2 + 0.5, y = max(split_models_SSB$mean_bias, na.rm = TRUE), 
           label = "Bluefish Models", fontface = "bold", vjust = -0.5) +
  annotate("text", x = length(bluefish_models_name) + (length(scup_models_names) / 2) + 0.5, y = max(split_models_SSB$mean_bias, na.rm = TRUE), 
           label = "Scup Models", fontface = "bold", vjust = -0.5) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) + 
  labs(
    title = "Relative SSB Error Across Years: Split Fleets",
    x = "Model Name",
    y = "Relative Residuals"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none" 
  )


# boxplot relative error F

ggplot(split_models_F, aes(x = model, y = mean_bias, fill = model)) +
  geom_boxplot(alpha = 0.7, outlier.size = 1.5) +
  scale_fill_manual(values = model_colors) +
  scale_x_discrete(labels = custom_x_labels) +
  geom_vline(xintercept = sep_xintercept, linetype = "dashed", color = "gray30", linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray30", linewidth = 0.8) + 
  annotate("text", x = length(bluefish_models_name) / 2 + 0.5, y = max(split_models_F$mean_bias, na.rm = TRUE), 
           label = "Bluefish Models", fontface = "bold", vjust = -0.5) +
  annotate("text", x = length(bluefish_models_name) + (length(scup_models_names) / 2) + 0.5, y = max(split_models_F$mean_bias, na.rm = TRUE), 
           label = "Scup Models", fontface = "bold", vjust = -0.5) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) + 
  labs(
    title = "Relative F Error Across Years: Split Fleets",
    x = "Model Name",
    y = "Relative Residuals"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none" 
  )

#  boxplot relative error recruitment 

ggplot(split_models_Recruitment, aes(x = model, y = mean_bias, fill = model)) +
  geom_boxplot(alpha = 0.7, outlier.size = 1.5) +
  scale_fill_manual(values = model_colors) +
  scale_x_discrete(labels = custom_x_labels) +
  geom_vline(xintercept = sep_xintercept, linetype = "dashed", color = "gray30", linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray30", linewidth = 0.8) + 
  annotate("text", x = length(bluefish_models_name) / 2 + 0.5, y = max(split_models_Recruitment$mean_bias, na.rm = TRUE), 
           label = "Bluefish Models", fontface = "bold", vjust = -0.5) +
  annotate("text", x = length(bluefish_models_name) + (length(scup_models_names) / 2) + 0.5, y = max(split_models_Recruitment$mean_bias, na.rm = TRUE), 
           label = "Scup Models", fontface = "bold", vjust = -0.5) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) + 
  labs(
    title = "Relative Rec Error Across Years: Split Fleets",
    x = "Model Name",
    y = "Relative Residuals"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none" 
  )


