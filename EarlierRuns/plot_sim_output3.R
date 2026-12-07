
# code for plotting and visualizing simulation output from WHAM modified self_test function methodology 
# changes made to code since uploading in HPC 
# trials 3 and 4 (and later ones)

library(dplyr)
library(ggplot2)
library(tidyverse)
library("wham", lib.loc = "~/Desktop/WHAM/WHAMgrowth")

nsim <- 100
nyears <- 39 #40 for bluefish, 39 for scup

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
sim <- read_sim("~/Desktop/WHAMdiscards/Sims/Trial7/scup_split_Richards2_CAAL")

#for data 
sim_input <- read_sim_inputs("~/Desktop/WHAMdiscards/Sims/Trial7/scup_split_Richards2_CAAL")

fit_asap <- readRDS("~/Desktop/WHAMdiscards/scup_growth2_CAAL/scup_output/scup_split_Richards2_CAAL.rds")

# recover truth 

#original fitted model values 
##truee = fit_asap$rep$SSB
true_f = fit_asap$rep$FAA_tot[,1]
#true = fit_asap$rep$NAA[,1]

#values from simulated datasets

#conditional = F
true_ssb = sapply(sim_input$sims, function(x) x$data$SSB)
##true_f = sapply(sim_input$sims, function(x) x$data$F[,1])
true_rec = sapply(sim_input$sims, function(x) x$data$NAA[,1]) #not sure I'm extracting NAA correctly here

est_ssb = sapply(sim$sims, function(x) return(x$SSB))
est_f = sapply(sim$sims, function(x) return(x$F[,1]))
est_rec = sapply(sim$sims, function(x) x$NAA[,1])

# for bluefish_combined_agestructured
## est_ssb <- est_ssb[, -c(17)]
## true_ssb <- true_ssb[, -c(17)]

# for bluefish_combined_Richards1 
## est_f <- est_f[, -c(6,13,17,27,53,69,83)]

# for bluefish_combined_Richards2
## est_f <- est_f[, -c(23)]
## est_ssb <- est_ssb[, -c(23)]
## true_ssb <- true_ssb[, -c(23)]
## est_rec <- est_rec[, -c(23)]
## true_rec <- true_rec[, -c(23)]

# for bluefish_combined_LAA1 
## est_f <- est_f[, -c(9,14,22,26,32,63,98)] 
## est_ssb <- est_ssb[, -c(32)] 
## true_ssb <- true_ssb[, -c(32)] 
## est_rec <- est_rec[, -c(32)] 
## true_rec <- true_rec[, -c(32)] 

# for bluefish_combined_LAA2
## est_f <- est_f[, -c(12,18,26,36,69,77,97,99)]
## true_ssb <- true_ssb[, -c(12,36,99)]
## est_ssb <- est_ssb[, -c(12,36,99)]
## est_rec <- est_rec[, -c(12,36)]
## true_rec <- true_rec[, -c(12,36)]

# for bluefish_split_LAA1
## est_f <- est_f[, -c(23)]

# for scup_combined_Richards1
## est_f <- est_f[, -c(63,90)]
## true_ssb <- true_ssb[, -c(63,90)]
## est_ssb <- est_ssb[, -c(63,90)]
## est_rec <- est_rec[, -c(63,90)]
## true_rec <- true_rec[, -c(63,90)]

# for scup_recdisconly_LAA1_2
## est_f <- est_f[, -c(13,19,36)]
## true_ssb <- true_ssb[, -c(13,19,36)]
## est_ssb <- est_ssb[, -c(13,19,36)]
## est_rec <- est_rec[, -c(13,19,36)]
## true_rec <- true_rec[, -c(13,19,36)]

# for scup_recdisconly_LAA2_2
## est_f <- est_f[, -c(15,19,21,36,60,65,78,86)]
## true_ssb <- true_ssb[, -c(15,19,21,36,60,65,78,86))]
## est_ssb <- est_ssb[, -c(15,19,21,36,60,65,78,86)]
## est_rec <- est_rec[, -c(15,19,21,36,60,65,78,86)]
## true_rec <- true_rec[, -c(15,19,21,36,60,65,78,86)]

# for scup_split_VBgrowth1_rek
## est_f <- est_f[, -c(2,12,65,83)]
## true_ssb <- true_ssb[, -c(2,12,65,83)]
## est_ssb <- est_ssb[, -c(2,12,65,83)]
## est_rec <- est_rec[, -c(2,12,65,83)]
## true_rec <- true_rec[, -c(2,12,65,83)]

# for scup_split_VBgrowth2_rek
## est_f <- est_f[, -c(49,78,91)]
## true_ssb <- true_ssb[, -c(49,78,91)]
## est_ssb <- est_ssb[, -c(49,78,91)]
## est_rec <- est_rec[, -c(49,78,91)]
## true_rec <- true_rec[, -c(49,78,91)]

# for scup_split_VBgrowth2_reLinf
## est_f <- est_f[, -c(33,57)]
## true_ssb <- true_ssb[, -c(33,57)]
## est_ssb <- est_ssb[, -c(33,57)]
## est_rec <- est_rec[, -c(33,57)]
## true_rec <- true_rec[, -c(33,57)]

# for bluefish_combined_VBgrowth1_rek
## est_f <- est_f[, -c(4,14,15,20,24,26,33,34,39,42,43,47,50,61,70,72,73)]
## true_ssb <- true_ssb[, -c(4,26)]
## est_ssb <- est_ssb[, -c(4,26)]
## est_rec <- est_rec[, -c(4,26)]
## true_rec <- true_rec[, -c(4,26)]

# for bluefish_combined_LAA1_reclength
## est_f <- est_f[, -c(70)]
## true_ssb <- true_ssb[, -c(70)]
## est_ssb <- est_ssb[, -c(70)]
## est_rec <- est_rec[, -c(70)]
## true_rec <- true_rec[, -c(70)]

# for bluefish_combined_LAA1_2_reclength
## est_f <- est_f[, -c(46,78,85)]
## true_ssb <- true_ssb[, -c(46,78,85)]
## est_ssb <- est_ssb[, -c(46,78,85)]
## est_rec <- est_rec[, -c(46,78,85)]
## true_rec <- true_rec[, -c(46,78,85)]

# for bluefish_combined_LAA2_reclength
## est_f <- est_f[, -c(85,98)]
## true_ssb <- true_ssb[, -c(85,98)]
## est_ssb <- est_ssb[, -c(85,98)]
## est_rec <- est_rec[, -c(85,98)]
## true_rec <- true_rec[, -c(85,98)]

# for bluefish_split_LAA1_reclength
## est_f <- est_f[, -c(57)]
## true_ssb <- true_ssb[, -c(57)]
## est_ssb <- est_ssb[, -c(57)]
## est_rec <- est_rec[, -c(57)]
## true_rec <- true_rec[, -c(57)]

# for bluefish_combined_LAA1_reclength_2
## est_f <- est_f[, -c(4,51,71,85)]
## true_ssb <- true_ssb[, -c(71)]
## est_ssb <- est_ssb[, -c(71)]

# for bluefish_combined_LAA1_2_reclength_2
## est_f <- est_f[, -c(18,19,59,66,89,98)]
## true_ssb <- true_ssb[, -c(18,19,59)]
## est_ssb <- est_ssb[, -c(18,19,59)]
## est_rec <- est_rec[, -c(18,19,59)]
## true_rec <- true_rec[, -c(18,19,59)]

# for bluefish_combined_LAA2_reclength_2
## est_f <- est_f[, -c(18)]

# for bluefish_combined_LAA2_2_reclength_2
## est_f <- est_f[, -c(28,88)]

# for bluefish_split_LAA1_reclength_2
## est_f <- est_f[, -c(2,26,49,53)]
## true_ssb <- true_ssb[, -c(53)]
## est_ssb <- est_ssb[, -c(53)]
## est_rec <- est_rec[, -c(53)]
## true_rec <- true_rec[, -c(53)]

# for bluefish_split_LAA1_2_reclength_2
## est_f <- est_f[, -c(18,32,60,68)]
## true_ssb <- true_ssb[, -c(32)]
## est_ssb <- est_ssb[, -c(32)]

# for bluefish_split_LAA2_reclength_2
## est_f <- est_f[, -c(59)]
## true_ssb <- true_ssb[, -c(59)]
## est_ssb <- est_ssb[, -c(59)]

# for bluefish_split_LAA2_2_reclength_2
## est_f <- est_f[, -c(74)]

# another way to do this if there are NAs in ssb or rec (like for bluefish_combined_Richards2)
# # valid_cols <- colSums(is.na(est_ssb)) == 0
# # est_ssb <- est_ssb[, valid_cols, drop = FALSE]
# # true_ssb <- true_ssb[, valid_cols, drop = FALSE]

# # valid_cols <- colSums(is.na(est_rec)) == 0
# # est_rec <- est_rec[, valid_cols, drop = FALSE]
# # true_rec <- true_rec[, valid_cols, drop = FALSE]

SSB_rel_resid = est_ssb/true_ssb - 1
F_rel_resid = est_f/true_f - 1
Rec_rel_resid = est_rec/true_rec - 1

resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim)
resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim)
resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim)

# bluefish_combined_agestructured
## resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)

# bluefish_combined_Richards1
## resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-7)

# bluefish_combined_Richards2
## resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)
## resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)
## resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)

# bluefish_combined_LAA1
## resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-7)
## resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)
## resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)

# bluefish_combined_LAA2
## resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-8)
## resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3)
## resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2)

# bluefish_split_LAA1
## resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)

# scup_combined_Richards2
## resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-6)
## resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-6)
## resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-6)

# scup_recdisconly_LAA1_2
## resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3)
## resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3)
## resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3)

# scup_recdisconly_LAA2_2
## resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-9)
## resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-8)
## resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-8)

# scup_split_VBgrowth1_rek
## resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-4)
## resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-4)
## resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-4)

# scup_split_VBgrowth2_rek
## resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3)
## resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3)
## resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3)

# scup_split_VBgrowth2_reLinf
## resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2)
## resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2)
## resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2)

# bluefish_combined_VBgrowth1_rek
## resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-17)
## resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2)
## resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2)

# bluefish_combined_LAA1_reclength
## resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)
## resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)
## resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)

# bluefish_combined_LAA1_2_reclength
## resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3)
## resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3)
## resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3)

# bluefish_combined_LAA2_reclength
## resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2)
## resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2)
## resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2)

# bluefish_split_LAA1_reclength
## resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)
## resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)
## resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)

# bluefish_combined_LAA1_reclength_2
## resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)
## resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-4)

# bluefish_combined_LAA1_2_reclength_2
## resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3)
## resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-6)
## resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3)

# bluefish_combined_LAA2_reclength_2
## resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)

# bluefish_combined_LAA2_reclength_2
## resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2)

# bluefish_split_LAA1_reclength_2
## resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)
## resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-4)
## resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)

# bluefish_split_LAA1_2_reclength_2
## resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)
## resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-4)

# bluefish_split_LAA2_reclength_2
## resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)
## resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)

# bluefish_split_LAA2_2_reclength_2
## resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)

#plot ssb 
plot(fit_asap$years, apply(SSB_rel_resid,1,mean), ylim = c(-0.2,0.2),
     ylab = "Estimated Relative Bias SSB", xlab = "Year")
lines(fit_asap$years, resid_cis_SSB[,1])
lines(fit_asap$years, resid_cis_SSB[,2])
abline(h = 0, lty = 2)

#plot f 
plot(fit_asap$years, apply(F_rel_resid,1,mean), ylim = c(-0.2,0.2), 
     ylab = "Estimated Relative Bias F", xlab = "Year")
lines(fit_asap$years, resid_cis_F[,1])
lines(fit_asap$years, resid_cis_F[,2])
abline(h = 0, lty = 2)

#plot rec 
plot(fit_asap$years, apply(Rec_rel_resid,1,mean), ylim = c(-0.2,0.2), 
     ylab = "Estimated Relative Bias Recruitment", xlab = "Year")
lines(fit_asap$years, resid_cis_rec[,1])
lines(fit_asap$years, resid_cis_rec[,2])
abline(h = 0, lty = 2)

# convenience function 

#Trial 3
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

model_names <- c(
  "scup_split_agestructured",
  "scup_combined_agestructured",
  "scup_combined_VBgrowth1",
  "scup_combined_VBgrowth2",
  "scup_combined_Richards1",
  "scup_combined_Richards2",
  "scup_combined_LAA1",
  "scup_combined_LAA1_2",
  "scup_combined_LAA2",
  "scup_combined_LAA2_2",
  "scup_split_VBgrowth1",
  "scup_split_VBgrowth2",
  "scup_split_Richards1",
  "scup_split_Richards2",
  "scup_split_LAA1",
  "scup_split_LAA1_2",
  "scup_split_LAA2",
  "scup_split_LAA2_2"
)

# Trial 4
model_names <- c(
  "scup_split_agestructured",
  "scup_recdisconly_VBgrowth1",
  "scup_recdisconly_VBgrowth2",
  "scup_recdisconly_Richards1",
  "scup_recdisconly_Richards2",
  "scup_recdisconly_LAA1",
  "scup_recdisconly_LAA1_2",
  "scup_recdisconly_LAA2",
  "scup_recdisconly_LAA2_2"
)

model_names <- c(
  "bluefish_split_agestructured",
  "bluefish_recdisconly_VBgrowth1",
  "bluefish_recdisconly_VBgrowth2",
  "bluefish_recdisconly_Richards1",
  "bluefish_recdisconly_Richards2",
  "bluefish_recdisconly_LAA1",
  "bluefish_recdisconly_LAA1_2",
  "bluefish_recdisconly_LAA2",
  "bluefish_recdisconly_LAA2_2"
)

#Trial 5
model_names <- c(
  "bluefish_combined_VBgrowth1",
  "bluefish_combined_VBgrowth2",
  "bluefish_combined_VBgrowth1_rek",
  "bluefish_combined_VBgrowth2_rek",
  "bluefish_combined_VBgrowth2_reLinf"
)

model_names <- c(
"scup_split_VBgrowth1",
"scup_split_VBgrowth2",
"scup_split_VBgrowth1_rek",
"scup_split_VBgrowth2_rek",
"scup_split_VBgrowth2_reLinf"
)

#Trial 6
model_names <- c(
  "bluefish_combined_agestructured",
  "bluefish_combined_VBgrowth1_reclength",
  "bluefish_combined_VBgrowth2_reclength",
  "bluefish_combined_Richards1_reclength",
  "bluefish_combined_Richards2_reclength",
  "bluefish_combined_LAA1_reclength",
  "bluefish_combined_LAA1_2_reclength",
  "bluefish_combined_LAA2_reclength",
  "bluefish_combined_LAA2_2_reclength",
  "bluefish_split_agestructured",
  "bluefish_split_VBgrowth1_reclength",
  "bluefish_split_VBgrowth2_reclength",
  "bluefish_split_Richards1_reclength",
  "bluefish_split_Richards2_reclength",
  "bluefish_split_LAA1_reclength",
  "bluefish_split_LAA1_2_reclength",
  "bluefish_split_LAA2_reclength",
  "bluefish_split_LAA2_2_reclength"
)

model_names <- c(
  "bluefish_combined_agestructured",
  "bluefish_combined_VBgrowth1_reclength_2",
  "bluefish_combined_VBgrowth2_reclength_2",
  "bluefish_combined_Richards1_reclength_2",
  "bluefish_combined_Richards2_reclength_2",
  "bluefish_combined_LAA1_reclength_2",
  "bluefish_combined_LAA1_2_reclength_2",
  "bluefish_combined_LAA2_reclength_2",
  "bluefish_combined_LAA2_2_reclength_2",
  "bluefish_split_agestructured",
  "bluefish_split_VBgrowth1_reclength_2",
  "bluefish_split_VBgrowth2_reclength_2",
  "bluefish_split_Richards1_reclength_2",
  "bluefish_split_Richards2_reclength_2",
  "bluefish_split_LAA1_reclength_2",
  "bluefish_split_LAA1_2_reclength_2",
  "bluefish_split_LAA2_reclength_2",
  "bluefish_split_LAA2_2_reclength_2"
)

#Trial 7

model_names <- c(
  "scup_split_agestructured",
  "scup_combined_agestructured",
  "scup_combined_VBgrowth1",
  "scup_combined_VBgrowth2",
  "scup_combined_Richards1",
  "scup_combined_Richards2",
  "scup_combined_VBgrowth1_CAAL",
  "scup_combined_VBgrowth2_CAAL",
  "scup_combined_Richards1_CAAL",
  "scup_combined_Richards2_CAAL",
  "scup_split_VBgrowth1",
  "scup_split_VBgrowth2",
  "scup_split_Richards1",
  "scup_split_Richards2",
  "scup_split_VBgrowth1_CAAL",
  "scup_split_VBgrowth2_CAAL",
  "scup_split_Richards1_CAAL",
  "scup_split_Richards2_CAAL"
  
)


#setwd 
setwd("~/Desktop/WHAMdiscards/Sims/Trial7")

# Base directories (update if needed)
sim_base_dir <- "~/Desktop/WHAMdiscards/Sims/Trial7/"
rds_base_dir <- "~/Desktop/WHAMdiscards/scup_growth2_CAAL/scup_output/"
  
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
  
  #dealing with the problematic sims
  
  valid_cols <- colSums(is.na(est_rec)) == 0
  
  if (mod == "bluefish_combined_agestructured") {est_ssb <- est_ssb[, -c(17)]; true_ssb <- true_ssb[, -c(17)]}
  if (mod == "bluefish_combined_Richards1") {est_f <- est_f[, -c(6,13,17,27,53,69,83)]}
  if (mod == "bluefish_combined_Richards2") {est_f <- est_f[, -c(23)]; est_ssb <- est_ssb[, -c(23)]; true_ssb <- true_ssb[, -c(23)]; est_rec <- est_rec[, -c(23)]; true_rec <- true_rec[, -c(23)]}
  if (mod == "bluefish_combined_LAA1") {est_f <- est_f[, -c(9,14,22,26,32,63,98)]; est_ssb <- est_ssb[, -c(32)]; true_ssb <- true_ssb[, -c(32)]; est_rec <- est_rec[, -c(32)]; true_rec <- true_rec[, -c(32)] }
  if (mod == "bluefish_combined_LAA2") {est_f <- est_f[, -c(12,18,26,36,69,77,97,99)]; true_ssb <- true_ssb[, -c(12,36,99)]; est_ssb <- est_ssb[, -c(12,36,99)]; est_rec <- est_rec[, -c(12,36)]; true_rec <- true_rec[, -c(12,36)]}
  if (mod == "bluefish_split_LAA1") {est_f <- est_f[, -c(23)]}
  
  if (mod == "scup_combined_Richards2") {est_f <- est_f[, -c(63,90)]; true_ssb <- true_ssb[, -c(63,90)]; est_ssb <- est_ssb[, -c(63,90)]; est_rec <- est_rec[, -c(63,90)]; true_rec <- true_rec[, -c(63,90)]}
  if (mod == "scup_recdisconly_LAA1_2") {est_f <- est_f[, -c(13,19,36)]; true_ssb <- true_ssb[, -c(13,19,36)]; est_ssb <- est_ssb[, -c(13,19,36)]; est_rec <- est_rec[, -c(13,19,36)]; true_rec <- true_rec[, -c(13,19,36)]}
  if (mod == "scup_recdisconly_LAA2_2") {est_f <- est_f[, -c(15,19,21,36,60,65,78,86)]; true_ssb <- true_ssb[, -c(15,19,21,36,60,65,78,86)]; est_ssb <- est_ssb[, -c(15,19,21,36,60,65,78,86)];
  est_rec <- est_rec[, -c(15,19,21,36,60,65,78,86)]; true_rec <- true_rec[, -c(15,19,21,36,60,65,78,86)]}
 
  if (mod == "scup_split_VBgrowth1_rek") {est_f <- est_f[, -c(2,12,65,83)]; true_ssb <- true_ssb[, -c(2,12,65,83)];
  est_ssb <- est_ssb[, -c(2,12,65,83)]; est_rec <- est_rec[, -c(2,12,65,83)]; true_rec <- true_rec[, -c(2,12,65,83)]}
  if (mod == "scup_split_VBgrowth2_rek"){est_f <- est_f[, -c(49,78,91)]; true_ssb <- true_ssb[, -c(49,78,91)]; est_ssb <- est_ssb[, -c(49,78,91)]; 
  est_rec <- est_rec[, -c(49,78,91)]; true_rec <- true_rec[, -c(49,78,91)]}
  if (mod == "scup_split_VBgrowth2_reLinf"){est_f <- est_f[, -c(33,57)]; true_ssb <- true_ssb[, -c(33,57)]; est_ssb <- est_ssb[, -c(33,57)];
  est_rec <- est_rec[, -c(33,57)]; true_rec <- true_rec[, -c(33,57)]}
  if (mod == "bluefish_combined_VBgrowth1_rek"){est_f <- est_f[, -c(4,14,15,20,24,26,33,34,39,42,43,47,50,61,70,72,73)];
  true_ssb <- true_ssb[, -c(4,26)]; est_ssb <- est_ssb[, -c(4,26)]; est_rec <- est_rec[, -c(4,26)]; true_rec <- true_rec[, -c(4,26)]}
 
  if (mod == "bluefish_combined_LAA1_reclength") {est_f <- est_f[, -c(70)]; true_ssb <- true_ssb[, -c(70)]; est_ssb <- est_ssb[, -c(70)]; est_rec <- est_rec[, -c(70)]; true_rec <- true_rec[, -c(70)]}
  if (mod == "bluefish_combined_LAA1_2_reclength") {est_f <- est_f[, -c(46,78,85)]; true_ssb <- true_ssb[, -c(46,78,85)]; est_ssb <- est_ssb[, -c(46,78,85)]; est_rec <- est_rec[, -c(46,78,85)]; true_rec <- true_rec[, -c(46,78,85)]}
  if (mod == "bluefish_combined_LAA2_reclength") {est_f <- est_f[, -c(85,98)]; true_ssb <- true_ssb[, -c(85,98)]; est_ssb <- est_ssb[, -c(85,98)]; est_rec <- est_rec[, -c(85,98)]; true_rec <- true_rec[, -c(85,98)]}
  if (mod == "bluefish_split_LAA1_reclength") {est_f <- est_f[, -c(57)]; true_ssb <- true_ssb[, -c(57)]; est_ssb <- est_ssb[, -c(57)]; est_rec <- est_rec[, -c(57)]; true_rec <- true_rec[, -c(57)]}
  
  if (mod == "bluefish_combined_LAA1_reclength_2") {est_f <- est_f[, -c(4,51,71,85)]; true_ssb <- true_ssb[, -c(71)]; est_ssb <- est_ssb[, -c(71)]}
  if (mod == "bluefish_combined_LAA1_2_reclength_2") {est_f <- est_f[, -c(18,19,59,66,89,98)]; true_ssb <- true_ssb[, -c(18,19,59)]; est_ssb <- est_ssb[, -c(18,19,59)]; est_rec <- est_rec[, -c(18,19,59)]; true_rec <- true_rec[, -c(18,19,59)]}
  if (mod == "bluefish_combined_LAA2_reclength_2") {est_f <- est_f[, -c(18)]}
  if (mod == "bluefish_combined_LAA2_2_reclength_2"){est_f <- est_f[, -c(28,88)]}
  
  if (mod == "bluefish_split_LAA1_reclength_2"){est_f <- est_f[, -c(2,26,49,53)]; true_ssb <- true_ssb[, -c(53)]; est_ssb <- est_ssb[, -c(53)]; est_rec <- est_rec[, -c(53)]; true_rec <- true_rec[, -c(53)]}
  if (mod == "bluefish_split_LAA1_2_reclength_2"){est_f <- est_f[, -c(18,32,60,68)]; true_ssb <- true_ssb[, -c(32)]; est_ssb <- est_ssb[, -c(32)]}
  if (mod == "bluefish_split_LAA2_reclength_2"){est_f <- est_f[, -c(59)]; true_ssb <- true_ssb[, -c(59)]; est_ssb <- est_ssb[, -c(59)]}
  if (mod == "bluefish_split_LAA2_2_reclength_2"){est_f <- est_f[, -c(74)]}
  
  #calculate relative error 
  SSB_rel_resid <- est_ssb / true_ssb - 1
  F_rel_resid   <- est_f / true_f - 1
  Rec_rel_resid <- est_rec / true_rec - 1
  
  #dealing with the problematic sims
  if (mod == "bluefish_combined_agestructured") {resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  if (mod == "bluefish_combined_Richards1") {resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-7)}
  if (mod == "bluefish_combined_Richards2") {resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1); 
  resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  if (mod == "bluefish_combined_LAA1") {resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-7);
  resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1); 
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  if (mod == "bluefish_combined_LAA2") {resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-8);
  resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3)
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2) }
  if (mod == "bluefish_split_LAA1") {resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  
  if (mod == "scup_combined_Richards2") {resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-6); 
  resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-6); 
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-6)}
  if (mod == "scup_recdisconly_LAA1_2") {resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3); 
  resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3); 
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3)}
  if (mod == "scup_recdisconly_LAA2_2") {resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-8); 
  resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-8); 
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-8)}
  
  if (mod == "scup_split_VBgrowth1_rek") {resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-4);
  resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-4);
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-4)}
  if (mod == "scup_split_VBgrowth2_rek"){resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3); 
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3); 
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3)}
  if (mod == "scup_split_VBgrowth2_reLinf"){resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2); 
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2); 
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2)}
  if (mod == "bluefish_combined_VBgrowth1_rek"){resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-17);
  resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2); 
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2)}
  
  if (mod == "bluefish_combined_LAA1_reclength"){resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1);
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  if (mod == "bluefish_combined_LAA1_2_reclength"){resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3);
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3)
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3)}
  if (mod == "bluefish_combined_LAA2_reclength"){resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2);
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2);
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2)}
  if (mod == "bluefish_split_LAA1_reclength"){resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1);
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1);
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  
  if (mod == "bluefish_combined_LAA1_reclength_2"){resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1);
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-4)}
  if (mod == "bluefish_combined_LAA1_2_reclength_2"){resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3);
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-6);
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3)}
  if (mod == "bluefish_combined_LAA2_reclength_2"){resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  if (mod == "bluefish_combined_LAA2_reclength_2"){resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2)}
  
  if (mod == "bluefish_split_LAA1_reclength_2"){resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1);
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-4);
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  if (mod == "bluefish_split_LAA1_2_reclength_2"){resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1);
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-4)}
  if (mod == "bluefish_split_LAA2_reclength_2"){resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1);
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  if (mod == "bluefish_split_LAA2_2_reclength_2"){resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  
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

saveRDS(results_list, "~/Desktop/WHAMdiscards/Sims/Trial7/scup_results_list_CAAL.rds")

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
  
  #dealing with the problematic sims
  
  valid_cols <- colSums(is.na(est_rec)) == 0
  
  if (mod == "bluefish_combined_agestructured") {est_ssb <- est_ssb[, -c(17)]; true_ssb <- true_ssb[, -c(17)]}
  if (mod == "bluefish_combined_Richards1") {est_f <- est_f[, -c(6,13,17,27,53,69,83)]}
  if (mod == "bluefish_combined_Richards2") {est_f <- est_f[, -c(23)]; est_ssb <- est_ssb[, -c(23)]; true_ssb <- true_ssb[, -c(23)]; est_rec <- est_rec[, -c(23)]; true_rec <- true_rec[, -c(23)]}
  if (mod == "bluefish_combined_LAA1") {est_f <- est_f[, -c(9,14,22,26,32,63,98)]; est_ssb <- est_ssb[, -c(32)]; true_ssb <- true_ssb[, -c(32)]; est_rec <- est_rec[, -c(32)]; true_rec <- true_rec[, -c(32)] }
  if (mod == "bluefish_combined_LAA2") {est_f <- est_f[, -c(12,18,26,36,69,77,97,99)]; true_ssb <- true_ssb[, -c(12,36,99)]; est_ssb <- est_ssb[, -c(12,36,99)]; est_rec <- est_rec[, -c(12,36)]; true_rec <- true_rec[, -c(12,36)]}
  if (mod == "bluefish_split_LAA1") {est_f <- est_f[, -c(23)]}
 
  if (mod == "scup_combined_Richards2") {est_f <- est_f[, -c(63,90)]; true_ssb <- true_ssb[, -c(63,90)]; est_ssb <- est_ssb[, -c(63,90)]; est_rec <- est_rec[, -c(63,90)]; true_rec <- true_rec[, -c(63,90)]}
  if (mod == "scup_recdisconly_LAA1_2") {est_f <- est_f[, -c(13,19,36)]; true_ssb <- true_ssb[, -c(13,19,36)]; est_ssb <- est_ssb[, -c(13,19,36)]; est_rec <- est_rec[, -c(13,19,36)]; true_rec <- true_rec[, -c(13,19,36)]}
  if (mod == "scup_recdisconly_LAA2_2") {est_f <- est_f[, -c(15,19,21,36,60,65,78,86)]; true_ssb <- true_ssb[, -c(15,19,21,36,60,65,78,86)]; est_ssb <- est_ssb[, -c(15,19,21,36,60,65,78,86)];
  est_rec <- est_rec[, -c(15,19,21,36,60,65,78,86)]; true_rec <- true_rec[, -c(15,19,21,36,60,65,78,86)]}
  
  if (mod == "scup_split_VBgrowth1_rek") {est_f <- est_f[, -c(2,12,65,83)]; true_ssb <- true_ssb[, -c(2,12,65,83)];
  est_ssb <- est_ssb[, -c(2,12,65,83)]; est_rec <- est_rec[, -c(2,12,65,83)]; true_rec <- true_rec[, -c(2,12,65,83)]}
  if (mod == "scup_split_VBgrowth2_rek"){est_f <- est_f[, -c(49,78,91)]; true_ssb <- true_ssb[, -c(49,78,91)]; est_ssb <- est_ssb[, -c(49,78,91)]; 
  est_rec <- est_rec[, -c(49,78,91)]; true_rec <- true_rec[, -c(49,78,91)]}
  if (mod == "scup_split_VBgrowth2_reLinf"){est_f <- est_f[, -c(33,57)]; true_ssb <- true_ssb[, -c(33,57)]; est_ssb <- est_ssb[, -c(33,57)];
  est_rec <- est_rec[, -c(33,57)]; true_rec <- true_rec[, -c(33,57)]}
  if (mod == "bluefish_combined_VBgrowth1_rek"){est_f <- est_f[, -c(4,14,15,20,24,26,33,34,39,42,43,47,50,61,70,72,73)];
  true_ssb <- true_ssb[, -c(4,26)]; est_ssb <- est_ssb[, -c(4,26)]; est_rec <- est_rec[, -c(4,26)]; true_rec <- true_rec[, -c(4,26)]}
  
  if (mod == "bluefish_combined_LAA1_reclength") {est_f <- est_f[, -c(70)]; true_ssb <- true_ssb[, -c(70)]; est_ssb <- est_ssb[, -c(70)]; est_rec <- est_rec[, -c(70)]; true_rec <- true_rec[, -c(70)]}
  if (mod == "bluefish_combined_LAA1_2_reclength") {est_f <- est_f[, -c(46,78,85)]; true_ssb <- true_ssb[, -c(46,78,85)]; est_ssb <- est_ssb[, -c(46,78,85)]; est_rec <- est_rec[, -c(46,78,85)]; true_rec <- true_rec[, -c(46,78,85)]}
  if (mod == "bluefish_combined_LAA2_reclength") {est_f <- est_f[, -c(85,98)]; true_ssb <- true_ssb[, -c(85,98)]; est_ssb <- est_ssb[, -c(85,98)]; est_rec <- est_rec[, -c(85,98)]; true_rec <- true_rec[, -c(85,98)]}
  if (mod == "bluefish_split_LAA1_reclength") {est_f <- est_f[, -c(57)]; true_ssb <- true_ssb[, -c(57)]; est_ssb <- est_ssb[, -c(57)]; est_rec <- est_rec[, -c(57)]; true_rec <- true_rec[, -c(57)]}
  
  if (mod == "bluefish_combined_LAA1_reclength_2") {est_f <- est_f[, -c(4,51,71,85)]; true_ssb <- true_ssb[, -c(71)]; est_ssb <- est_ssb[, -c(71)]}
  if (mod == "bluefish_combined_LAA1_2_reclength_2") {est_f <- est_f[, -c(18,19,59,66,89,98)]; true_ssb <- true_ssb[, -c(18,19,59)]; est_ssb <- est_ssb[, -c(18,19,59)]; est_rec <- est_rec[, -c(18,19,59)]; true_rec <- true_rec[, -c(18,19,59)]}
  if (mod == "bluefish_combined_LAA2_reclength_2") {est_f <- est_f[, -c(18)]}
  if (mod == "bluefish_combined_LAA2_2_reclength_2"){est_f <- est_f[, -c(28,88)]}
  
  if (mod == "bluefish_split_LAA1_reclength_2"){est_f <- est_f[, -c(2,26,49,53)]; true_ssb <- true_ssb[, -c(53)]; est_ssb <- est_ssb[, -c(53)]; est_rec <- est_rec[, -c(53)]; true_rec <- true_rec[, -c(53)]}
  if (mod == "bluefish_split_LAA1_2_reclength_2"){est_f <- est_f[, -c(18,32,60,68)]; true_ssb <- true_ssb[, -c(32)]; est_ssb <- est_ssb[, -c(32)]}
  if (mod == "bluefish_split_LAA2_reclength_2"){est_f <- est_f[, -c(59)]; true_ssb <- true_ssb[, -c(59)]; est_ssb <- est_ssb[, -c(59)]}
  if (mod == "bluefish_split_LAA2_2_reclength_2"){est_f <- est_f[, -c(74)]}
  
  #calculate relative error 
  SSB_rel_resid <- est_ssb / true_ssb - 1
  F_rel_resid   <- est_f / true_f - 1
  Rec_rel_resid <- est_rec / true_rec - 1
  
  #dealing with the problematic sims
  if (mod == "bluefish_combined_agestructured") {resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  if (mod == "bluefish_combined_Richards1") {resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-7)}
  if (mod == "bluefish_combined_Richards2") {resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1); 
  resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  if (mod == "bluefish_combined_LAA1") {resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-7);
  resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1); 
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  if (mod == "bluefish_combined_LAA2") {resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-8);
  resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3)
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2) }
  if (mod == "bluefish_split_LAA1") {resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  
  if (mod == "scup_combined_Richards2") {resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-6); 
  resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-6); 
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-6)}
  if (mod == "scup_recdisconly_LAA1_2") {resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3); 
  resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3); 
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3)}
  if (mod == "scup_recdisconly_LAA2_2") {resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-8); 
  resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-8); 
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-8)}
  
  if (mod == "scup_split_VBgrowth1_rek") {resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-4);
  resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-4);
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-4)}
  if (mod == "scup_split_VBgrowth2_rek"){resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3); 
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3); 
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3)}
  if (mod == "scup_split_VBgrowth2_reLinf"){resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2); 
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2); 
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2)}
  if (mod == "bluefish_combined_VBgrowth1_rek"){resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-17);
  resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2); 
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2)}
  
  if (mod == "bluefish_combined_LAA1_reclength"){resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1);
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  if (mod == "bluefish_combined_LAA1_2_reclength"){resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3);
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3)
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3)}
  if (mod == "bluefish_combined_LAA2_reclength"){resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2);
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2);
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2)}
  if (mod == "bluefish_split_LAA1_reclength"){resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1);
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1);
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  
  if (mod == "bluefish_combined_LAA1_reclength_2"){resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1);
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-4)}
  if (mod == "bluefish_combined_LAA1_2_reclength_2"){resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3);
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-6);
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-3)}
  if (mod == "bluefish_combined_LAA2_reclength_2"){resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  if (mod == "bluefish_combined_LAA2_reclength_2"){resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-2)}
  
  if (mod == "bluefish_split_LAA1_reclength_2"){resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1);
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-4);
  resid_cis_rec = apply(Rec_rel_resid,1,mean) + apply(Rec_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  if (mod == "bluefish_split_LAA1_2_reclength_2"){resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1);
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-4)}
  if (mod == "bluefish_split_LAA2_reclength_2"){resid_cis_SSB = apply(SSB_rel_resid,1,mean) + apply(SSB_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1);
  resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  if (mod == "bluefish_split_LAA2_2_reclength_2"){resid_cis_F = apply(F_rel_resid,1,mean) + apply(F_rel_resid,1,sd)*qnorm(0.975)*t(matrix(c(-1,1),2,nyears))/sqrt(nsim-1)}
  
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

saveRDS(results_df, "~/Desktop/WHAMdiscards/Sims/Trial7/scup_results_df_CAAL.rds")

## plots

### all bluefish

bluefish_models <- readRDS("~/Desktop/WHAMdiscards/Sims/Trial3/bluefish_results_df.rds")
#bluefish_models <- readRDS("~/Desktop/WHAMdiscards/Sims/Trial6/bluefish_results_df_reclength.rds") #reclengths only version
#bluefish_models <- readRDS("~/Desktop/WHAMdiscards/Sims/Trial6/bluefish_results_df_reclength_2.rds") #reclengths only version

#bluefish_models <- bluefish_models %>% filter(model != "bluefish_combined_VBgrowth1_reclength")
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

custom_x_labels <- c(
  "bluefish_split_agestructured" = "Age structured",
  "bluefish_split_VBgrowth1_reclength" = "VB growth 1",
  "bluefish_split_VBgrowth2_reclength" = "VB growth 2",
  "bluefish_split_Richards1_reclength" = "Richards 1",
  "bluefish_split_Richards2_reclength" = "Richards 2", 
  "bluefish_split_LAA1_reclength" = "Nonpar. LAA 1",
  "bluefish_split_LAA1_2_reclength" = "Nonpar. LAA 1_2",
  "bluefish_split_LAA2_reclength" = "Nonpar. LAA 2",
  "bluefish_split_LAA2_2_reclength" = "Nonpar. LAA 2_2",
  "bluefish_combined_agestructured" = "Age structured",
  "bluefish_combined_VBgrowth1_reclength" = "VB growth 1",
  "bluefish_combined_VBgrowth2_reclength" = "VB growth 2",
  "bluefish_combined_Richards1_reclength" = "Richards 1",
  "bluefish_combined_Richards2_reclength" = "Richards 2", 
  "bluefish_combined_LAA1_reclength" = "Nonpar. LAA 1",
  "bluefish_combined_LAA1_2_reclength" = "Nonpar. LAA 1_2",
  "bluefish_combined_LAA2_reclength" = "Nonpar. LAA 2",
  "bluefish_combined_LAA2_2_reclength" = "Nonpar. LAA 2_2"
)

custom_x_labels <- c(
  "bluefish_split_agestructured" = "Age structured",
  "bluefish_split_VBgrowth1_reclength_2" = "VB growth 1",
  "bluefish_split_VBgrowth2_reclength_2" = "VB growth 2",
  "bluefish_split_Richards1_reclength_2" = "Richards 1",
  "bluefish_split_Richards2_reclength_2" = "Richards 2", 
  "bluefish_split_LAA1_reclength_2" = "Nonpar. LAA 1",
  "bluefish_split_LAA1_2_reclength_2" = "Nonpar. LAA 1_2",
  "bluefish_split_LAA2_reclength_2" = "Nonpar. LAA 2",
  "bluefish_split_LAA2_2_reclength_2" = "Nonpar. LAA 2_2",
  "bluefish_combined_agestructured" = "Age structured",
  "bluefish_combined_VBgrowth1_reclength_2" = "VB growth 1",
  "bluefish_combined_VBgrowth2_reclength_2" = "VB growth 2",
  "bluefish_combined_Richards1_reclength_2" = "Richards 1",
  "bluefish_combined_Richards2_reclength_2" = "Richards 2", 
  "bluefish_combined_LAA1_reclength_2" = "Nonpar. LAA 1",
  "bluefish_combined_LAA1_2_reclength_2" = "Nonpar. LAA 1_2",
  "bluefish_combined_LAA2_reclength_2" = "Nonpar. LAA 2",
  "bluefish_combined_LAA2_2_reclength_2" = "Nonpar. LAA 2_2"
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

scup_models <- readRDS("~/Desktop/WHAMdiscards/Sims/Trial3/scup_results_df.rds")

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
  "scup_split_agestructured" = "Age structured",
  "scup_split_VBgrowth1" = "VB growth 1",
  "scup_split_VBgrowth2" = "VB growth 2",
  "scup_split_Richards1" = "Richards 1",
  "scup_split_Richards2" = "Richards 2", 
  "scup_split_Richards2_2" = "Richards 2_2", 
  "scup_split_LAA1" = "Nonpar. LAA 1",
  "scup_split_LAA1_2" = "Nonpar. LAA 1_2",
  "scup_split_LAA2" = "Nonpar. LAA 2",
  "scup_split_LAA2_2" = "Nonpar. LAA 2_2",
  "scup_combined_agestructured" = "Age structured",
  "scup_combined_VBgrowth1" = "VB growth 1",
  "scup_combined_VBgrowth2" = "VB growth 2",
  "scup_combined_Richards1" = "Richards 1",
  "scup_combined_Richards2" = "Richards 2", 
  "scup_combined_LAA1" = "Nonpar. LAA 1",
  "scup_combined_LAA1_2" = "Nonpar. LAA 1_2",
  "scup_combined_LAA2" = "Nonpar. LAA 2",
  "scup_combined_LAA2_2" = "Nonpar. LAA 2_2"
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
  "scup_combined_agestructured" = "Age structured",
  "scup_combined_VBgrowth1" = "VB growth 1",
  "scup_combined_VBgrowth2" = "VB growth 2",
  "scup_combined_Richards1" = "Richards 1",
  "scup_combined_Richards2" = "Richards 2", 
  "scup_combined_LAA1" = "Nonpar. LAA 1",
  "scup_combined_LAA1_2" = "Nonpar. LAA 1_2",
  "scup_combined_LAA2" = "Nonpar. LAA 2",
  "scup_combined_LAA2_2" = "Nonpar. LAA 2_2"
)

custom_x_labels <- c(
  "bluefish_combined_agestructured" = "Age structured",
  "bluefish_combined_VBgrowth1_reclength" = "VB growth 1",
  "bluefish_combined_VBgrowth2_reclength" = "VB growth 2",
  "bluefish_combined_Richards1_reclength" = "Richards 1",
  "bluefish_combined_Richards2_reclength" = "Richards 2", 
  "bluefish_combined_LAA1_reclength" = "Nonpar. LAA 1",
  "bluefish_combined_LAA1_2_reclength" = "Nonpar. LAA 1_2",
  "bluefish_combined_LAA2_reclength" = "Nonpar. LAA 2",
  "bluefish_combined_LAA2_2_reclength" = "Nonpar. LAA 2_2",
  "scup_combined_agestructured" = "Age structured",
  "scup_combined_VBgrowth1" = "VB growth 1",
  "scup_combined_VBgrowth2" = "VB growth 2",
  "scup_combined_Richards1" = "Richards 1",
  "scup_combined_Richards2" = "Richards 2", 
  "scup_combined_LAA1" = "Nonpar. LAA 1",
  "scup_combined_LAA1_2" = "Nonpar. LAA 1_2",
  "scup_combined_LAA2" = "Nonpar. LAA 2",
  "scup_combined_LAA2_2" = "Nonpar. LAA 2_2"
)

custom_x_labels <- c(
  "bluefish_combined_agestructured" = "Age structured",
  "bluefish_combined_VBgrowth1_reclength_2" = "VB growth 1",
  "bluefish_combined_VBgrowth2_reclength_2" = "VB growth 2",
  "bluefish_combined_Richards1_reclength_2" = "Richards 1",
  "bluefish_combined_Richards2_reclength_2" = "Richards 2", 
  "bluefish_combined_LAA1_reclength_2" = "Nonpar. LAA 1",
  "bluefish_combined_LAA1_2_reclength_2" = "Nonpar. LAA 1_2",
  "bluefish_combined_LAA2_reclength_2" = "Nonpar. LAA 2",
  "bluefish_combined_LAA2_2_reclength_2" = "Nonpar. LAA 2_2",
  "scup_combined_agestructured" = "Age structured",
  "scup_combined_VBgrowth1" = "VB growth 1",
  "scup_combined_VBgrowth2" = "VB growth 2",
  "scup_combined_Richards1" = "Richards 1",
  "scup_combined_Richards2" = "Richards 2", 
  "scup_combined_LAA1" = "Nonpar. LAA 1",
  "scup_combined_LAA1_2" = "Nonpar. LAA 1_2",
  "scup_combined_LAA2" = "Nonpar. LAA 2",
  "scup_combined_LAA2_2" = "Nonpar. LAA 2_2"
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
  "scup_split_agestructured" = "Age structured",
  "scup_split_VBgrowth1" = "VB growth 1",
  "scup_split_VBgrowth2" = "VB growth 2",
  "scup_split_Richards1" = "Richards 1",
  "scup_split_Richards2" = "Richards 2", 
  "scup_split_LAA1" = "Nonpar. LAA 1",
  "scup_split_LAA1_2" = "Nonpar. LAA 1_2",
  "scup_split_LAA2" = "Nonpar. LAA 2",
  "scup_split_LAA2_2" = "Nonpar. LAA 2_2"
)

custom_x_labels <- c(
  "bluefish_split_agestructured" = "Age structured",
  "bluefish_split_VBgrowth1_reclength" = "VB growth 1",
  "bluefish_split_VBgrowth2_reclength" = "VB growth 2",
  "bluefish_split_Richards1_reclength" = "Richards 1",
  "bluefish_split_Richards2_reclength" = "Richards 2", 
  "bluefish_split_LAA1_reclength" = "Nonpar. LAA 1",
  "bluefish_split_LAA1_2_reclength" = "Nonpar. LAA 1_2",
  "bluefish_split_LAA2_reclength" = "Nonpar. LAA 2",
  "bluefish_split_LAA2_2_reclength" = "Nonpar. LAA 2_2",
  "scup_split_agestructured" = "Age structured",
  "scup_split_VBgrowth1" = "VB growth 1",
  "scup_split_VBgrowth2" = "VB growth 2",
  "scup_split_Richards1" = "Richards 1",
  "scup_split_Richards2" = "Richards 2", 
  "scup_split_LAA1" = "Nonpar. LAA 1",
  "scup_split_LAA1_2" = "Nonpar. LAA 1_2",
  "scup_split_LAA2" = "Nonpar. LAA 2",
  "scup_split_LAA2_2" = "Nonpar. LAA 2_2"
)

custom_x_labels <- c(
  "bluefish_split_agestructured" = "Age structured",
  "bluefish_split_VBgrowth1_reclength_2" = "VB growth 1",
  "bluefish_split_VBgrowth2_reclength_2" = "VB growth 2",
  "bluefish_split_Richards1_reclength_2" = "Richards 1",
  "bluefish_split_Richards2_reclength_2" = "Richards 2", 
  "bluefish_split_LAA1_reclength_2" = "Nonpar. LAA 1",
  "bluefish_split_LAA1_2_reclength_2" = "Nonpar. LAA 1_2",
  "bluefish_split_LAA2_reclength_2" = "Nonpar. LAA 2",
  "bluefish_split_LAA2_2_reclength_2" = "Nonpar. LAA 2_2",
  "scup_split_agestructured" = "Age structured",
  "scup_split_VBgrowth1" = "VB growth 1",
  "scup_split_VBgrowth2" = "VB growth 2",
  "scup_split_Richards1" = "Richards 1",
  "scup_split_Richards2" = "Richards 2", 
  "scup_split_LAA1" = "Nonpar. LAA 1",
  "scup_split_LAA1_2" = "Nonpar. LAA 1_2",
  "scup_split_LAA2" = "Nonpar. LAA 2",
  "scup_split_LAA2_2" = "Nonpar. LAA 2_2"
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

## comparing models where ONLY recreational discards are length based 

recdisc_scup_models <- readRDS("~/Desktop/WHAMdiscards/Sims/Trial4/scup_results_df_recdisconly.rds")
recdisc_bluefish_models <- readRDS("~/Desktop/WHAMdiscards/Sims/Trial4/bluefish_results_df_recdisconly.rds")

recdisc_models <- rbind(recdisc_scup_models, recdisc_bluefish_models)

recdisc_models_SSB <- recdisc_models %>% filter(metric == "SSB")
recdisc_models_F <- recdisc_models %>% filter(metric == "F")
recdisc_models_Recruitment <- recdisc_models %>% filter(metric == "Recruitment")

bluefish_models_name <- unique(recdisc_models_SSB$model[grep("bluefish", recdisc_models_SSB$model, ignore.case = TRUE)]) 
scup_models_names     <- unique(recdisc_models_SSB$model[grep("scup", recdisc_models_SSB$model, ignore.case = TRUE)])

sep_xintercept <- length(scup_models_names) + 0.5

model_colors <- c(
  setNames(rep("steelblue", length(bluefish_models_name)), bluefish_models_name),
  setNames(rep("gold", length(scup_models_names)), scup_models_names)
)

custom_x_labels <- c(
  "bluefish_split_agestructured" = "Age structured",
  "bluefish_recdisconly_VBgrowth1" = "VB growth 1",
  "bluefish_recdisconly_VBgrowth2" = "VB growth 2",
  "bluefish_recdisconly_Richards1" = "Richards 1",
  "bluefish_recdisconly_Richards2" = "Richards 2", 
  "bluefish_recdisconly_LAA1" = "Nonpar. LAA 1",
  "bluefish_recdisconly_LAA1_2" = "Nonpar. LAA 1_2",
  "bluefish_recdisconly_LAA2" = "Nonpar. LAA 2",
  "bluefish_recdisconly_LAA2_2" = "Nonpar. LAA 2_2",
  "scup_split_agestructured" = "Age structured",
  "scup_recdisconly_VBgrowth1" = "VB growth 1",
  "scup_recdisconly_VBgrowth2" = "VB growth 2",
  "scup_recdisconly_Richards1" = "Richards 1",
  "scup_recdisconly_Richards2" = "Richards 2", 
  "scup_recdisconly_LAA1" = "Nonpar. LAA 1",
  "scup_recdisconly_LAA1_2" = "Nonpar. LAA 1_2",
  "scup_recdisconly_LAA2" = "Nonpar. LAA 2",
  "scup_recdisconly_LAA2_2" = "Nonpar. LAA 2_2"
)

# boxplot relative error SSB

ggplot(recdisc_models_SSB, aes(x = model, y = mean_bias, fill = model)) +
  geom_boxplot(alpha = 0.7, outlier.size = 1.5) +
  scale_fill_manual(values = model_colors) +
  scale_x_discrete(labels = custom_x_labels) +
  geom_vline(xintercept = sep_xintercept, linetype = "dashed", color = "gray30", linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray30", linewidth = 0.8) + 
  annotate("text", x = length(bluefish_models_name) / 2 + 0.5, y = max(recdisc_models_SSB$mean_bias, na.rm = TRUE), 
           label = "Bluefish Models", fontface = "bold", vjust = -0.5) +
  annotate("text", x = length(bluefish_models_name) + (length(scup_models_names) / 2) + 0.5, y = max(recdisc_models_SSB$mean_bias, na.rm = TRUE), 
           label = "Scup Models", fontface = "bold", vjust = -0.5) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) + 
  labs(
    title = "Relative SSB Error Across Years: Rec Disc as Lengths",
    x = "Model Name",
    y = "Relative Residuals"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none" 
  )


# boxplot relative error F

ggplot(recdisc_models_F, aes(x = model, y = mean_bias, fill = model)) +
  geom_boxplot(alpha = 0.7, outlier.size = 1.5) +
  scale_fill_manual(values = model_colors) +
  scale_x_discrete(labels = custom_x_labels) +
  geom_vline(xintercept = sep_xintercept, linetype = "dashed", color = "gray30", linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray30", linewidth = 0.8) + 
  annotate("text", x = length(bluefish_models_name) / 2 + 0.5, y = max(recdisc_models_F$mean_bias, na.rm = TRUE), 
           label = "Bluefish Models", fontface = "bold", vjust = -0.5) +
  annotate("text", x = length(bluefish_models_name) + (length(scup_models_names) / 2) + 0.5, y = max(recdisc_models_F$mean_bias, na.rm = TRUE), 
           label = "Scup Models", fontface = "bold", vjust = -0.5) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) + 
  labs(
    title = "Relative F Error Across Years:  Rec Disc as Lengths",
    x = "Model Name",
    y = "Relative Residuals"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none" 
  )

#  boxplot relative error recruitment 

ggplot(recdisc_models_Recruitment, aes(x = model, y = mean_bias, fill = model)) +
  geom_boxplot(alpha = 0.7, outlier.size = 1.5) +
  scale_fill_manual(values = model_colors) +
  scale_x_discrete(labels = custom_x_labels) +
  geom_vline(xintercept = sep_xintercept, linetype = "dashed", color = "gray30", linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray30", linewidth = 0.8) + 
  annotate("text", x = length(bluefish_models_name) / 2 + 0.5, y = max(recdisc_models_Recruitment$mean_bias, na.rm = TRUE), 
           label = "Bluefish Models", fontface = "bold", vjust = -0.5) +
  annotate("text", x = length(bluefish_models_name) + (length(scup_models_names) / 2) + 0.5, y = max(recdisc_models_Recruitment$mean_bias, na.rm = TRUE), 
           label = "Scup Models", fontface = "bold", vjust = -0.5) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) + 
  labs(
    title = "Relative Rec Error Across Years:  Rec Disc as Lengths",
    x = "Model Name",
    y = "Relative Residuals"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none" 
  )

## time_varying vs time-invariant growth 

timevarying_scup_models <- readRDS("~/Desktop/WHAMdiscards/Sims/Trial5/scup_results_df_timevaryinggrowth.rds")
timevarying_bluefish_models <- readRDS("~/Desktop/WHAMdiscards/Sims/Trial5/bluefish_results_df_timevaryinggrowth.rds")

timevarying_models <- rbind(timevarying_scup_models, timevarying_bluefish_models)

timevarying_models_SSB <- timevarying_models %>% filter(metric == "SSB")
timevarying_models_F <- timevarying_models %>% filter(metric == "F")
timevarying_models_Recruitment <- timevarying_models %>% filter(metric == "Recruitment")

bluefish_models_name <- unique(timevarying_models_SSB$model[grep("bluefish", timevarying_models_SSB$model, ignore.case = TRUE)]) 
scup_models_names     <- unique(timevarying_models_SSB$model[grep("scup", timevarying_models_SSB$model, ignore.case = TRUE)])

sep_xintercept <- length(scup_models_names) + 0.5

model_colors <- c(
  setNames(rep("steelblue", length(bluefish_models_name)), bluefish_models_name),
  setNames(rep("gold", length(scup_models_names)), scup_models_names)
)

custom_x_labels <- c(
    "bluefish_combined_VBgrowth1" = "VB growth 1",
    "bluefish_combined_VBgrowth2" = "VB growth 2",
    "bluefish_combined_VBgrowth1_rek" = "VB growth 1 k iid_y",
    "bluefish_combined_VBgrowth2_rek" = "VB growth 2 k iid_y",
    "bluefish_combined_VBgrowth2_reLinf" = "VB growth 2 Linf iid_y",
    "scup_split_VBgrowth1" = "VB growth 1",
    "scup_split_VBgrowth2" = "VB growth 2",
    "scup_split_VBgrowth1_rek" = "VB growth 1 k iid_y",
    "scup_split_VBgrowth2_rek" = "VB growth 2 k iid_y",
    "scup_split_VBgrowth2_reLinf" = "VB growth 2 Linf iid_y"
)

# boxplot relative error SSB

ggplot(timevarying_models_SSB, aes(x = model, y = mean_bias, fill = model)) +
  geom_boxplot(alpha = 0.7, outlier.size = 1.5) +
  scale_fill_manual(values = model_colors) +
  scale_x_discrete(labels = custom_x_labels) +
  geom_vline(xintercept = sep_xintercept, linetype = "dashed", color = "gray30", linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray30", linewidth = 0.8) + 
  annotate("text", x = length(bluefish_models_name) / 2 + 0.5, y = max(timevarying_models_SSB$mean_bias, na.rm = TRUE), 
           label = "Bluefish Models", fontface = "bold", vjust = -0.5) +
  annotate("text", x = length(bluefish_models_name) + (length(scup_models_names) / 2) + 0.5, y = max(timevarying_models_SSB$mean_bias, na.rm = TRUE), 
           label = "Scup Models", fontface = "bold", vjust = -0.5) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) + 
  labs(
    title = "Relative SSB Error Across Years: Time varying growth pars",
    x = "Model Name",
    y = "Relative Residuals"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none" 
  )


# boxplot relative error F

ggplot(timevarying_models_F, aes(x = model, y = mean_bias, fill = model)) +
  geom_boxplot(alpha = 0.7, outlier.size = 1.5) +
  scale_fill_manual(values = model_colors) +
  scale_x_discrete(labels = custom_x_labels) +
  geom_vline(xintercept = sep_xintercept, linetype = "dashed", color = "gray30", linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray30", linewidth = 0.8) + 
  annotate("text", x = length(bluefish_models_name) / 2 + 0.5, y = max(timevarying_models_F$mean_bias, na.rm = TRUE), 
           label = "Bluefish Models", fontface = "bold", vjust = -0.5) +
  annotate("text", x = length(bluefish_models_name) + (length(scup_models_names) / 2) + 0.5, y = max(timevarying_models_F$mean_bias, na.rm = TRUE), 
           label = "Scup Models", fontface = "bold", vjust = -0.5) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) + 
  labs(
    title = "Relative F Error Across Years:  Time varying growth pars",
    x = "Model Name",
    y = "Relative Residuals"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none" 
  )

#  boxplot relative error recruitment 

ggplot(timevarying_models_Recruitment, aes(x = model, y = mean_bias, fill = model)) +
  geom_boxplot(alpha = 0.7, outlier.size = 1.5) +
  scale_fill_manual(values = model_colors) +
  scale_x_discrete(labels = custom_x_labels) +
  geom_vline(xintercept = sep_xintercept, linetype = "dashed", color = "gray30", linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray30", linewidth = 0.8) + 
  annotate("text", x = length(bluefish_models_name) / 2 + 0.5, y = max(timevarying_models_Recruitment$mean_bias, na.rm = TRUE), 
           label = "Bluefish Models", fontface = "bold", vjust = -0.5) +
  annotate("text", x = length(bluefish_models_name) + (length(scup_models_names) / 2) + 0.5, y = max(timevarying_models_Recruitment$mean_bias, na.rm = TRUE), 
           label = "Scup Models", fontface = "bold", vjust = -0.5) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) + 
  labs(
    title = "Relative Rec Error Across Years:  Time varying growth pars",
    x = "Model Name",
    y = "Relative Residuals"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none" 
  )

## marginal age-length compositions vs. CAAL

scup_models <- readRDS("~/Desktop/WHAMdiscards/Sims/Trial7/scup_results_df_CAAL.rds")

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
  "scup_split_agestructured" = "Age structured",
  "scup_split_VBgrowth1" = "VB growth 1",
  "scup_split_VBgrowth2" = "VB growth 2",
  "scup_split_Richards1" = "Richards 1",
  "scup_split_Richards2" = "Richards 2", 
  "scup_split_VBgrowth1_CAAL" = "VB growth 1 CAAL",
  "scup_split_VBgrowth2_CAAL" = "VB growth 2 CAAL",
  "scup_split_Richards1_CAAL" = "Richards 1 CAAL",
  "scup_split_Richards2_CAAL" = "Richards 2 CAAL", 

  "scup_combined_agestructured" = "Age structured",
  "scup_combined_VBgrowth1" = "VB growth 1",
  "scup_combined_VBgrowth2" = "VB growth 2",
  "scup_combined_Richards1" = "Richards 1",
  "scup_combined_Richards2" = "Richards 2", 
  "scup_combined_VBgrowth1_CAAL" = "VB growth 1 CAAL",
  "scup_combined_VBgrowth2_CAAL" = "VB growth 2 CAAL",
  "scup_combined_Richards1_CAAL" = "Richards 1 CAAL",
  "scup_combined_Richards2_CAAL" = "Richards 2 CAAL"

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

# notes

## some of the sims for the bluefish models are really screwed
## scup are better except for richards_combined_2 where a few simulations failed; updated Richards2 performed better

## Trial 3: 
## at least one model less biased than age-structured for almost every metric for both stocks
## scup models have harder time estimating realistic growth parameters but perform better in simulation than bluefish
## retrospective patterns similar across different model configs; having RE on NAA seems to have bigger effect than age vs. length; lowest retros from mohn's rho standpoint aren't necessarily the best, just the least ordered
## generally greater differences between bluefish models than scup models

## bluefish combined and split had similar performance for SSB, except nonpar LAA 1
## bluefish split nonpar LAA 1, LAA2 and Richards 1 had bad performance for F
## bluefish split and combined had similar performance for recruitment 
## scup combined and split had similar performance for SSB but split more likely to be biased, combined more precise but more likely to be very biased for F although both were biased, similar performance for recruitment but some models didn't perform well
## bluefish combined models were more precise but more likely to be very biased for SSB than scup combined, scup combined more biased for F, similar for recruitment
## bluefish split models were more precise but more likely to be very biased for SSB than scup split, same with F, recruitment very similar 

## Trial 4
## so far seems like sims are a lot more cooperative, especially bluefish; still some NAs in a couple scup configurations
## seems like not really any bluefish failures here
## seems like for bluefish age structured performs a lot more poorly than most of the length structured; for scup it's more all over the place
