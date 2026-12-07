
# code for reconstructing scup commercial length compositions from alk and age comps 
# this is such a pain we really should just have the commercial length composition data! 

### loop 
library(dplyr)
library(tidyr)

### scup alk ###
scup_alk <- readRDS("~/Desktop/WHAMdiscards/scupdata/alk_mrip.rds")

alk <- scup_alk$v_sv_auto_alk_join_o %>% filter(YEAR >= 1984) %>%
  select(SEASON, YEAR, LENGTH, NO_AT_LENGTH, AGE, PROP_AT_AGE)

library("wham", lib.loc = "~/Desktop/WHAM/WHAMgrowth")
asap3 <- read_asap3_dat("~/Desktop/WHAMdiscards/scupdata/MTA2023_NEWSET_ESS_V1_1984.dat")

caa_commland <- asap3$dat$CAA_mats[[1]] 

caa_commdisc <- asap3$dat$CAA_mats[[2]]

min(alk$LENGTH) #1
max(alk$LENGTH) #45
min(alk$AGE) #0
max(alk$AGE) #18

# function for converting CAA to CAL 
convert_caa_to_cal_exact <-function(alk_df, caa_matrix, start_year = 1984) {
  
  # get rid of 2020 and replace with average of 2019 and 2021
  if (!2020 %in% alk_df$YEAR && all(c(2019, 2021) %in% alk_df$YEAR)) {
    
    alk_19_21 <- alk_df %>%
      filter(YEAR %in% c(2019, 2021)) %>%
      mutate(cell_count = PROP_AT_AGE * NO_AT_LENGTH) %>%
      group_by(YEAR, LENGTH, AGE) %>%
      summarise(annual_cell_count = sum(cell_count, na.rm = TRUE), .groups = "drop")
    
    alk_2020_imputed <- alk_19_21 %>%
      group_by(LENGTH, AGE) %>%
      summarise(cell_count = mean(annual_cell_count, na.rm = TRUE), .groups = "drop") %>%
      mutate(
        YEAR = 2020,
        SEASON = "IMPUTED",
        NO_AT_LENGTH = cell_count, 
        PROP_AT_AGE = 1             
      )
    
    alk_df <- bind_rows(alk_df, alk_2020_imputed)
  }
  
  # assign year and age names to CAA matrix
  years <- seq(start_year, length.out = nrow(caa_matrix))
  ages  <- 0:(ncol(caa_matrix) - 1) 
  dimnames(caa_matrix) <- list(YEAR = years, AGE = ages)
  
  # tidy matrix 
  caa_df <- as.data.frame(caa_matrix) %>%
    tibble::rownames_to_column(var = "YEAR") %>%
    pivot_longer(-YEAR, names_to = "AGE", values_to = "CAA") %>%
    mutate(
      YEAR = as.integer(YEAR),
      AGE  = as.numeric(AGE)
    )
  
  #pool Seasons and derive annual forward alk P(L | A, Y)
  alk_annual_forward <- alk_df %>%
    mutate(cell_count = PROP_AT_AGE * NO_AT_LENGTH) %>%
    group_by(YEAR, LENGTH, AGE) %>%
    summarise(annual_cell_count = sum(cell_count, na.rm = TRUE), .groups = "drop_last") %>%
    group_by(YEAR, AGE) %>%
    mutate(
      total_age_n = sum(annual_cell_count, na.rm = TRUE),
      p_L_given_A = if_else(total_age_n > 0, annual_cell_count / total_age_n, 0)
    ) %>%
    ungroup() %>%
    select(YEAR, LENGTH, AGE, p_L_given_A)
  
  # multiply CAA by forward ALK and agggregate to CAL
  cal_long <- alk_annual_forward %>%
    inner_join(caa_df, by = c("YEAR", "AGE")) %>%
    mutate(cell_catch = CAA * p_L_given_A) %>%
    group_by(YEAR, LENGTH) %>%
    summarise(CATCH_AT_LENGTH = sum(cell_catch, na.rm = TRUE), .groups = "drop")
  
  # pivot to matrix as CAL 
  cal_matrix <- cal_long %>%
    arrange(YEAR, LENGTH) %>%
    pivot_wider(
      id_cols = YEAR,
      names_from = LENGTH,
      values_from = CATCH_AT_LENGTH,
      values_fill = 0
    ) %>%
    tibble::column_to_rownames("YEAR") %>%
    as.matrix()
  
  numeric_length_order <- order(as.numeric(colnames(cal_matrix)))
  cal_matrix <- cal_matrix[, numeric_length_order, drop = FALSE]
  
  # convert to PAL 
  pal_matrix <- sweep(cal_matrix, 1, rowSums(cal_matrix), FUN = "/")
  
  return(list(
    catch_at_length = cal_matrix,
    prop_at_length  = pal_matrix
  ))
}

caa_commland_results <- convert_caa_to_cal_exact(alk_df = alk, caa_matrix = caa_commland, start_year = 1984)
caa_commland_results_sum <- caa_commland_results$catch_at_length
caa_commland_results_prop <- caa_commland_results$prop_at_length

caa_commdisc_results <- convert_caa_to_cal_exact(alk_df = alk, caa_matrix = caa_commdisc, start_year = 1984)
caa_comdisc_results_sum <- caa_commdisc_results$catch_at_length
caa_comdisc_results_prop <- caa_commdisc_results$prop_at_length

# make into 2cm bins
process_2cm_bins <- function(mat) {
  
  df_long <- as.data.frame(mat) %>%
    tibble::rownames_to_column(var = "YEAR") %>%
    pivot_longer(-YEAR, names_to = "LENGTH", values_to = "VAL") %>%
    mutate(LENGTH = as.numeric(LENGTH)) %>%
    # drop length bin 1
    filter(LENGTH >= 2) %>%
    # assign 2cm bins
    mutate(BIN_2CM = floor(LENGTH / 2) * 2)
  
  # sum counts or initial proportions by 2 cm bin
  df_grouped <- df_long %>%
    group_by(YEAR, BIN_2CM) %>%
    summarise(VAL_2CM = sum(VAL, na.rm = TRUE), .groups = "drop")
  
  # pivot into matrix
  mat_2cm <- df_grouped %>%
    arrange(as.numeric(YEAR), BIN_2CM) %>%
    pivot_wider(
      id_cols = YEAR,
      names_from = BIN_2CM,
      values_from = VAL_2CM,
      values_fill = 0
    ) %>%
    tibble::column_to_rownames("YEAR") %>%
    as.matrix()
  
  numeric_bin_order <- order(as.numeric(colnames(mat_2cm)))
  mat_2cm <- mat_2cm[, numeric_bin_order, drop = FALSE]
  colnames(mat_2cm) <- as.character(colnames(mat_2cm))
  
  # re-normalize rows to ensure proportions sum strictly to 1 after dropping length 1
  prop_2cm <- sweep(mat_2cm, 1, rowSums(mat_2cm), FUN = "/")
  
  return(list(
    sum_2cm  = mat_2cm,
    prop_2cm = prop_2cm
  ))
}

# apply rebinning 
commland_2cm <- process_2cm_bins(caa_commland_results_sum)
caa_commland_results_sum  <- commland_2cm$sum_2cm
caa_commland_results_prop <- commland_2cm$prop_2cm

comdisc_2cm <- process_2cm_bins(caa_comdisc_results_sum)
caa_comdisc_results_sum  <- comdisc_2cm$sum_2cm
caa_comdisc_results_prop <- comdisc_2cm$prop_2cm
ncol(caa_comdisc_results_prop)

## notes 
# looks like scup has seasonal alk; since we don't have seasonal age comps we should form cumulative annual alks then merge
# ages start at 0 instead of 1, so 0-7 is equivalent to wham 1-8 
# max age is 18 so we need to stack the plus groups at 8+ 
