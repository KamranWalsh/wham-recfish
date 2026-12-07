
# code for calculating catch-at-length and forming WHAM input file for bluefish data
# combined fleet and split fleet, with rec landings and rec discards assumed to have same WAA

library("wham", lib.loc = "~/Desktop/WHAM/WHAMgrowth")
library(ggplot2)
library(readxl)
library(dplyr)
library(readr) 
library(dplyr) 
library(tidyr) 
library(stringr) 
library(purrr)
library(data.table)

##############################################################
######### recreational landings and discards COMBINED ########
##############################################################

#read in seasonal L-W parameters 

LW_half1 <- tibble(
  HALF = 1, a = 0.00001288211, b = 2.983707
)

LW_half2 <- tibble(
  HALF = 2, a = 0.00001233176, b = 3.019130
)

#table of seasonal L-W
LW_bound <- rbind(LW_half1,LW_half2) %>%
  mutate(HALF = as.character(HALF)) #this can be changed depending on what HALF is in other dataframes

############### RECREATIONAL CATCH-AT-LENGTH #################

#2.0 DATA SECTION ##########################################

## 2.1 read recreational landings ----
recland_num <- read_excel("~/Desktop/WHAMdiscards/bluefishdata/bluefish_ab1.xlsx", sheet = "Numbers")
recland_num$`Total Harvest (A+B1)` <- as.numeric(recland_num$`Total Harvest (A+B1)`) #NAs are the ones that are missing and labeled as "." in file 

## 2.2 read recreational discards (only have b2 by count) ----
recdisc_num <- read_excel("~/Desktop/WHAMdiscards/bluefishdata/bluefish_b2.xlsx", sheet = "Discards(Number)")
recdisc_num$`Released Alive (B2)` <- as.numeric(recdisc_num$`Released Alive (B2)`) #not sure why this entered as numeric; missing value 1615 (1616 in excel) already read as NA

## 2.3 read length frequency data ----
reclen <-  read.csv("~/Desktop/WHAMdiscards/bluefishdata/BLF_RECLEN_1985_2024.csv")

#get min and max length bins 
minlengthbin <- min(reclen$LENGTH)-1 #2 
maxlengthbin <- max(reclen$LENGTH) #100

# 3.0 CALCULATE RECREATIONAL LANDINGS AT LENGTH #########

## 3.1 stratify by region and season ########

#stratify data  
recland_num_strat <- recland_num %>%
  mutate(STATE_clean = str_squish(State),  
         HALF_clean = str_squish(Wave),
         REGION = ifelse(STATE_clean %in% c("MAINE", "NEW HAMPSHIRE", "MASSACHUSETTS", "RHODE ISLAND",
                                            "CONNECTICUT", "NEW YORK", "NEW JERSEY", "DELAWARE", 
                                            "MARYLAND", "VIRGINIA"),"NORTH","SOUTH"),
         HALF = ifelse(HALF_clean %in% c("JANUARY/FEBRUARY", "MARCH/APRIL", "MAY/JUNE"),"1","2")) %>%
  group_by(Year, REGION, HALF) %>%
  summarise(TOTAL_NUM_LAND = sum(`Total Harvest (A+B1)`, na.rm = TRUE)) %>%
  ungroup() %>%
  rename(YEAR = Year)

#get ab1 length frequencies stratified by region and season 
reclen_ab1_strat <- reclen %>%
  filter(DISPOSITION == "HARVEST") %>%
  mutate(REGION = ifelse(STATE %in% c("ME","NH","MA","RI","CT","DE","NY","NJ","MD","VA"), "NORTH","SOUTH")) %>%
  group_by(YEAR, LENGTH, HALF, REGION) %>% 
  summarise(LENGTH_FREQ = sum(NUMBER), .groups = "drop") %>%
  complete(
    YEAR,
    HALF,
    REGION,
    LENGTH = minlengthbin:maxlengthbin,
    fill = list(LENGTH_FREQ = 0)
  ) %>%
  ungroup() %>%
  group_by(YEAR) %>%
  fill(HALF, REGION, .direction = "downup") %>%
  ungroup()

#make figures from WP and assessment report 

#pooled
reclen_ab1_strat_plot <- reclen_ab1_strat %>%
  group_by(LENGTH) %>%
  summarise(TOTALLENGTHBIN = sum(LENGTH_FREQ), .groups = "drop") %>%
  mutate(proportion = TOTALLENGTHBIN/sum(TOTALLENGTHBIN))

plot(reclen_ab1_strat_plot$proportion~reclen_ab1_strat_plot$LENGTH, type = "h", lwd = 2)

#by region and season 
north1 <- reclen_ab1_strat %>% filter(REGION == "NORTH", HALF == 1) %>%
  group_by(LENGTH) %>%
  summarise(TOTALLENGTHBIN = sum(LENGTH_FREQ), .groups = "drop") %>%
  mutate(proportion = TOTALLENGTHBIN/sum(TOTALLENGTHBIN))

north2 <- reclen_ab1_strat %>% filter(REGION == "NORTH", HALF == 2) %>%
  group_by(LENGTH) %>%
  summarise(TOTALLENGTHBIN = sum(LENGTH_FREQ), .groups = "drop") %>%
  mutate(proportion = TOTALLENGTHBIN/sum(TOTALLENGTHBIN))

south1 <- reclen_ab1_strat %>% filter(REGION == "SOUTH", HALF == 1) %>%
  group_by(LENGTH) %>%
  summarise(TOTALLENGTHBIN = sum(LENGTH_FREQ), .groups = "drop") %>%
  mutate(proportion = TOTALLENGTHBIN/sum(TOTALLENGTHBIN))

south2 <- reclen_ab1_strat %>% filter(REGION == "SOUTH", HALF == 2) %>%
  group_by(LENGTH) %>%
  summarise(TOTALLENGTHBIN = sum(LENGTH_FREQ), .groups = "drop") %>%
  mutate(proportion = TOTALLENGTHBIN/sum(TOTALLENGTHBIN))

plot(north1$proportion ~ north1$LENGTH, type = "h", lwd = 2)
plot(north2$proportion ~ north2$LENGTH, type = "h", lwd = 2)
plot(south1$proportion ~ south1$LENGTH, type = "h", lwd = 2)
plot(south2$proportion ~ south2$LENGTH, type = "h", lwd = 2)

#calculate catch-at-length of recreational landings using region-season length frequencies <- not necessary if ab1s are already expanded
recland_catchatlength_strat <- reclen_ab1_strat %>%
  mutate(HALF = as.character(HALF)) %>%
  left_join(recland_num_strat, by = c("YEAR", "REGION", "HALF")) %>% # add dataframe
  group_by(YEAR, REGION, HALF) %>% 
  mutate(p = LENGTH_FREQ/sum(LENGTH_FREQ)) %>% #calculate proportion at length for each year, season/region
  ungroup() %>%
  mutate(catchatlength_land = p * TOTAL_NUM_LAND)

sum(recland_catchatlength_strat$catchatlength_land)

test <- recland_catchatlength_strat %>% filter(YEAR == 1985)

## 3.2 calculate aggregate biomass of recreational landings from catch-at-length and seasonal L-W parameters ----
recland_year_aggregate_ab1_strat <- recland_catchatlength_strat %>%
  left_join(LW_bound, by = "HALF") %>% #join data frame
  mutate(w_mean = a * (LENGTH^b)) %>% #convert each length bin to mean weight 
  mutate(recland_biomass_kg = catchatlength_land * w_mean) %>% # convert catch in numbers to catch in weight (kg)
  group_by(YEAR) %>%
  summarise(TOTAL_KGS_LAND = sum(recland_biomass_kg, na.rm = TRUE),
            TOTAL_MT_LAND = sum(recland_biomass_kg, na.rm = TRUE)/1000) %>% #divide by 1000 to get to mt
  ungroup()

#this method is probably more appropriate <- I do wonder where those extra observations in MRIP catch are coming from that aren't represented in expanded length frequencies
recland_year_aggregate_ab1_strat <- reclen_ab1_strat %>%
  mutate(HALF = as.character(HALF)) %>%
  left_join(LW_bound, by = "HALF") %>% #join data frame
  mutate(w_mean = a * (LENGTH^b)) %>% #convert each length bin to mean weight 
  mutate(recland_biomass_kg = LENGTH_FREQ * w_mean) %>% # convert catch in numbers to catch in weight (kg)
  group_by(YEAR) %>%
  summarise(TOTAL_KGS_LAND = sum(recland_biomass_kg, na.rm = TRUE),
            TOTAL_MT_LAND = sum(recland_biomass_kg, na.rm = TRUE)/1000) %>% #divide by 1000 to get to mt
  ungroup()

# 4.0 CALCULATE RECREATIONAL DISCARDS AT LENGTH #########

## 4.1 stratify by region and season ----

#stratify the data 
recdisc_num_strat <- recdisc_num %>%
  mutate(STATE_clean = str_squish(State),  
         HALF_clean = str_squish(Wave),
         REGION = ifelse(STATE_clean %in% c("MAINE", "NEW HAMPSHIRE", "MASSACHUSETTS", "RHODE ISLAND",
                                            "CONNECTICUT", "NEW YORK", "NEW JERSEY", "DELAWARE", 
                                            "MARYLAND", "VIRGINIA"),"NORTH","SOUTH"),
         HALF = ifelse(HALF_clean %in% c("JANUARY/FEBRUARY", "MARCH/APRIL", "MAY/JUNE"),"1","2")) %>%
  group_by(Year, REGION, HALF) %>%
  summarise(TOTAL_NUM_DISC_B2 = sum(`Released Alive (B2)`, na.rm = TRUE),
            TOTAL_NUM_DISC = TOTAL_NUM_DISC_B2*0.094) %>%
  ungroup() %>%
  rename(YEAR = Year)

#calculate discards at length 

#get b2 length frequencies stratified by region and season 
reclen_b2_strat <- reclen %>%
  filter(DISPOSITION == "RELEASE") %>%
  group_by(YEAR, LENGTH, HALF, REGION) %>% 
  summarise(LENGTH_FREQ = sum(NUMBER), .groups = "drop") %>%
  complete(
    YEAR,
    HALF,
    REGION,
    LENGTH = minlengthbin:maxlengthbin,
    fill = list(LENGTH_FREQ = 0)
  ) %>%
  ungroup() %>%
  group_by(YEAR) %>%
  fill(HALF, REGION, .direction = "downup") %>%
  ungroup()

#View(reclen_b2_strat %>% filter(YEAR == 1985))

#make figures from WP and assessment report 

#pooled
reclen_b2_strat_plot <- reclen_b2_strat %>%
  group_by(LENGTH) %>%
  summarise(TOTALLENGTHBIN = sum(LENGTH_FREQ), .groups = "drop") %>%
  mutate(proportion = TOTALLENGTHBIN/sum(TOTALLENGTHBIN)) %>%
  ungroup()

plot(reclen_b2_strat_plot$proportion~reclen_b2_strat_plot$LENGTH, type = "h", lwd = 2)

#by region and season 
north1 <- reclen_b2_strat %>% filter(REGION == "NORTH", HALF == 1) %>%
  group_by(LENGTH) %>%
  summarise(TOTALLENGTHBIN = sum(LENGTH_FREQ), .groups = "drop") %>%
  mutate(proportion = TOTALLENGTHBIN/sum(TOTALLENGTHBIN)) %>%
  ungroup()

north2 <- reclen_b2_strat %>% filter(REGION == "NORTH", HALF == 2) %>%
  group_by(LENGTH) %>%
  summarise(TOTALLENGTHBIN = sum(LENGTH_FREQ), .groups = "drop") %>%
  mutate(proportion = TOTALLENGTHBIN/sum(TOTALLENGTHBIN)) %>%
  ungroup()

south1 <- reclen_b2_strat %>% filter(REGION == "SOUTH", HALF == 1) %>%
  group_by(LENGTH) %>%
  summarise(TOTALLENGTHBIN = sum(LENGTH_FREQ), .groups = "drop") %>%
  mutate(proportion = TOTALLENGTHBIN/sum(TOTALLENGTHBIN)) %>%
  ungroup()

south2 <- reclen_b2_strat %>% filter(REGION == "SOUTH", HALF == 2) %>%
  group_by(LENGTH) %>%
  summarise(TOTALLENGTHBIN = sum(LENGTH_FREQ), .groups = "drop") %>%
  mutate(proportion = TOTALLENGTHBIN/sum(TOTALLENGTHBIN)) %>%
  ungroup()

plot(north1$proportion ~ north1$LENGTH, type = "h", lwd = 2)
plot(north2$proportion ~ north2$LENGTH, type = "h", lwd = 2)
plot(south1$proportion ~ south1$LENGTH, type = "h", lwd = 2)
plot(south2$proportion ~ south2$LENGTH, type = "h", lwd = 2)

## 4.2 apply borrowing logic ----

#borrow cumulative length vector when number of release observations in a year, region, and season < 30 

reclen_b2_strat_cumulative_north1 <- reclen_b2_strat %>%
  filter(REGION == "NORTH", HALF == 1) %>%
  group_by(LENGTH) %>%
  summarise(TOTALLENGTHBIN = sum(LENGTH_FREQ), .groups = "drop") %>%
  mutate(proportion = TOTALLENGTHBIN/sum(TOTALLENGTHBIN)) %>%
  ungroup()

reclen_b2_strat_cumulative_north2 <- reclen_b2_strat %>%
  filter(REGION == "NORTH", HALF == 2) %>%
  group_by(LENGTH) %>%
  summarise(TOTALLENGTHBIN = sum(LENGTH_FREQ), .groups = "drop") %>%
  mutate(proportion = TOTALLENGTHBIN/sum(TOTALLENGTHBIN)) %>%
  ungroup()

reclen_b2_strat_cumulative_south1 <- reclen_b2_strat %>%
  filter(REGION == "SOUTH", HALF == 1) %>%
  group_by(LENGTH) %>%
  summarise(TOTALLENGTHBIN = sum(LENGTH_FREQ), .groups = "drop") %>%
  mutate(proportion = TOTALLENGTHBIN/sum(TOTALLENGTHBIN)) %>%
  ungroup()

reclen_b2_strat_cumulative_south2 <- reclen_b2_strat %>%
  filter(REGION == "SOUTH", HALF == 2) %>%
  group_by(LENGTH) %>%
  summarise(TOTALLENGTHBIN = sum(LENGTH_FREQ), .groups = "drop") %>%
  mutate(proportion = TOTALLENGTHBIN/sum(TOTALLENGTHBIN)) %>%
  ungroup()

reclen_b2_strat_cumulative_bound <- bind_rows(
  reclen_b2_strat_cumulative_north1 %>% mutate(REGION = "NORTH",HALF = 1),
  reclen_b2_strat_cumulative_north2 %>% mutate(REGION = "NORTH",HALF = 2),
  reclen_b2_strat_cumulative_south1 %>% mutate(REGION = "SOUTH", HALF = 1),
  reclen_b2_strat_cumulative_south2 %>% mutate(REGION = "SOUTH", HALF = 2)
) 

#find years, regions, and seasons with <30 observations
lowvalues <- reclen_b2_strat %>%
  filter(YEAR >= 1985) %>%
  group_by(YEAR, HALF, REGION) %>%
  summarise(total_lenfreq = sum(LENGTH_FREQ, na.rm = TRUE), .groups = "drop") %>%
  filter(total_lenfreq < 30)
lowvalues

#replace <30 observation groups with cumulative vector
reclen_b2_strat_updated <- reclen_b2_strat %>%
  left_join(lowvalues %>%
              select(YEAR, HALF, REGION) %>%
              mutate(replace_flag = TRUE), 
            by = c("YEAR", "HALF", "REGION"
            )) %>%
  left_join(reclen_b2_strat_cumulative_bound %>%
              rename(FREQ_POOL = TOTALLENGTHBIN),
            by = c("REGION","LENGTH", "HALF")) %>%
  mutate(
    LENGTH_FREQ = case_when(
      replace_flag == TRUE ~ FREQ_POOL, 
      TRUE ~ LENGTH_FREQ 
    )
  ) %>%
  select(-replace_flag, -proportion)

## 4.3 recreational discard catch-at-length expansion ----

#calculate catch-at-length of recreational discards using region-season length frequencies
recdisc_catchatlength_strat <- reclen_b2_strat_updated %>%
  filter(YEAR >= 1985) %>% #don't need anything less than that
  mutate(HALF = as.character(HALF)) %>%
  left_join(recdisc_num_strat, by = c("YEAR", "REGION", "HALF")) %>% # add dataframe
  group_by(YEAR, REGION, HALF) %>% 
  mutate(p = LENGTH_FREQ/sum(LENGTH_FREQ)) %>% #calculate proportion at length for each year
  replace(is.na(.), 0) %>% #maybe this needs to be moved up so we don't have NAs
  ungroup() %>%
  mutate(catchatlength_disc = p * TOTAL_NUM_DISC)

## 4.4 calculate aggregate biomass of recreational discards from catch-at-length and seasonal L-W parameters ----
recdisc_year_aggregate_b2_strat <- recdisc_catchatlength_strat %>%
  left_join(LW_bound, by = "HALF") %>% #join data frame
  mutate(w_mean = a * (LENGTH^b)) %>% #convert each length bin to mean weight 
  mutate(recdisc_biomass_kg = catchatlength_disc * w_mean) %>% # convert catch in numbers to catch in weight (kg)
  group_by(YEAR) %>%
  summarise(TOTAL_KGS_DISC = sum(recdisc_biomass_kg, na.rm = TRUE),
            TOTAL_MT_DISC = sum(recdisc_biomass_kg, na.rm = TRUE)/1000) %>% #divide by 1000 to get to mt
  ungroup()

# 5.0 CALCULATE RECREATIONAL CATCH AT LENGTH #############

## 5.1 calculate overall recreational catch-at-length from landings and discards ----
recdisc_catchatlength_strat_combined <- recdisc_catchatlength_strat %>%
  group_by(YEAR, LENGTH) %>%
  summarise(catchatlength_disc_total = sum(catchatlength_disc, na.rm = TRUE)) 

recland_catchatlength_strat_combined <- recland_catchatlength_strat %>%
  group_by(YEAR, LENGTH) %>%
  summarise(catchatlength_land_total = sum(catchatlength_land, na.rm = TRUE))

reccatchatlength_combined <- recdisc_catchatlength_strat_combined %>%
  left_join(recland_catchatlength_strat_combined, by = c("YEAR", "LENGTH")) %>%
  mutate(catchatlength_total = catchatlength_disc_total+catchatlength_land_total)

## 5.2 calculate aggregate recreational biomass  ----
reccatch_biomass_strat <- recdisc_year_aggregate_b2_strat %>% 
  left_join(recland_year_aggregate_ab1_strat, by = "YEAR") %>%
  mutate(TOTAL_KGS_CATCH = TOTAL_KGS_DISC+TOTAL_KGS_LAND,
         TOTAL_MT_CATCH = TOTAL_MT_DISC+TOTAL_MT_LAND)
#View(reccatch_biomass_strat)

############### COMMERCIAL CATCH-AT-LENGTH #################

# Tony Wood code:

# load packages
using<-function(...) {
  libs<-unlist(list(...))
  req<-unlist(lapply(libs,require,character.only=TRUE))
  need<-libs[req==FALSE]
  n<-length(need)
  if(n>0){
    libsmsg<-if(n>2) paste(paste(need[1:(n-1)],collapse=", "),",",sep="") else need[1]
    print(libsmsg)
    if(n>1){
      libsmsg<-paste(libsmsg," and ", need[n],sep="")
    }
    libsmsg<-paste("The following packages could not be found: ",libsmsg,"\n\r\n\rInstall missing packages?",collapse="")
    if(winDialog(type = c("yesno"), libsmsg)=="YES"){       
      install.packages(need)
      lapply(need,require,character.only=TRUE)
    }
  }
}

# Needed packages (add any other packages to the vector below)
using("here","tidyverse","reshape2","gt","gtExtras","ggtext","readxl", "openxlsx")


# DATA SECTION #####################################################################################

trm.yr<-2024

# 2.0 DATA LOADING & CONSTANTS ----
### Range of years

Years<-c(1985:trm.yr) #full time-series
Years2<-c(1989:trm.yr) #com discard time-series

### Enter seasonal L-W parameters

beta.s <- 2.983707
beta.f <- 3.019130
alpha.s <- 0.00001288211
alpha.f <- 0.00001233176

### Length Range and LW calculations

Lrange<-c(1:100)                                              ### vector of full length range
SpWt <- (alpha.s*Lrange^beta.s)*2.20462                       ### spring weight-at-length in lbs
FaWt <- (alpha.f*Lrange^beta.f)*2.20462                       ### fall weight-at-length in lbs

LW <- cbind(Lrange,SpWt,FaWt)
LW<-as.data.frame(LW)                                 ### data frame of seasonal weight-at-length in lbs

#Discard mortality rates

RDM<-0.094  #Recreational discard mortality
CDM<-0.32   #Commercial discard mortality


## 2.1 Read Commercial Landings ----
comland <- read_csv(here("~/Desktop/WHAMdiscards/bluefishdata", paste0("BLF_COMLAND_1982_", trm.yr, ".csv")), show_col_types = FALSE) %>%
  mutate(
    GROUP = case_when(
      STATE_POSTAL %in% c("ME", "NH", "MA", "RI", "CT", "NY", "NJ", "MD", "VA", "DE") ~ "M",
      STATE_POSTAL %in% c("NC", "SC", "GA") ~ "N",
      TRUE ~ "F" # The TRUE condition acts as a catch-all for everything else (e.g., FL)
    ),
    HALF = if_else(QTR <= 2, 1, 2)
  )

## 2.2 Process ME-VA (M) and NC-GA (N) Groups: same grouping (YEAR, QTR, MKT, GROUP) ----

clnd_mn <- comland %>%
  filter(GROUP %in% c("M", "N")) %>%
  group_by(YEAR, QTR, MKT, GROUP) %>%
  summarise(weight = sum(LIVE_POUNDS, na.rm = TRUE), .groups = "drop") %>%
  complete(YEAR, QTR, MKT, GROUP, fill = list(weight = 0)) # Generate all combinations and fill missing weights with 0 automatically

# Separate clnd.m and clnd.n as separate objects for downstream code:
clnd.m <- clnd_mn %>% filter(GROUP == "M")
clnd.n <- clnd_mn %>% filter(GROUP == "N")

## 2.3 Process FL (F) Group:  groups by HALF instead of QTR/MKT ----

clnd.f <- comland %>%
  filter(GROUP == "F") %>%
  group_by(YEAR, HALF, GROUP) %>%
  summarise(weight = sum(LIVE_POUNDS, na.rm = TRUE), .groups = "drop") %>%
  complete(YEAR, HALF, GROUP, fill = list(weight = 0)) # Generate all combinations and fill missing weights with 0 automatically

## 2.4 Read Commercial Discards ----
comdisc <- read_csv(here("~/Desktop/WHAMdiscards/bluefishdata", paste0("BLF_COMDISC_1989_", trm.yr, ".csv")), show_col_types = FALSE)

## 2.5 Process Quarterly Discards ----
cdis_quarterly <- comdisc %>%
  filter(GROUP %in% c("NORTH", "SOUTH")) %>%
  group_by(YEAR, QTR, GROUP) %>%
  summarise(weight = sum(`D2 (lbs)`, na.rm = TRUE), .groups = "drop") %>%
  complete(YEAR, QTR, GROUP, fill = list(weight = 0)) # Fill in missing combinations with 0 

# Separate regional objects for downstream code::
cdis.ne <- cdis_quarterly %>% filter(GROUP == "NORTH")
cdis.ma <- cdis_quarterly %>% filter(GROUP == "SOUTH")

## 2.6 Calculate Total Annual Discards and Dead Weight ----
total_cdis <- cdis_quarterly %>%
  group_by(YEAR) %>%
  summarise(weight_lbs = sum(weight, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    DEAD_weight_lbs = weight_lbs * CDM, # Calculate dead weight using CDM estimate
    weight_MT       = weight_lbs * 0.000453592, # Convert to MT
    DEAD_weight_MT  = DEAD_weight_lbs * 0.000453592 # Convert to MT
  )

# 3.0 RAW LENGTH DATA PROCESSING ---- ##############################################################

## 3.1 Load Length Data and Format Columns ----
comlen <- read_csv(here("~/Desktop/WHAMdiscards/bluefishdata", paste0("BLF_COMLEN_1985_", trm.yr, ".csv")), show_col_types = FALSE) %>%
  mutate(
    # Cleanly assign the GROUP based on state postal codes
    GROUP = case_when(
      ST %in% c("ME", "NH", "MA", "RI", "CT", "NY", "NJ", "MD", "VA", "DE") ~ "M",
      ST %in% c("NC", "SC", "GA") ~ "N",
      TRUE ~ "F"
    ),
    # Assign REGION based on the GROUP we just created
    REGION = if_else(GROUP == "M", "NORTH", "SOUTH"),
    # Convert Quarter (1-4) to Half-year (1-2)
    HALF = if_else(QTR <= 2, 1, 2)
  )

## 3.2 Aggregate Lengths: ME-VA and NC-GA ----
comlen_mn <- comlen %>%
  filter(GROUP %in% c("M", "N")) %>%
  # Summarize the existing count data first
  group_by(YEAR, MARKET, QTR, LENGTH, GROUP) %>%
  summarise(NUM = sum(COUNT, na.rm = TRUE), .groups = "drop") %>%
  # Generate all combinations and fill missing length counts with 0 automatically
  complete(YEAR, MARKET, QTR, LENGTH, GROUP, fill = list(NUM = 0))

# Split them back into distinct objects for your downstream code
comlen.m <- comlen_mn %>% filter(GROUP == "M")
comlen.n <- comlen_mn %>% filter(GROUP == "N")

## 3.3 Aggregate Lengths: Florida ----
comlen.f <- comlen %>%
  filter(GROUP == "F") %>%
  # Summarize the existing count data first
  group_by(YEAR, MARKET, HALF, LENGTH) %>%
  summarise(NUM = sum(COUNT, na.rm = TRUE), .groups = "drop") %>%
  # Generate all combinations and fill missing length counts with 0 automatically
  complete(YEAR, MARKET, HALF, LENGTH, fill = list(NUM = 0))


# 4.0 SPATIAL & TEMPORAL BORROWING ################################################################# 
## 4.1 Create Exact Vector Grid (M & N Groups) ----
grid_mn <- expand_grid(
  YEAR = Years,
  GROUP = c("M", "N"),
  MARKET = c("SMALL", "MEDIUM", "LARGE", "UNCL"),
  QTR = 1:4,
  LENGTH = 1:100
)

# Join actual data and pivot wide to create EXACTLY your base variables (SQ1, SQ2, etc.)
wide_mn <- grid_mn %>%
  left_join(comlen_mn, by = c("YEAR", "GROUP", "MARKET", "QTR", "LENGTH")) %>%
  mutate(NUM = replace_na(NUM, 0)) %>%
  mutate(COL_NAME = paste0(substr(MARKET, 1, 1), "Q", QTR)) %>%
  select(YEAR, GROUP, LENGTH, COL_NAME, NUM) %>%
  pivot_wider(names_from = COL_NAME, values_from = NUM)

## 4.2 Apply Borrowing Logic (M & N Groups) ----
final_mn <- wide_mn %>%
  group_by(YEAR, GROUP) %>%
  mutate(
    # Fallback pools
    Q1_ALL = SQ1 + MQ1 + LQ1 + UQ1, Q2_ALL = SQ2 + MQ2 + LQ2 + UQ2,
    Q3_ALL = SQ3 + MQ3 + LQ3 + UQ3, Q4_ALL = SQ4 + MQ4 + LQ4 + UQ4,
    H1_ALL = Q1_ALL + Q2_ALL, H2_ALL = Q3_ALL + Q4_ALL,
    ANN_ALL = H1_ALL + H2_ALL,
    
    # -- SMALL --
    S1 = SQ1, S1 = if(sum(S1) < 5) SQ2 else S1, S1 = if(sum(S1) < 5) SQ3 else S1,
    S1 = if(sum(S1) < 5) SQ4 else S1, S1 = if(sum(S1) < 5) Q1_ALL else S1,
    S1 = if(sum(S1) < 5) H1_ALL else S1, S1 = if(sum(S1) < 5) ANN_ALL else S1,
    
    S2 = SQ2, S2 = if(sum(S2) < 5) SQ1 else S2, S2 = if(sum(S2) < 5) SQ3 else S2,
    S2 = if(sum(S2) < 5) SQ4 else S2, S2 = if(sum(S2) < 5) Q2_ALL else S2,
    S2 = if(sum(S2) < 5) H1_ALL else S2, S2 = if(sum(S2) < 5) ANN_ALL else S2,
    
    S3 = SQ3, S3 = if(sum(S3) < 5) SQ4 else S3, S3 = if(sum(S3) < 5) SQ2 else S3,
    S3 = if(sum(S3) < 5) SQ1 else S3, S3 = if(sum(S3) < 5) Q3_ALL else S3,
    S3 = if(sum(S3) < 5) H2_ALL else S3, S3 = if(sum(S3) < 5) ANN_ALL else S3,
    
    S4 = SQ4, S4 = if(sum(S4) < 5) SQ3 else S4, S4 = if(sum(S4) < 5) SQ2 else S4,
    S4 = if(sum(S4) < 5) SQ1 else S4, S4 = if(sum(S4) < 5) Q4_ALL else S4,
    S4 = if(sum(S4) < 5) H2_ALL else S4, S4 = if(sum(S4) < 5) ANN_ALL else S4,
    
    # -- MEDIUM --
    M1 = MQ1, M1 = if(sum(M1) < 5) MQ2 else M1, M1 = if(sum(M1) < 5) MQ3 else M1,
    M1 = if(sum(M1) < 5) MQ4 else M1, M1 = if(sum(M1) < 5) Q1_ALL else M1,
    M1 = if(sum(M1) < 5) H1_ALL else M1, M1 = if(sum(M1) < 5) ANN_ALL else M1,
    
    M2 = MQ2, M2 = if(sum(M2) < 5) MQ1 else M2, M2 = if(sum(M2) < 5) MQ3 else M2,
    M2 = if(sum(M2) < 5) MQ4 else M2, M2 = if(sum(M2) < 5) Q2_ALL else M2,
    M2 = if(sum(M2) < 5) H1_ALL else M2, M2 = if(sum(M2) < 5) ANN_ALL else M2,
    
    M3 = MQ3, M3 = if(sum(M3) < 5) MQ4 else M3, M3 = if(sum(M3) < 5) MQ2 else M3,
    M3 = if(sum(M3) < 5) MQ1 else M3, M3 = if(sum(M3) < 5) Q3_ALL else M3,
    M3 = if(sum(M3) < 5) H2_ALL else M3, M3 = if(sum(M3) < 5) ANN_ALL else M3,
    
    M4 = MQ4, M4 = if(sum(M4) < 5) MQ3 else M4, M4 = if(sum(M4) < 5) MQ2 else M4,
    M4 = if(sum(M4) < 5) MQ1 else M4, M4 = if(sum(M4) < 5) Q4_ALL else M4,
    M4 = if(sum(M4) < 5) H2_ALL else M4, M4 = if(sum(M4) < 5) ANN_ALL else M4,
    
    # -- LARGE --
    L1 = LQ1, L1 = if(sum(L1) < 5) LQ2 else L1, L1 = if(sum(L1) < 5) LQ3 else L1,
    L1 = if(sum(L1) < 5) LQ4 else L1, L1 = if(sum(L1) < 5) Q1_ALL else L1,
    L1 = if(sum(L1) < 5) H1_ALL else L1, L1 = if(sum(L1) < 5) ANN_ALL else L1,
    
    L2 = LQ2, L2 = if(sum(L2) < 5) LQ1 else L2, L2 = if(sum(L2) < 5) LQ3 else L2,
    L2 = if(sum(L2) < 5) LQ4 else L2, L2 = if(sum(L2) < 5) Q2_ALL else L2,
    L2 = if(sum(L2) < 5) H1_ALL else L2, L2 = if(sum(L2) < 5) ANN_ALL else L2,
    
    L3 = LQ3, L3 = if(sum(L3) < 5) LQ4 else L3, L3 = if(sum(L3) < 5) LQ2 else L3,
    L3 = if(sum(L3) < 5) LQ1 else L3, L3 = if(sum(L3) < 5) Q3_ALL else L3,
    L3 = if(sum(L3) < 5) H2_ALL else L3, L3 = if(sum(L3) < 5) ANN_ALL else L3,
    
    L4 = LQ4, L4 = if(sum(L4) < 5) LQ3 else L4, L4 = if(sum(L4) < 5) LQ2 else L4,
    L4 = if(sum(L4) < 5) LQ1 else L4, L4 = if(sum(L4) < 5) Q4_ALL else L4,
    L4 = if(sum(L4) < 5) H2_ALL else L4, L4 = if(sum(L4) < 5) ANN_ALL else L4,
    
    # -- UNCLASSIFIED --
    U1 = UQ1, U1 = if(sum(U1) < 5) UQ2 else U1, U1 = if(sum(U1) < 5) UQ3 else U1,
    U1 = if(sum(U1) < 5) UQ4 else U1, U1 = if(sum(U1) < 5) Q1_ALL else U1,
    U1 = if(sum(U1) < 5) H1_ALL else U1, U1 = if(sum(U1) < 5) ANN_ALL else U1,
    
    U2 = UQ2, U2 = if(sum(U2) < 5) UQ1 else U2, U2 = if(sum(U2) < 5) UQ3 else U2,
    U2 = if(sum(U2) < 5) UQ4 else U2, U2 = if(sum(U2) < 5) Q2_ALL else U2,
    U2 = if(sum(U2) < 5) H1_ALL else U2, U2 = if(sum(U2) < 5) ANN_ALL else U2,
    
    U3 = UQ3, U3 = if(sum(U3) < 5) UQ4 else U3, U3 = if(sum(U3) < 5) UQ2 else U3,
    U3 = if(sum(U3) < 5) UQ1 else U3, U3 = if(sum(U3) < 5) Q3_ALL else U3,
    U3 = if(sum(U3) < 5) H2_ALL else U3, U3 = if(sum(U3) < 5) ANN_ALL else U3,
    
    U4 = UQ4, U4 = if(sum(U4) < 5) UQ3 else U4, U4 = if(sum(U4) < 5) UQ2 else U4,
    U4 = if(sum(U4) < 5) UQ1 else U4, U4 = if(sum(U4) < 5) Q4_ALL else U4,
    U4 = if(sum(U4) < 5) H2_ALL else U4, U4 = if(sum(U4) < 5) ANN_ALL else U4
  ) %>%
  ungroup()

## 4.3 Reshape M & N Vectors to Long Format ----
formatted_mn <- final_mn %>%
  select(YEAR, GROUP, LENGTH, S1:U4) %>%
  pivot_longer(cols = S1:U4, names_to = "STRATUM", values_to = "FINAL_NUM") %>%
  mutate(COL_NAME = paste0(GROUP, STRATUM)) %>%
  select(YEAR, LENGTH, COL_NAME, FINAL_NUM)

## 4.4 Apply Borrowing Logic (Florida Group) ----
grid_f <- expand_grid(YEAR = Years, HALF = 1:2, LENGTH = 1:100) %>%
  left_join(comlen.f %>% group_by(YEAR, HALF, LENGTH) %>% summarise(NUM=sum(NUM), .groups="drop"),
            by = c("YEAR", "HALF", "LENGTH")) %>%
  mutate(NUM = replace_na(NUM, 0)) %>%
  pivot_wider(names_from = HALF, names_prefix = "FH", values_from = NUM)

n_uncl <- final_mn %>%
  filter(GROUP == "N") %>%
  select(YEAR, LENGTH, U1, U2, U3, U4)

formatted_f <- grid_f %>%
  left_join(n_uncl, by = c("YEAR", "LENGTH")) %>%
  group_by(YEAR) %>%
  mutate(
    # Baseline temporal definitions
    FH1_BASE = if(YEAR[1] < 1992) U1 + U2 else FH1,
    FH2_BASE = if(YEAR[1] < 1992) U3 + U4 else FH2,
    
    # 1. Start with the baseline
    F1 = FH1_BASE, 
    # 2. If < 5 fish, try borrowing from Half 2
    F1 = if(sum(F1) < 5) FH2_BASE else F1,
    # 3. If STILL < 5 fish, borrow North Carolina's Half 1 (U1+U2)
    F1 = if(sum(F1) < 5) U1 + U2 else F1,
    
    # Apply identical 3-step safety net to Half 2
    F2 = FH2_BASE, 
    F2 = if(sum(F2) < 5) FH1_BASE else F2,
    F2 = if(sum(F2) < 5) U3 + U4 else F2
  ) %>%
  ungroup() %>%
  select(YEAR, LENGTH, F1, F2) %>%
  pivot_longer(cols = F1:F2, names_to = "COL_NAME", values_to = "FINAL_NUM")

## 4.5 Combine & Export to Legacy List Format ----
wide_comlen <- bind_rows(formatted_mn, formatted_f) %>%
  pivot_wider(names_from = COL_NAME, values_from = FINAL_NUM) %>%
  rename(LEN = LENGTH) %>%
  arrange(YEAR, LEN)

target_cols <- c(
  "LEN",
  paste0("M", rep(c("S", "M", "L", "U"), each = 4), 1:4),
  paste0("N", rep(c("S", "M", "L", "U"), each = 4), 1:4),
  "F1", "F2"
)

comlen_list <- split(wide_comlen, wide_comlen$YEAR)

comlen <- lapply(comlen_list, function(df) {
  yr <- df$YEAR[1]
  missing_cols <- setdiff(target_cols, colnames(df))
  if(length(missing_cols) > 0) df[missing_cols] <- 0
  
  df <- df %>% select(all_of(target_cols)) %>% as.data.frame()
  colnames(df)[-1] <- paste0(colnames(df)[-1], yr)
  return(df)
})

names(comlen) <- paste0("L", names(comlen))


# Quality Control: Check for Empty Length Vectors (Sum = 0)

# 1. Calculate column sums across all years elegantly
comlen.sums <- comlen %>%
  # map_dfr loops through the list and row-binds the results into a data frame
  map_dfr(~ {
    .x %>%
      # Sum all columns
      summarise(across(everything(), sum, na.rm = TRUE)) %>%
      # Automatically strip the 4-digit year from the column names
      rename_with(~ str_remove(.x, "\\d{4}$"))
  }, .id = "LIST_YEAR") %>%
  # Drop the LIST_YEAR identifier so we strictly match your original 35 columns
  select(-LIST_YEAR) %>%
  as.data.frame()

# 2. Identify any strata that summed to zero
find0 <- comlen.sums %>%
  # We only need to exclude the LEN column from our zero-check
  select(-LEN) %>%
  # Count how many zeroes exist in each column
  summarise(across(everything(), ~ sum(.x == 0))) %>%
  # Pivot to a clean, readable list
  pivot_longer(everything(), names_to = "STRATUM", values_to = "YEARS_WITH_ZERO") %>%
  # Filter to ONLY show the combinations that actually have problems
  filter(YEARS_WITH_ZERO > 0)

# Print the results
print(find0)


# CALCULATIONS SECTION ######################################################################
# 5.0 CATCH-AT-LENGTH EXPANSION ----
## 5.1 ME-VA Expansion ----
meva_long <- bind_rows(comlen, .id = "YEAR_STR") %>%
  # Extract numeric year from list names (e.g., "L1985" -> 1985)
  mutate(YEAR = as.numeric(str_extract(YEAR_STR, "\\d+"))) %>%
  # Keep only the LEN column and columns starting with "M"
  select(YEAR, LEN, starts_with("M")) %>%
  pivot_longer(cols = -c(YEAR, LEN), names_to = "STRATUM", values_to = "NUM") %>%
  # Parse the stratum names (e.g., "MS11985" -> Market "S", Quarter "1")
  mutate(
    MKT_CHAR = substr(STRATUM, 2, 2),
    QTR = as.numeric(substr(STRATUM, 3, 3)),
    MKT = case_when(
      MKT_CHAR == "S" ~ "SMALL",
      MKT_CHAR == "M" ~ "MEDIUM",
      MKT_CHAR == "L" ~ "LARGE",
      MKT_CHAR == "U" ~ "UNCL"
    ),
    HALF = if_else(QTR <= 2, 1, 2)
  )

# Add Length-Weights and Calculate Sample Weights (SW)
# Note: Ensure 'Lrange' matches the exact column name in your LW dataframe
sw_df <- meva_long %>%
  left_join(LW, by = c("LEN" = "Lrange")) %>% 
  mutate(
    # Q1/Q2 use Spring Wt, Q3/Q4 use Fall Wt
    WT = if_else(QTR <= 2, SpWt, FaWt),
    BIOMASS = NUM * WT
  ) %>%
  group_by(YEAR, MKT, QTR) %>%
  summarise(SW = sum(BIOMASS, na.rm = TRUE), .groups = "drop")

# Process Commercial Landings and Apply < 1989 Discard Rule
lnd_m <- clnd.m %>% select(YEAR, MKT, QTR, LND = 5)
disc_m <- cdis.ne %>% select(YEAR, QTR, DISC_WT = weight)

all_lnd_m <- lnd_m %>%
  left_join(disc_m, by = c("YEAR", "QTR")) %>%
  mutate(
    DISC_WT = replace_na(DISC_WT, 0),
    # If UNCL and 1989+, add (CDM * discards) to the landings. Otherwise use base landings.
    FINAL_LND = if_else(MKT == "UNCL" & YEAR >= 1989, LND + (CDM * DISC_WT), LND)
  ) %>%
  select(YEAR, MKT, QTR, FINAL_LND)

# Calculate Ratios, Expand Lengths, and Aggregate to Half-Year
expanded_meva <- meva_long %>%
  left_join(sw_df, by = c("YEAR", "MKT", "QTR")) %>%
  left_join(all_lnd_m, by = c("YEAR", "MKT", "QTR")) %>%
  mutate(
    # Protect against Infinity errors: if Landings or Sample Wt is 0/NA, ratio is 0
    RATIO = if_else(FINAL_LND == 0 | SW == 0 | is.na(SW) | is.na(FINAL_LND), 0, FINAL_LND / SW),
    EXP_NUM = NUM * RATIO
  ) %>%
  # Summing by HALF automatically adds Q1+Q2 (LT1) and Q3+Q4 (LT2) across all markets
  group_by(YEAR, HALF, LEN) %>%
  summarise(TOTAL_EXP_NUM = sum(EXP_NUM, na.rm = TRUE), .groups = "drop")

# Format to exact original MEVA List output
wide_meva <- expanded_meva %>%
  mutate(COL_NAME = paste0("M", HALF, YEAR)) %>%
  select(YEAR, LEN, COL_NAME, TOTAL_EXP_NUM) %>%
  pivot_wider(names_from = COL_NAME, values_from = TOTAL_EXP_NUM, values_fill = 0) %>%
  arrange(YEAR, LEN)

# Split back into a list of 2-column dataframes identical to original function
MEVA_list <- split(wide_meva, wide_meva$YEAR)

MEVA <- lapply(MEVA_list, function(df) {
  yr <- df$YEAR[1]
  col1 <- paste0("M1", yr)
  col2 <- paste0("M2", yr)
  
  # Guarantee columns exist even if data was fully empty
  if(!col1 %in% names(df)) df[[col1]] <- 0
  if(!col2 %in% names(df)) df[[col2]] <- 0
  
  # Select strictly the 2 half columns and return as data.frame
  df %>% select(all_of(c(col1, col2))) %>% as.data.frame()
})

names(MEVA) <- paste0("M", names(MEVA))

## 5.2 NC-GA Expansion ----
nc_long <- bind_rows(comlen, .id = "YEAR_STR") %>%
  mutate(YEAR = as.numeric(str_extract(YEAR_STR, "\\d+"))) %>%
  # Keep only the LEN column and columns starting with "N"
  select(YEAR, LEN, starts_with("N")) %>%
  pivot_longer(cols = -c(YEAR, LEN), names_to = "STRATUM", values_to = "NUM") %>%
  mutate(
    MKT_CHAR = substr(STRATUM, 2, 2),
    QTR = as.numeric(substr(STRATUM, 3, 3)),
    MKT = case_when(
      MKT_CHAR == "S" ~ "SMALL",
      MKT_CHAR == "M" ~ "MEDIUM",
      MKT_CHAR == "L" ~ "LARGE",
      MKT_CHAR == "U" ~ "UNCL"
    ),
    HALF = if_else(QTR <= 2, 1, 2)
  )

# Add Length-Weights and Calculate Sample Weights (SW)
sw_df_nc <- nc_long %>%
  left_join(LW, by = c("LEN" = "Lrange")) %>% 
  mutate(
    WT = if_else(QTR <= 2, SpWt, FaWt),
    BIOMASS = NUM * WT
  ) %>%
  group_by(YEAR, MKT, QTR) %>%
  summarise(SW = sum(BIOMASS, na.rm = TRUE), .groups = "drop")

# Process Commercial Landings and Apply < 1989 Discard Rule
lnd_n <- clnd.n %>% select(YEAR, MKT, QTR, LND = 5)
disc_n <- cdis.ma %>% select(YEAR, QTR, DISC_WT = weight) # Uses cdis.ma for NC!

all_lnd_n <- lnd_n %>%
  left_join(disc_n, by = c("YEAR", "QTR")) %>%
  mutate(
    DISC_WT = replace_na(DISC_WT, 0),
    FINAL_LND = if_else(MKT == "UNCL" & YEAR >= 1989, LND + (CDM * DISC_WT), LND)
  ) %>%
  select(YEAR, MKT, QTR, FINAL_LND)

# Calculate Ratios, Expand Lengths, and Aggregate to Half-Year
expanded_nc <- nc_long %>%
  left_join(sw_df_nc, by = c("YEAR", "MKT", "QTR")) %>%
  left_join(all_lnd_n, by = c("YEAR", "MKT", "QTR")) %>%
  mutate(
    RATIO = if_else(FINAL_LND == 0 | SW == 0 | is.na(SW) | is.na(FINAL_LND), 0, FINAL_LND / SW),
    EXP_NUM = NUM * RATIO
  ) %>%
  group_by(YEAR, HALF, LEN) %>%
  summarise(TOTAL_EXP_NUM = sum(EXP_NUM, na.rm = TRUE), .groups = "drop")

# Format to exact original NC List output
wide_nc <- expanded_nc %>%
  mutate(COL_NAME = paste0("N", HALF, YEAR)) %>%
  select(YEAR, LEN, COL_NAME, TOTAL_EXP_NUM) %>%
  pivot_wider(names_from = COL_NAME, values_from = TOTAL_EXP_NUM, values_fill = 0) %>%
  arrange(YEAR, LEN)

NC_list <- split(wide_nc, wide_nc$YEAR)

NC <- lapply(NC_list, function(df) {
  yr <- df$YEAR[1]
  col1 <- paste0("N1", yr)
  col2 <- paste0("N2", yr)
  
  if(!col1 %in% names(df)) df[[col1]] <- 0
  if(!col2 %in% names(df)) df[[col2]] <- 0
  
  df %>% select(all_of(c(col1, col2))) %>% as.data.frame()
})

names(NC) <- paste0("N", names(NC))

## 5.3 Florida Expansion ----
fl_long <- bind_rows(comlen, .id = "YEAR_STR") %>%
  mutate(YEAR = as.numeric(str_extract(YEAR_STR, "\\d+"))) %>%
  # Keep only the LEN column and columns starting with "F"
  select(YEAR, LEN, starts_with("F")) %>%
  pivot_longer(cols = -c(YEAR, LEN), names_to = "STRATUM", values_to = "NUM") %>%
  mutate(
    # Extract the half (e.g., "F11985" -> 1)
    HALF = as.numeric(substr(STRATUM, 2, 2))
  )

# Add Length-Weights and Calculate Sample Weights (SW)
sw_df_fl <- fl_long %>%
  left_join(LW, by = c("LEN" = "Lrange")) %>% 
  mutate(
    # Half 1 uses Spring Wt, Half 2 uses Fall Wt
    WT = if_else(HALF == 1, SpWt, FaWt),
    BIOMASS = NUM * WT
  ) %>%
  group_by(YEAR, HALF) %>%
  summarise(SW = sum(BIOMASS, na.rm = TRUE), .groups = "drop")

# Process Commercial Landings (No discard merging needed for FL)
lnd_f <- clnd.f %>% 
  # Florida landings are in column 4
  select(YEAR, HALF, FINAL_LND = 4)

# Calculate Ratios, Expand Lengths, and Aggregate to Half-Year
expanded_fl <- fl_long %>%
  left_join(sw_df_fl, by = c("YEAR", "HALF")) %>%
  left_join(lnd_f, by = c("YEAR", "HALF")) %>%
  mutate(
    RATIO = if_else(FINAL_LND == 0 | SW == 0 | is.na(SW) | is.na(FINAL_LND), 0, FINAL_LND / SW),
    EXP_NUM = NUM * RATIO
  ) %>%
  group_by(YEAR, HALF, LEN) %>%
  summarise(TOTAL_EXP_NUM = sum(EXP_NUM, na.rm = TRUE), .groups = "drop")

# Format to exact original Florida List output
wide_fl <- expanded_fl %>%
  mutate(COL_NAME = paste0("F", HALF, YEAR)) %>%
  select(YEAR, LEN, COL_NAME, TOTAL_EXP_NUM) %>%
  pivot_wider(names_from = COL_NAME, values_from = TOTAL_EXP_NUM, values_fill = 0) %>%
  arrange(YEAR, LEN)

FL_list <- split(wide_fl, wide_fl$YEAR)

FL <- lapply(FL_list, function(df) {
  yr <- df$YEAR[1]
  col1 <- paste0("F1", yr)
  col2 <- paste0("F2", yr)
  
  if(!col1 %in% names(df)) df[[col1]] <- 0
  if(!col2 %in% names(df)) df[[col2]] <- 0
  
  df %>% select(all_of(c(col1, col2))) %>% as.data.frame()
})

names(FL) <- paste0("F", names(FL))

# 6.0 STOCK-WIDE AGGREGATION & OUTPUT ----
## 6.1 Combine Regions into Annual Stock CAL ----
annual_cal_list <- list()

# Loop through the Years to extract and sum across all regions/halves
for (yr in Years) {
  
  # Extract the regional dataframes for the given year (each has 2 columns: H1 & H2)
  m_df <- MEVA[[paste0("M", yr)]]
  n_df <- NC[[paste0("N", yr)]]
  f_df <- FL[[paste0("F", yr)]]
  
  # Bind all 6 columns together (M1, M2, N1, N2, F1, F2)
  combined_regions <- cbind(m_df, n_df, f_df)
  
  # Sum across the row to get total CAL, then ROUND to the nearest whole number
  annual_cal_list[[paste0("Y", yr)]] <- round(rowSums(combined_regions, na.rm = TRUE), 0)
}

# Output Formats

## 6.2 Format and Save Final Output ----
# FORMAT A: Lengths as Rows, Years as Columns
Stock_CAL_Lengths_as_Rows <- data.frame(LEN = 1:100) %>%
  bind_cols(as.data.frame(annual_cal_list))

# total_len<-colSums(Stock_CAL_Lengths_as_Rows) # check column totals against row totals from com CAA matrix
# write.csv(total_len, "lengths.csv")

# FORMAT B: Years as Rows, Length bins as Columns 
Stock_CAL_Years_as_Rows <- as.data.frame(do.call(rbind, annual_cal_list))
colnames(Stock_CAL_Years_as_Rows) <- paste0("L", 1:100) # Name columns L1 to L100
# Add the explicit YEAR column to the front
Stock_CAL_Years_as_Rows <- Stock_CAL_Years_as_Rows %>%
  mutate(YEAR = Years, .before = 1) %>%
  remove_rownames()

# total_len_yr<-rowSums(Stock_CAL_Years_as_Rows) # check row totals against row totals from com CAA matrix
# write.csv(total_len_yr, "lengths_yr.csv") 

# change form to read into WHAM input file code 
comcatchatlength_strat <- Stock_CAL_Years_as_Rows %>%
  pivot_longer(
    cols = starts_with("L"),
    names_to = "L",
    values_to = "value"
  ) %>%
  mutate(L = sub("^L", "", L)) %>%
  rename(LENGTH = L,
         catchatlength_total = value)


# PREPARE WHAM INPUT FILE ########

#code for forming matrices and input data for bluefish WHAM-growth using expanded length frequencies 

library(readxl)
library("wham", lib.loc = "~/Desktop/WHAM/WHAMgrowth") #growth branch, otherwise some syntax below would need to be edited
library(ggplot2)
library(dplyr)
library(readr) 
library(dplyr) 
library(tidyr) 
library(stringr) 
library(purrr)

#asap for things we need from it 
asap3 <- read_asap3_dat("~/Desktop/WHAMdiscards/bluefishdata/BLF25.dat")

input_asap <- prepare_wham_input(asap3) 

###### commercial and recreational catch length data #####

#don't need the function for compiling all the .csv files like for scup 
#starting with just commercial and recreational catch 

alldata_comm <- comcatchatlength_strat %>% #final commercial catch-at-length object from bluefish_catchatlength.R script; eventually have this pull from a .rds file 
  rename(count = catchatlength_total, 
         length = LENGTH,
         year = YEAR)

alldata_rec <- reccatchatlength_combined %>%
  rename(count = catchatlength_total, 
         length = LENGTH,
         year = YEAR) %>%
  select(-catchatlength_disc_total, -catchatlength_land_total) #keep these for rec landings and discards

#pivot and sum into 2cm bins commercial
com_land <- alldata_comm %>% 
  pivot_wider( names_from = length, 
               values_from = count, 
               values_fill = 0) 
num_cols <- names(com_land)[!is.na(suppressWarnings(as.numeric(names(com_land))))]
num_cols_sorted <- num_cols[order(as.numeric(num_cols))]
com_land <- com_land %>% relocate(all_of(num_cols_sorted), .after = year)
pairs <- split(num_cols, ceiling(seq_along(num_cols) / 2))

#function to sum 2cm bins
summed_cols <- lapply(pairs, function(p) {
  if (length(p) == 1) {
    com_land[[p[1]]]
  } else {
    com_land[[p[1]]] + com_land[[p[2]]]
  }
}) 
summed_df <- as.data.frame(summed_cols)
names(summed_df) <- sapply(pairs, `[`, 1)

#summed comm catch 
comm_catch_summed <- bind_cols(
  com_land["year"],
  summed_df
)

#com land proportion at length 

#new better function for doing this than in scup script 
comm_catch_prop <- comm_catch_summed %>%
  pivot_longer(cols = -1, names_to = "length_bin", values_to = "val") %>%
  group_by(across(1)) %>% # Groups by the first column (Year)
  mutate(prop = val / sum(val)) %>%
  select(-val) %>%
  pivot_wider(names_from = length_bin, values_from = prop) %>%
  ungroup() %>%
  mutate(
    fleet = 1,
    neff = asap3$dat$catch_Neff[, 1]
  )

#pivot and sum into 2cm bins recreational
rec_land <- alldata_rec %>% 
  pivot_wider( names_from = length, 
               values_from = count, 
               values_fill = 0) 
num_cols <- names(rec_land)[!is.na(suppressWarnings(as.numeric(names(rec_land))))]
num_cols_sorted <- num_cols[order(as.numeric(num_cols))]
rec_land <- rec_land %>% relocate(all_of(num_cols_sorted), .after = year)
pairs <- split(num_cols, ceiling(seq_along(num_cols) / 2))

#function to sum 2cm bins
summed_cols <- lapply(pairs, function(p) {
  if (length(p) == 1) {
    rec_land[[p[1]]]
  } else {
    rec_land[[p[1]]] + rec_land[[p[2]]]
  }
}) 
summed_df <- as.data.frame(summed_cols)
names(summed_df) <- sapply(pairs, `[`, 1)

#summed rec catch
rec_catch_summed <- bind_cols(
  rec_land["year"],
  summed_df
)
#View(rec_catch_summed)

#rec land proportion at length 
rec_catch_prop <- rec_catch_summed %>%
  pivot_longer(cols = -1, names_to = "length_bin", values_to = "val") %>%
  group_by(across(1)) %>% # Groups by the first column (Year)
  mutate(prop = val / sum(val)) %>%
  select(-val) %>%
  pivot_wider(names_from = length_bin, values_from = prop) %>%
  ungroup() %>%
  mutate(
    fleet = 2,
    neff = asap3$dat$catch_Neff[, 2]
  )
#View(rec_catch_prop)

########## read data ############

#catch

#comm
com_catch <- asap3$dat$CAA_mats[[1]]
com_catch_cv <- asap3$dat$catch_cv[,1]
com_catch_Neff <- asap3$dat$catch_Neff[,1]
com_catch_compile <- tibble(catch = com_catch[,8], a1 = com_catch[,1], a2 = com_catch[,2], 
                            a3 = com_catch[,3], a4 = com_catch[,4], a5 = com_catch[,5], 
                            a6 = com_catch[,6], a7 = com_catch[,7], 
                            fleet = 1,catch_cv = com_catch_cv, neff = com_catch_Neff)

#rec 
rec_catch <- asap3$dat$CAA_mats[[2]]
rec_catch_cv <- asap3$dat$catch_cv[,2]
rec_catch_Neff <- asap3$dat$catch_Neff[,2]
rec_catch_compile <- tibble(catch = rec_catch[,8], a1 = rec_catch[,1], a2 = rec_catch[,2], 
                            a3 = rec_catch[,3], a4 = rec_catch[,4], a5 = rec_catch[,5], 
                            a6 = rec_catch[,6], a7 = rec_catch[,7],
                            fleet = 2, catch_cv = rec_catch_cv, neff = rec_catch_Neff)

#overall catch 
catch <- rbind(com_catch_compile,
               rec_catch_compile
)

#form length comp stacked data frame 
len_comps <- rbind(comm_catch_prop, 
                   rec_catch_prop
)

#age_composition data 
com_catch_age_comps <- com_catch_compile %>% select(1:8) %>%
  rowwise() %>%
  mutate(
    total = sum(c_across(-catch)),
    across(-c(catch, total), ~ .x / total)
  ) %>%
  ungroup() %>%
  select(-total) %>%
  mutate(fleet = 1, 
         neff = asap3$dat$catch_Neff[,1],
         catch_cv = asap3$dat$catch_cv[,1])

rec_catch_age_comps <- rec_catch_compile %>% select(1:8) %>%
  rowwise() %>%
  mutate(
    total = sum(c_across(-catch)),
    across(-c(catch, total), ~ .x / total)
  ) %>%
  ungroup() %>%
  select(-total) %>%
  mutate(fleet = 2, 
         neff = asap3$dat$catch_Neff[,2],
         catch_cv = asap3$dat$catch_cv[,2])

catch_age_comps <- rbind(com_catch_age_comps,
                         rec_catch_age_comps
)

#indices

#NEFSC Inshore
index_NEFSC <- asap3$dat$IAA_mats[[1]] 
index_NEFSC_compile <- tibble(year = index_NEFSC[,1], index_agg = index_NEFSC[,2], index_cv = index_NEFSC[,3], 
                              a1 = index_NEFSC[,4], a2 = index_NEFSC[,5], a3 = index_NEFSC[,6], 
                              a4= index_NEFSC[,7], a5= index_NEFSC[,8], a6= index_NEFSC[,9], 
                              a7= index_NEFSC[,10], index_no = 1,
                              index_neff = index_NEFSC[,11])
index_NEFSC_compile_agecomp <- index_NEFSC_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#Bigelow
index_Bigelow <- asap3$dat$IAA_mats[[2]] 
index_Bigelow_compile <- tibble(year = index_Bigelow[,1], index_agg = index_Bigelow[,2], index_cv = index_Bigelow[,3], 
                                a1 = index_Bigelow[,4], a2 = index_Bigelow[,5], a3 = index_Bigelow[,6], 
                                a4= index_Bigelow[,7], a5= index_Bigelow[,8], a6= index_Bigelow[,9], 
                                a7= index_Bigelow[,10], index_no = 2,
                                index_neff = index_Bigelow[,11])
index_Bigelow_compile_agecomp <- index_Bigelow_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#MRIP
index_MRIP <- asap3$dat$IAA_mats[[3]] 
index_MRIP_compile <- tibble(year = index_MRIP[,1], index_agg = index_MRIP[,2], index_cv = index_MRIP[,3], 
                             a1 = index_MRIP[,4], a2 = index_MRIP[,5], a3 = index_MRIP[,6], 
                             a4= index_MRIP[,7], a5= index_MRIP[,8], a6= index_MRIP[,9], 
                             a7= index_MRIP[,10], index_no = 3,
                             index_neff = index_MRIP[,11])
index_MRIP_compile_agecomp <- index_MRIP_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#NEAMAP
index_NEAMAP <- asap3$dat$IAA_mats[[4]] 
index_NEAMAP_compile <- tibble(year = index_NEAMAP[,1], index_agg = index_NEAMAP[,2], index_cv = index_NEAMAP[,3], 
                               a1 = index_NEAMAP[,4], a2 = index_NEAMAP[,5], a3 = index_NEAMAP[,6], 
                               a4= index_NEAMAP[,7], a5= index_NEAMAP[,8], a6= index_NEAMAP[,9], 
                               a7= index_NEAMAP[,10], index_no = 4,
                               index_neff = index_NEAMAP[,11])
index_NEAMAP_compile_agecomp <- index_NEAMAP_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#SEAMAP0 
index_SEAMAP0 <- asap3$dat$IAA_mats[[5]] 
index_SEAMAP0_compile <- tibble(year = index_SEAMAP0[,1], index_agg = index_SEAMAP0[,2], index_cv = index_SEAMAP0[,3], 
                                a1 = index_SEAMAP0[,4], a2 = index_SEAMAP0[,5], a3 = index_SEAMAP0[,6], 
                                a4= index_SEAMAP0[,7], a5= index_SEAMAP0[,8], a6= index_SEAMAP0[,9], 
                                a7= index_SEAMAP0[,10], index_no = 5,
                                index_neff = index_SEAMAP0[,11])
index_SEAMAP0_compile_agecomp <- index_SEAMAP0_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#PSIGN
index_PSIGN <- asap3$dat$IAA_mats[[6]] 
index_PSIGN_compile <- tibble(year = index_PSIGN[,1], index_agg = index_PSIGN[,2], index_cv = index_PSIGN[,3], 
                              a1 = index_PSIGN[,4], a2 = index_PSIGN[,5], a3 = index_PSIGN[,6], 
                              a4= index_PSIGN[,7], a5= index_PSIGN[,8], a6= index_PSIGN[,9], 
                              a7= index_PSIGN[,10], index_no = 6,
                              index_neff = index_PSIGN[,11])
index_PSIGN_compile_agecomp <- index_PSIGN_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#Compound YOY
index_YOY <- asap3$dat$IAA_mats[[7]] 
index_YOY_compile <- tibble(year = index_YOY[,1], index_agg = index_YOY[,2], index_cv = index_YOY[,3], 
                            a1 = index_YOY[,4], a2 = index_YOY[,5], a3 = index_YOY[,6], 
                            a4= index_YOY[,7], a5= index_YOY[,8], a6= index_YOY[,9], 
                            a7= index_YOY[,10], index_no = 7,
                            index_neff = index_YOY[,11])
index_YOY_compile_agecomp <- index_YOY_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#ChesMMAP
index_CHESMMAP <- asap3$dat$IAA_mats[[8]] 
index_CHESMMAP_compile <- tibble(year = index_CHESMMAP[,1], index_agg = index_CHESMMAP[,2], index_cv = index_CHESMMAP[,3], 
                                 a1 = index_CHESMMAP[,4], a2 = index_CHESMMAP[,5], a3 = index_CHESMMAP[,6], 
                                 a4= index_CHESMMAP[,7], a5= index_CHESMMAP[,8], a6= index_CHESMMAP[,9], 
                                 a7= index_CHESMMAP[,10], index_no = 8,
                                 index_neff = index_CHESMMAP[,11])
index_CHESMMAP_compile_agecomp <- index_CHESMMAP_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#SEAMAP1
index_SEAMAP1 <- asap3$dat$IAA_mats[[9]] 
index_SEAMAP1_compile <- tibble(year = index_SEAMAP1[,1], index_agg = index_SEAMAP1[,2], index_cv = index_SEAMAP1[,3], 
                                a1 = index_SEAMAP1[,4], a2 = index_SEAMAP1[,5], a3 = index_SEAMAP1[,6], 
                                a4= index_SEAMAP1[,7], a5= index_SEAMAP1[,8], a6= index_SEAMAP1[,9], 
                                a7= index_SEAMAP1[,10], index_no = 9,
                                index_neff = index_SEAMAP1[,11])
index_SEAMAP1_compile_agecomp <- index_SEAMAP1_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#form dataframe with all indices 
indices_bound <- rbind(
  index_NEFSC_compile,
  index_Bigelow_compile,
  index_MRIP_compile,
  index_NEAMAP_compile,
  index_SEAMAP0_compile,
  index_PSIGN_compile,
  index_YOY_compile,
  index_CHESMMAP_compile,
  index_SEAMAP1_compile
)

indices_agecomp_bound <- rbind(
  index_NEFSC_compile_agecomp,
  index_Bigelow_compile_agecomp,
  index_MRIP_compile_agecomp,
  index_NEAMAP_compile_agecomp,
  index_SEAMAP0_compile_agecomp,
  index_PSIGN_compile_agecomp,
  index_YOY_compile_agecomp,
  index_CHESMMAP_compile_agecomp,
  index_SEAMAP1_compile_agecomp
)

########## make input data file ########## 

input_data <- list()
input_data$ages = 1:7
input_data$years = 1985:2024 #length comps started in 1984 
input_data$lengths = seq(from = 1.5, to = 99.5, by = 2) # length bins
input_data$n_fleets = as.integer(2) # number of fleets
input_data$n_indices = as.integer(9) # number of surveys 
n_years = length(input_data$years)
n_ages = length(input_data$ages)
n_lengths = length(input_data$lengths)

##### catch and index info ##### 

#Agg Catch
input_data$agg_catch <- matrix(catch$catch, ncol = input_data$n_fleets, nrow = n_years) #Obs
input_data$catch_cv = matrix(catch$catch_cv, ncol = input_data$n_fleets, nrow = n_years) # Obs error

# Length comps (fishery): 

#code to reorder 
len_comps2 <- len_comps %>%
  mutate(year = rep(input_data$years, input_data$n_fleets)) %>%
  arrange(year, fleet)

input_data$catch_pal = array(as.matrix(len_comps2[,2:50]), dim = c(input_data$n_fleets, n_years, n_lengths)) #34 for 3cm, 100 for 1cm, 50 for 2cm
input_data$catch_NeffL = matrix(len_comps$neff, ncol = input_data$n_fleets, nrow = n_years) 

#Age comps (fishery):

#code to reorder 
catch_age_comps2 <- catch_age_comps %>%
  mutate(year = rep(input_data$years, input_data$n_fleets)) %>%
  arrange(year, fleet)

input_data$catch_paa = array(as.matrix(catch_age_comps2[2:8]), dim = c(input_data$n_fleets, n_years, n_ages)) # Obs
input_data$catch_paa[input_data$catch_paa == -999] = 0 #check this; maybe make more consistent with other methodology

input_data$catch_Neff = matrix(catch$neff, ncol = input_data$n_fleets, nrow = n_years) #for Neff of age comps 

#Agg Index
input_data$agg_indices = matrix(indices_bound$index_agg, ncol = input_data$n_indices, nrow = n_years) # Obs
input_data$index_cv = matrix(indices_bound$index_cv, ncol = input_data$n_indices, nrow = n_years) # Obs error

#replace -999 with CV value <- double check this but it seems to be working
fix_matrix <- function(mat) {
  apply(mat, 2, function(col) {
    good_idx <- which(col != -999) 
    if (length(good_idx) == 0) return(col)
    for (i in which(col == -999)) {
      nearest <- good_idx[which.min(abs(good_idx - i))]
      col[i] <- col[nearest]
    }
    col
  })
}
input_data$index_cv <- fix_matrix(input_data$index_cv)

#Other index info
input_data$units_indices = matrix(1L, nrow = n_years, ncol = input_data$n_indices) # 0 = numbers, 1 = biomass in WHAM demo; but seems like 1s and 2s in ASAP file
input_data$units_indices <- input_asap$data$units_indices #this way also works 
input_data$fracyr_indices <- input_asap$data$fracyr_indices 

#make use_indices 0 for data gaps
input_data$use_indices <- matrix(1L, nrow = n_years, ncol = input_data$n_indices) 

index_cv_og = matrix(indices_bound$index_cv, ncol = input_data$n_indices, nrow = n_years) #take equivalent matrix and identify gaps 
original_missing <- index_cv_og == -999
input_data$use_indices[original_missing] <- 0 #substitute all gaps with 0s 

#not sure if this is right but going with it for now; check prepare_wham_input from ASAP read-in to see what it does with this <- turns to 0s?
indices_agecomp_bound2 <- indices_agecomp_bound %>%
  mutate(year = rep(input_data$years, input_data$n_indices)) %>%
  arrange(year, index_no)

input_data$index_paa = array(as.matrix(indices_agecomp_bound2[,4:10]), dim = c(input_data$n_indices, n_years, n_ages)) # Obs
input_data$index_paa[input_data$index_paa == -999] = 0 

input_data$index_Neff = matrix(indices_agecomp_bound$index_neff, ncol = input_data$n_indices, nrow = n_years)
input_data$index_Neff[input_data$index_Neff == 0] = -999 #this seems interchangeable

# switches for length and age data: don't have length data for indices yet so this stays off 

#catch paa
input_data$use_catch_paa = matrix(0, nrow = n_years, ncol = input_data$n_fleets) # 1 = fit, 0 = don't fit
#input_data$use_catch_paa[,1] <- 1

#catch pal 
input_data$use_catch_pal = matrix(1, nrow = n_years, ncol = input_data$n_fleets) # 1 = fit, 0 = don't fit
#input_data$use_catch_pal[,1] <- 0

#index paa
input_data$use_index_paa = matrix(1, nrow = n_years, ncol = input_data$n_indices) # 1 = fit, 0 = don't fit

#turn off ones wtih missing data 
original_missing <- index_cv_og == -999
input_data$use_index_paa[original_missing] <- 0

input_data$use_index_paa[,5] <- 0
input_data$use_index_paa[,7] <- 0
input_data$use_index_paa[,9] <- 0

#index pal <- doubt we will ever have this information 
input_data$use_index_pal = matrix(0, nrow = n_years, ncol = input_data$n_indices) # 1 = fit, 0 = don't fit

#### more information and parameters ####

#maturity 
maturity <- asap3$dat$maturity
input_data$maturity = as.matrix(maturity) # maturity-at-age

#weight-at-age matrices 
input_data$waa <- input_asap$data$waa 

# weight-at-age pointers information:
input_data$waa_pointer_fleets = input_asap$data$waa_pointer_fleets
input_data$waa_pointer_indices = input_asap$data$waa_pointer_indices
input_data$waa_pointer_totcatch = input_asap$data$waa_pointer_totcatch
input_data$waa_pointer_ssb = input_asap$data$waa_pointer_ssb
input_data$waa_pointer_jan1 = input_asap$data$waa_pointer_jan1

##selex pointers
input_data$selblock_pointer_fleets = input_asap$data$selblock_pointer_fleets
input_data$selblock_pointer_indices = input_asap$data$selblock_pointer_indices

#other things
input_data$fracyr_SSB <- input_asap$data$fracyr_SSB 
#input_data$Fbar_ages = 1:8
input_data$bias_correct_process = 1 # do process bias correction, 0 = no, 1 = yes
input_data$bias_correct_observation = 1

##parameters 

#catchability
input_data$q <- asap3$dat$q_ini[1:input_data$n_indices] #rep(1.125e-10, times = input_data$n_indices)

#n1 pars 
input_data$N1_ini <- asap3$dat$N1_ini

#natural mortality 
M <- asap3$dat$M

saveRDS(input_data, "~/Desktop/WHAMdiscards/ChapterVersion/bluefish/bluefish_growth_inputdata_combined_updated.rds")

##############################################################
######### recreational landings and discards SPLIT ###########
##############################################################

#read in seasonal L-W parameters 

LW_half1 <- tibble(
  HALF = 1, a = 0.00001288211, b = 2.983707
)

LW_half2 <- tibble(
  HALF = 2, a = 0.00001233176, b = 3.019130
)

#table of seasonal L-W
LW_bound <- rbind(LW_half1,LW_half2) %>%
  mutate(HALF = as.character(HALF)) #this can be changed depending on what HALF is in other dataframes

############### RECREATIONAL CATCH-AT-LENGTH #################

# unchanged from above code for combined fleets; just pull saved objects from there

############### COMMERCIAL CATCH-AT-LENGTH #################

# unchanged from above code for combined fleets; just pull saved objects from there

# PREPARE WHAM INPUT FILE ########

#code for forming matrices and input data for bluefish WHAM-growth using expanded length frequencies 

#asap for things we need from it 
asap3 <- read_asap3_dat("~/Desktop/WHAMdiscards/bluefishdata/BLF25.dat")

input_asap <- prepare_wham_input(asap3) 

###### commercial and recreational catch length data #####

#don't need the function for compiling all the .csv files like for scup 
#starting with just commercial and recreational catch 

alldata_comm <- comcatchatlength_strat %>% #final commercial catch-at-length object from bluefish_catchatlength.R script; eventually have this pull from a .rds file 
  rename(count = catchatlength_total, 
         length = LENGTH,
         year = YEAR)

#split into rec landing and discards

#landing
alldata_rec_land <- reccatchatlength_combined %>%
  rename(count = catchatlength_land_total, 
         length = LENGTH,
         year = YEAR) %>%
  select(-catchatlength_disc_total, -catchatlength_total) #keep these for rec landings and discards

#discard
alldata_rec_disc <- reccatchatlength_combined %>%
  rename(count = catchatlength_disc_total, 
         length = LENGTH,
         year = YEAR) %>%
  select(-catchatlength_land_total, -catchatlength_total) #keep these for rec landings and discards

#pivot and sum into 2cm bins commercial
com_land <- alldata_comm %>% 
  pivot_wider( names_from = length, 
               values_from = count, 
               values_fill = 0) 
num_cols <- names(com_land)[!is.na(suppressWarnings(as.numeric(names(com_land))))]
num_cols_sorted <- num_cols[order(as.numeric(num_cols))]
com_land <- com_land %>% relocate(all_of(num_cols_sorted), .after = year)
pairs <- split(num_cols, ceiling(seq_along(num_cols) / 2))

#function to sum 2cm bins
summed_cols <- lapply(pairs, function(p) {
  if (length(p) == 1) {
    com_land[[p[1]]]
  } else {
    com_land[[p[1]]] + com_land[[p[2]]]
  }
}) 
summed_df <- as.data.frame(summed_cols)
names(summed_df) <- sapply(pairs, `[`, 1)

#summed comm catch 
comm_catch_summed <- bind_cols(
  com_land["year"],
  summed_df
)

#com land proportion at length 

#new better function for doing this than in scup script 
comm_catch_prop <- comm_catch_summed %>%
  pivot_longer(cols = -1, names_to = "length_bin", values_to = "val") %>%
  group_by(across(1)) %>% # Groups by the first column (Year)
  mutate(prop = val / sum(val)) %>%
  select(-val) %>%
  pivot_wider(names_from = length_bin, values_from = prop) %>%
  ungroup() %>%
  mutate(
    fleet = 1,
    neff = asap3$dat$catch_Neff[, 1]
  )

#pivot and sum into 2cm bins recreational harvest
rec_land <- alldata_rec_land %>% 
  pivot_wider( names_from = length, 
               values_from = count, 
               values_fill = 0) 
num_cols <- names(rec_land)[!is.na(suppressWarnings(as.numeric(names(rec_land))))]
num_cols_sorted <- num_cols[order(as.numeric(num_cols))]
rec_land <- rec_land %>% relocate(all_of(num_cols_sorted), .after = year)
pairs <- split(num_cols, ceiling(seq_along(num_cols) / 2))

#function to sum 2cm bins
summed_cols <- lapply(pairs, function(p) {
  if (length(p) == 1) {
    rec_land[[p[1]]]
  } else {
    rec_land[[p[1]]] + rec_land[[p[2]]]
  }
}) 
summed_df <- as.data.frame(summed_cols)
names(summed_df) <- sapply(pairs, `[`, 1)

#summed rec land 
rec_land_summed <- bind_cols(
  rec_land["year"],
  summed_df
)
#View(rec_catch_summed)

#rec land proportion at length 
rec_land_prop <- rec_land_summed %>%
  pivot_longer(cols = -1, names_to = "length_bin", values_to = "val") %>%
  group_by(across(1)) %>% # Groups by the first column (Year)
  mutate(prop = val / sum(val)) %>%
  select(-val) %>%
  pivot_wider(names_from = length_bin, values_from = prop) %>%
  ungroup() %>%
  mutate(
    fleet = 2,
    neff = asap3$dat$catch_Neff[, 2]
  )
#View(rec_catch_prop)

#pivot and sum into 2cm bins recreational discards
rec_disc <- alldata_rec_disc %>% 
  pivot_wider( names_from = length, 
               values_from = count, 
               values_fill = 0) 
num_cols <- names(rec_disc)[!is.na(suppressWarnings(as.numeric(names(rec_disc))))]
num_cols_sorted <- num_cols[order(as.numeric(num_cols))]
rec_disc <- rec_disc %>% relocate(all_of(num_cols_sorted), .after = year)
pairs <- split(num_cols, ceiling(seq_along(num_cols) / 2))

#function to sum 2cm bins
summed_cols <- lapply(pairs, function(p) {
  if (length(p) == 1) {
    rec_disc[[p[1]]]
  } else {
    rec_disc[[p[1]]] + rec_disc[[p[2]]]
  }
}) 
summed_df <- as.data.frame(summed_cols)
names(summed_df) <- sapply(pairs, `[`, 1)

#summed rec land 
rec_disc_summed <- bind_cols(
  rec_disc["year"],
  summed_df
)
#View(rec_catch_summed)

#rec land proportion at length 
rec_disc_prop <- rec_disc_summed %>%
  pivot_longer(cols = -1, names_to = "length_bin", values_to = "val") %>%
  group_by(across(1)) %>% # Groups by the first column (Year)
  mutate(prop = val / sum(val)) %>%
  select(-val) %>%
  pivot_wider(names_from = length_bin, values_from = prop) %>%
  ungroup() %>%
  mutate(
    fleet = 3,
    neff = asap3$dat$catch_Neff[, 2] #this will likely need to be tuned
  )

########## read data ############

#catch

#comm
com_catch <- asap3$dat$CAA_mats[[1]]
com_catch_cv <- asap3$dat$catch_cv[,1]
com_catch_Neff <- asap3$dat$catch_Neff[,1]
com_catch_compile <- tibble(catch = com_catch[,8], a1 = com_catch[,1], a2 = com_catch[,2], 
                            a3 = com_catch[,3], a4 = com_catch[,4], a5 = com_catch[,5], 
                            a6 = com_catch[,6], a7 = com_catch[,7], 
                            fleet = 1,catch_cv = com_catch_cv, neff = com_catch_Neff)

#rec 

# run "bluefish_lengthtoage.R"
source("~/Desktop/WHAMdiscards/ChapterVersion/bluefish/bluefish_lengthtoage.R")

# have agg catch, cv, and Neff for rec landing and discard fleets

rec_land_compile <- tibble(
  catch = reccatch_biomass_strat$TOTAL_MT_LAND,
  a1 = recland_age_comp$A0, a2 = recland_age_comp$A1, 
  a3 = recland_age_comp$A2, a4 = recland_age_comp$A3, a5 = recland_age_comp$A4, 
  a6 = recland_age_comp$A5, a7 = recland_age_comp$A6,
  fleet = 2,
  catch_cv = rec_catch_cv, #just making rec land and disc the same for now 
  neff = rec_catch_Neff
)

rec_disc_compile <- tibble(
  catch = reccatch_biomass_strat$TOTAL_MT_DISC,
  a1 = recdisc_age_comp$A0, a2 = recdisc_age_comp$A1, 
  a3 = recdisc_age_comp$A2, a4 = recdisc_age_comp$A3, a5 = recdisc_age_comp$A4, 
  a6 = recdisc_age_comp$A5, a7 = recdisc_age_comp$A6,
  fleet = 3,
  catch_cv = rec_catch_cv, #having both cv and Neff be the same for rec landings and discards now 
  neff = rec_catch_Neff
)

rec_catch_compile <- rbind(rec_land_compile,
                           rec_disc_compile
)

#overall catch 
catch <- rbind(com_catch_compile,
               rec_land_compile,
               rec_disc_compile #new split fleets
)

#form length comp stacked data frame 
len_comps <- rbind(comm_catch_prop, 
                   rec_land_prop,
                   rec_disc_prop
)

#age_composition data 
com_catch_age_comps <- com_catch_compile %>% select(1:8) %>%
  rowwise() %>%
  mutate(
    total = sum(c_across(-catch)),
    across(-c(catch, total), ~ .x / total)
  ) %>%
  ungroup() %>%
  select(-total) %>%
  mutate(fleet = 1, 
         neff = asap3$dat$catch_Neff[,1],
         catch_cv = asap3$dat$catch_cv[,1])

# rec landings and discards already formed as age comps in bluefish_lengthtoage.R

# rec_land_age_comps <- rec_land_compile %>% select(1:8) %>%
#   rowwise() %>%
#   mutate(
#     total = sum(c_across(-catch)),
#     across(-c(catch, total), ~ .x / total)
#   ) %>%
#   ungroup() %>%
#   select(-total) %>%
#   mutate(fleet = 2, 
#          neff = asap3$dat$catch_Neff[,2],
#          catch_cv = asap3$dat$catch_cv[,2])

# rec_disc_age_comps <- rec_disc_compile %>% select(1:8) %>%
#   rowwise() %>%
#   mutate(
#     total = sum(c_across(-catch)),
#     across(-c(catch, total), ~ .x / total)
#   ) %>%
#   ungroup() %>%
#   select(-total) %>%
#   mutate(fleet = 3, 
#          neff = asap3$dat$catch_Neff[,2],
#          catch_cv = asap3$dat$catch_cv[,2])

catch_age_comps <- rbind(com_catch_age_comps,
                         rec_land_compile,
                         rec_disc_compile #split fleets
)

#indices

#NEFSC Inshore
index_NEFSC <- asap3$dat$IAA_mats[[1]] 
index_NEFSC_compile <- tibble(year = index_NEFSC[,1], index_agg = index_NEFSC[,2], index_cv = index_NEFSC[,3], 
                              a1 = index_NEFSC[,4], a2 = index_NEFSC[,5], a3 = index_NEFSC[,6], 
                              a4= index_NEFSC[,7], a5= index_NEFSC[,8], a6= index_NEFSC[,9], 
                              a7= index_NEFSC[,10], index_no = 1,
                              index_neff = index_NEFSC[,11])
index_NEFSC_compile_agecomp <- index_NEFSC_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#Bigelow
index_Bigelow <- asap3$dat$IAA_mats[[2]] 
index_Bigelow_compile <- tibble(year = index_Bigelow[,1], index_agg = index_Bigelow[,2], index_cv = index_Bigelow[,3], 
                                a1 = index_Bigelow[,4], a2 = index_Bigelow[,5], a3 = index_Bigelow[,6], 
                                a4= index_Bigelow[,7], a5= index_Bigelow[,8], a6= index_Bigelow[,9], 
                                a7= index_Bigelow[,10], index_no = 2,
                                index_neff = index_Bigelow[,11])
index_Bigelow_compile_agecomp <- index_Bigelow_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#MRIP
index_MRIP <- asap3$dat$IAA_mats[[3]] 
index_MRIP_compile <- tibble(year = index_MRIP[,1], index_agg = index_MRIP[,2], index_cv = index_MRIP[,3], 
                             a1 = index_MRIP[,4], a2 = index_MRIP[,5], a3 = index_MRIP[,6], 
                             a4= index_MRIP[,7], a5= index_MRIP[,8], a6= index_MRIP[,9], 
                             a7= index_MRIP[,10], index_no = 3,
                             index_neff = index_MRIP[,11])
index_MRIP_compile_agecomp <- index_MRIP_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#NEAMAP
index_NEAMAP <- asap3$dat$IAA_mats[[4]] 
index_NEAMAP_compile <- tibble(year = index_NEAMAP[,1], index_agg = index_NEAMAP[,2], index_cv = index_NEAMAP[,3], 
                               a1 = index_NEAMAP[,4], a2 = index_NEAMAP[,5], a3 = index_NEAMAP[,6], 
                               a4= index_NEAMAP[,7], a5= index_NEAMAP[,8], a6= index_NEAMAP[,9], 
                               a7= index_NEAMAP[,10], index_no = 4,
                               index_neff = index_NEAMAP[,11])
index_NEAMAP_compile_agecomp <- index_NEAMAP_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#SEAMAP0 
index_SEAMAP0 <- asap3$dat$IAA_mats[[5]] 
index_SEAMAP0_compile <- tibble(year = index_SEAMAP0[,1], index_agg = index_SEAMAP0[,2], index_cv = index_SEAMAP0[,3], 
                                a1 = index_SEAMAP0[,4], a2 = index_SEAMAP0[,5], a3 = index_SEAMAP0[,6], 
                                a4= index_SEAMAP0[,7], a5= index_SEAMAP0[,8], a6= index_SEAMAP0[,9], 
                                a7= index_SEAMAP0[,10], index_no = 5,
                                index_neff = index_SEAMAP0[,11])
index_SEAMAP0_compile_agecomp <- index_SEAMAP0_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#PSIGN
index_PSIGN <- asap3$dat$IAA_mats[[6]] 
index_PSIGN_compile <- tibble(year = index_PSIGN[,1], index_agg = index_PSIGN[,2], index_cv = index_PSIGN[,3], 
                              a1 = index_PSIGN[,4], a2 = index_PSIGN[,5], a3 = index_PSIGN[,6], 
                              a4= index_PSIGN[,7], a5= index_PSIGN[,8], a6= index_PSIGN[,9], 
                              a7= index_PSIGN[,10], index_no = 6,
                              index_neff = index_PSIGN[,11])
index_PSIGN_compile_agecomp <- index_PSIGN_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#Compound YOY
index_YOY <- asap3$dat$IAA_mats[[7]] 
index_YOY_compile <- tibble(year = index_YOY[,1], index_agg = index_YOY[,2], index_cv = index_YOY[,3], 
                            a1 = index_YOY[,4], a2 = index_YOY[,5], a3 = index_YOY[,6], 
                            a4= index_YOY[,7], a5= index_YOY[,8], a6= index_YOY[,9], 
                            a7= index_YOY[,10], index_no = 7,
                            index_neff = index_YOY[,11])
index_YOY_compile_agecomp <- index_YOY_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#ChesMMAP
index_CHESMMAP <- asap3$dat$IAA_mats[[8]] 
index_CHESMMAP_compile <- tibble(year = index_CHESMMAP[,1], index_agg = index_CHESMMAP[,2], index_cv = index_CHESMMAP[,3], 
                                 a1 = index_CHESMMAP[,4], a2 = index_CHESMMAP[,5], a3 = index_CHESMMAP[,6], 
                                 a4= index_CHESMMAP[,7], a5= index_CHESMMAP[,8], a6= index_CHESMMAP[,9], 
                                 a7= index_CHESMMAP[,10], index_no = 8,
                                 index_neff = index_CHESMMAP[,11])
index_CHESMMAP_compile_agecomp <- index_CHESMMAP_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#SEAMAP1
index_SEAMAP1 <- asap3$dat$IAA_mats[[9]] 
index_SEAMAP1_compile <- tibble(year = index_SEAMAP1[,1], index_agg = index_SEAMAP1[,2], index_cv = index_SEAMAP1[,3], 
                                a1 = index_SEAMAP1[,4], a2 = index_SEAMAP1[,5], a3 = index_SEAMAP1[,6], 
                                a4= index_SEAMAP1[,7], a5= index_SEAMAP1[,8], a6= index_SEAMAP1[,9], 
                                a7= index_SEAMAP1[,10], index_no = 9,
                                index_neff = index_SEAMAP1[,11])
index_SEAMAP1_compile_agecomp <- index_SEAMAP1_compile %>%
  rowwise() %>%
  mutate(
    total_age = sum(replace(c_across(a1:a7), c_across(a1:a7) == -999, NA), na.rm = TRUE),
    across(a1:a7, 
           ~ case_when(
             .x == -999 ~ -999,
             .x == 0 ~ 0,
             TRUE ~ .x / total_age))
  ) %>%
  ungroup() %>%
  select(-total_age)  %>%
  mutate(across(everything(), ~ ifelse(is.na(.x), -999, .x)))

#form dataframe with all indices 
indices_bound <- rbind(
  index_NEFSC_compile,
  index_Bigelow_compile,
  index_MRIP_compile,
  index_NEAMAP_compile,
  index_SEAMAP0_compile,
  index_PSIGN_compile,
  index_YOY_compile,
  index_CHESMMAP_compile,
  index_SEAMAP1_compile
)

indices_agecomp_bound <- rbind(
  index_NEFSC_compile_agecomp,
  index_Bigelow_compile_agecomp,
  index_MRIP_compile_agecomp,
  index_NEAMAP_compile_agecomp,
  index_SEAMAP0_compile_agecomp,
  index_PSIGN_compile_agecomp,
  index_YOY_compile_agecomp,
  index_CHESMMAP_compile_agecomp,
  index_SEAMAP1_compile_agecomp
)

########## make input data file ########## 

input_data <- list()
input_data$ages = 1:7
input_data$years = 1985:2024 #length comps started in 1984 
input_data$lengths = seq(from = 1.5, to = 99.5, by = 2) # length bins
input_data$n_fleets = as.integer(3) # number of fleets
input_data$n_indices = as.integer(9) # number of surveys 
n_years = length(input_data$years)
n_ages = length(input_data$ages)
n_lengths = length(input_data$lengths)

##### catch and index info ##### 

#Agg Catch
input_data$agg_catch <- matrix(catch$catch, ncol = input_data$n_fleets, nrow = n_years) #Obs
input_data$catch_cv = matrix(catch$catch_cv, ncol = input_data$n_fleets, nrow = n_years) # Obs error

# Length comps (fishery): 

#code to reorder 
len_comps2 <- len_comps %>%
  mutate(year = rep(input_data$years, input_data$n_fleets)) %>%
  arrange(year, fleet)

input_data$catch_pal = array(as.matrix(len_comps2[,2:50]), dim = c(input_data$n_fleets, n_years, n_lengths)) #34 for 3cm, 100 for 1cm, 50 for 2cm
input_data$catch_NeffL = matrix(len_comps$neff, ncol = input_data$n_fleets, nrow = n_years) 

#Age comps (fishery):

#code to reorder 
catch_age_comps2 <- catch_age_comps %>%
  mutate(year = rep(input_data$years, input_data$n_fleets)) %>%
  arrange(year, fleet)

input_data$catch_paa = array(as.matrix(catch_age_comps2[2:8]), dim = c(input_data$n_fleets, n_years, n_ages)) # Obs
input_data$catch_paa[input_data$catch_paa == -999] = 0 #check this; maybe make more consistent with other methodology

input_data$catch_Neff = matrix(catch$neff, ncol = input_data$n_fleets, nrow = n_years) #for Neff of age comps 

#Agg Index
input_data$agg_indices = matrix(indices_bound$index_agg, ncol = input_data$n_indices, nrow = n_years) # Obs
input_data$index_cv = matrix(indices_bound$index_cv, ncol = input_data$n_indices, nrow = n_years) # Obs error

#replace -999 with CV value <- double check this but it seems to be working
fix_matrix <- function(mat) {
  apply(mat, 2, function(col) {
    good_idx <- which(col != -999) 
    if (length(good_idx) == 0) return(col)
    for (i in which(col == -999)) {
      nearest <- good_idx[which.min(abs(good_idx - i))]
      col[i] <- col[nearest]
    }
    col
  })
}
input_data$index_cv <- fix_matrix(input_data$index_cv)

#Other index info
input_data$units_indices = matrix(1L, nrow = n_years, ncol = input_data$n_indices) # 0 = numbers, 1 = biomass in WHAM demo; but seems like 1s and 2s in ASAP file
input_data$units_indices <- input_asap$data$units_indices #this way also works 
input_data$fracyr_indices <- input_asap$data$fracyr_indices 

#make use_indices 0 for data gaps
input_data$use_indices <- matrix(1L, nrow = n_years, ncol = input_data$n_indices) 

index_cv_og = matrix(indices_bound$index_cv, ncol = input_data$n_indices, nrow = n_years) #take equivalent matrix and identify gaps 
original_missing <- index_cv_og == -999
input_data$use_indices[original_missing] <- 0 #substitute all gaps with 0s 

#not sure if this is right but going with it for now; check prepare_wham_input from ASAP read-in to see what it does with this <- turns to 0s?
indices_agecomp_bound2 <- indices_agecomp_bound %>%
  mutate(year = rep(input_data$years, input_data$n_indices)) %>%
  arrange(year, index_no)

input_data$index_paa = array(as.matrix(indices_agecomp_bound2[,4:10]), dim = c(input_data$n_indices, n_years, n_ages)) # Obs
input_data$index_paa[input_data$index_paa == -999] = 0 

input_data$index_Neff = matrix(indices_agecomp_bound$index_neff, ncol = input_data$n_indices, nrow = n_years)
input_data$index_Neff[input_data$index_Neff == 0] = -999 #this seems interchangeable

# switches for length and age data: don't have length data for indices yet so this stays off 

#catch paa
input_data$use_catch_paa = matrix(0, nrow = n_years, ncol = input_data$n_fleets) # 1 = fit, 0 = don't fit
#input_data$use_catch_paa[,1] <- 1

#catch pal 
input_data$use_catch_pal = matrix(1, nrow = n_years, ncol = input_data$n_fleets) # 1 = fit, 0 = don't fit
#input_data$use_catch_pal[,1] <- 0

#index paa
input_data$use_index_paa = matrix(1, nrow = n_years, ncol = input_data$n_indices) # 1 = fit, 0 = don't fit

#turn off ones wtih missing data 
original_missing <- index_cv_og == -999
input_data$use_index_paa[original_missing] <- 0

input_data$use_index_paa[,5] <- 0
input_data$use_index_paa[,7] <- 0
input_data$use_index_paa[,9] <- 0

#index pal <- doubt we will ever have this information 
input_data$use_index_pal = matrix(0, nrow = n_years, ncol = input_data$n_indices) # 1 = fit, 0 = don't fit

#### more information and parameters ####

#maturity 
maturity <- asap3$dat$maturity
input_data$maturity = as.matrix(maturity) # maturity-at-age

#weight-at-age matrices 
input_data$waa <- input_asap$data$waa 

# weight-at-age pointers information:
input_data$waa_pointer_fleets = c(1,2,2) #input_asap$data$waa_pointer_fleets; giving rec disc the same as rec land for now
input_data$waa_pointer_indices = input_asap$data$waa_pointer_indices
input_data$waa_pointer_totcatch = input_asap$data$waa_pointer_totcatch
input_data$waa_pointer_ssb = input_asap$data$waa_pointer_ssb
input_data$waa_pointer_jan1 = input_asap$data$waa_pointer_jan1

##selex pointers
input_data$selblock_pointer_fleets = input_asap$data$selblock_pointer_fleets #this is going to need to be changed later anyways 
input_data$selblock_pointer_indices = input_asap$data$selblock_pointer_indices

#other things
input_data$fracyr_SSB <- input_asap$data$fracyr_SSB 
#input_data$Fbar_ages = 1:8
input_data$bias_correct_process = 1 # do process bias correction, 0 = no, 1 = yes
input_data$bias_correct_observation = 1

##parameters 

#catchability
input_data$q <- asap3$dat$q_ini[1:input_data$n_indices] #rep(1.125e-10, times = input_data$n_indices)

#n1 pars 
input_data$N1_ini <- asap3$dat$N1_ini

#natural mortality 
M <- asap3$dat$M

saveRDS(input_data, "~/Desktop/WHAMdiscards/ChapterVersion/bluefish/bluefish_growth_inputdata_split_updated.rds")


