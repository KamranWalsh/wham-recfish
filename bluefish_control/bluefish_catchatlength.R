
#initial code for calculating catch-at-length from bluefish data 

#Questions/things I'm unsure about 
# discrepancies between MRIP weight and calculated weight from catch-at-length
# in 2010s - discrepancies between MRIP numbers and assessment numbers, between MRIP aggregate numbers and MRIP stratified sums, between calculated numbers and assessment numbers, etc. 
# methodology for back-calculating catch-at-length in numbers from commercial landings in weight
# for bluefish catch-at-length, are commercial landings and discards in weight combined before or after applying the length frequencies if there are shared length frequencies? 
# methodology for expanding commercial lengths and "borrowing" commercial lengths in cases of inadequate samples 
# how commercial landed lengths were used for discards if discard data do not have same stratification groupings 

library(dplyr)
library(tidyr)
library(data.table)
library(tibble)
library(readxl)
library(stringr)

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

#get pooled LW parameters <- just doing this for now before stratifying 

LW_averaged <- tibble(
  HALF = "none", #just putting this in to left join 
  a = (0.00001288211+0.00001233176)/2,
  b = (2.983707+3.019130)/2
) 

############### NO STRATIFICATION ############### 

######## recreational landings #########

#read in landings 

#biomass for aggregate landings 
recland_kg <- read_excel("~/Desktop/WHAMdiscards/bluefishdata/bluefish_ab1.xlsx", sheet = "Weights(kg)")
recland_kg$`Harvest (A+B1) Total Weight (kg)` <- as.numeric(recland_kg$`Harvest (A+B1) Total Weight (kg)`) #NAs are the ones that are missing and labeled as "." in file 

#calculate aggregate landings in mt <- this gets to a different solution than calculating from recreational catch-at-length in numbers and L-W
recland_year_aggregate <-  recland_kg %>%
  group_by(Year) %>%
  summarise(TOTAL_KGS_LAND = sum(`Harvest (A+B1) Total Weight (kg)`, na.rm = TRUE)) %>% #needs to stay in kg for L-W calculation 
  ungroup() %>%
  rename(YEAR = Year) %>%
  mutate(TOTAL_MT_LAND = TOTAL_KGS_LAND/1000)

#numbers for catch at length 
recland_num <- read_excel("~/Desktop/WHAMdiscards/bluefishdata/bluefish_ab1.xlsx", sheet = "Numbers")
recland_num$`Total Harvest (A+B1)` <- as.numeric(recland_num$`Total Harvest (A+B1)`) #NAs are the ones that are missing and labeled as "." in file 

#length frequency data 
reclen <-  read.csv("~/Desktop/WHAMdiscards/bluefishdata/BLF_RECLEN_1985_2024.csv")

#get min and max length bins 
minlengthbin <- min(reclen$LENGTH) #2 
maxlengthbin <- max(reclen$LENGTH) #100

#calculate catch at length 

#get the total catch in numbers
recland_year_num <-  recland_num %>%
  group_by(Year) %>%
  summarise(TOTAL_NUM_LAND = sum(`Total Harvest (A+B1)`, na.rm = TRUE)) %>%
  ungroup() %>%
  rename(YEAR = Year)

#get ab1 length frequencies
reclen_ab1 <- reclen %>%
  filter(DISPOSITION == "HARVEST") %>%
  group_by(YEAR, LENGTH) %>% 
  summarise(LENGTH_FREQ = sum(NUMBER), .groups = "drop") %>%
  complete(
    YEAR,
    LENGTH = minlengthbin:maxlengthbin,
    fill = list(LENGTH_FREQ = 0)
  ) %>%
  ungroup()

#plot pooled length frequencies
reclen_ab1_plot <- reclen_ab1 %>%
  group_by(LENGTH) %>%
  summarise(TOTALLENGTHBIN = sum(LENGTH_FREQ), .groups = "drop") %>%
  mutate(proportion = TOTALLENGTHBIN/sum(TOTALLENGTHBIN)) %>%
  ungroup()

plot(reclen_ab1_plot$proportion ~ reclen_ab1_plot$LENGTH, type = "h", lwd = 2) 
#looks the same as Wood 2022a WP and assessment report plots

#calculate catch-at-length of recreational landings <- not necessary if ab1s are already expanded
recland_catchatlength <- reclen_ab1 %>%
  left_join(recland_year_num, by = c("YEAR")) %>%
  group_by(YEAR) %>% # add dataframe
  mutate(p = LENGTH_FREQ/sum(LENGTH_FREQ)) %>% #calculate proportion at length for each year
  ungroup() %>%
  mutate(catchatlength_land = p * TOTAL_NUM_LAND)

#calculate aggregate biomass of recreational landings from catch-at-length
recland_year_aggregate_ab1 <- recland_catchatlength %>%
  mutate(HALF = "none") %>% #put this in to left join with LW
  left_join(LW_averaged, by = "HALF") %>% #join data frame
  mutate(w_mean = a * (LENGTH^b)) %>% #convert each length bin to mean weight 
  mutate(recland_biomass_kg = catchatlength_land * w_mean) %>% # convert catch in numbers to catch in weight (kg)
  group_by(YEAR) %>%
  summarise(TOTAL_KGS_LAND = sum(recland_biomass_kg, na.rm = TRUE),
            TOTAL_MT_LAND = sum(recland_biomass_kg, na.rm = TRUE)/1000) %>% #divide by 1000 to get to mt
            ungroup()
#not the same as in assessment report but L-W relationship in this example is different 

######## recreational discards #########

#read in discards (only have b2 by count)
recdisc_num <- read_excel("~/Desktop/WHAMdiscards/bluefishdata/bluefish_b2.xlsx", sheet = "Discards(Number)")
recdisc_num$`Released Alive (B2)` <- as.numeric(recdisc_num$`Released Alive (B2)`) #not sure why this entered as numeric; missing value 1615 (1616 in excel) already read as NA

#get the total discards in numbers and apply discard mortality rate 
recdisc_num_dead <- recdisc_num %>% 
  mutate(recdisc_dead = `Released Alive (B2)`*0.094) %>% #calculate dead discard from total b2s
  rename(YEAR = Year) %>% 
  group_by(YEAR) %>%
  summarise(recdisc = sum(`Released Alive (B2)`, na.rm = TRUE),
    recdisc_dead = sum(recdisc_dead, na.rm = TRUE)) %>% #aggregate dead discards by number 
  ungroup()

#get b2 length frequencies 
reclen_b2 <- reclen %>%
  filter(DISPOSITION == "RELEASE") %>%
  group_by(YEAR, LENGTH) %>% 
  summarise(LENGTH_FREQ = sum(NUMBER), .groups = "drop") %>%
  complete(
    YEAR,
    LENGTH = minlengthbin:maxlengthbin,
    fill = list(LENGTH_FREQ = 0)
  ) %>%
  ungroup()

#plot pooled length frequencies
reclen_b2_plot <- reclen_b2 %>%
  group_by(LENGTH) %>%
  summarise(TOTALLENGTHBIN = sum(LENGTH_FREQ), .groups = "drop") %>%
  mutate(proportion = TOTALLENGTHBIN/sum(TOTALLENGTHBIN)) %>%
  ungroup()
  
plot(reclen_b2_plot$proportion ~ reclen_b2_plot$LENGTH, type = "h", lwd = 2) 
#looks the same as Wood 2022a WP and assessment report plots

#calculate catch-at-length using b2 length frequencies 
recdisc_catchatlength_b2 <- reclen_b2 %>%
  filter(YEAR >= 1985) %>% #don't need anything less than that
  left_join(recdisc_num_dead, by = c("YEAR")) %>%
  group_by(YEAR) %>% # add dataframe
  mutate(p = LENGTH_FREQ/sum(LENGTH_FREQ)) %>% #calculate proportion at length for each year
  ungroup() %>%
  mutate(catchatlength_discard = p * recdisc_dead) #scale proportions by total catch in numbers
  
# calculate aggregate biomass of discards using L-W and b2 length frequencies 
recdisc_biomass_b2 <- recdisc_catchatlength_b2 %>%
  mutate(HALF = "none") %>% #put this in to left join with LW
  left_join(LW_averaged, by = "HALF") %>% #join data frame
  mutate(w_mean = a * (LENGTH^b)) %>% #convert each length bin to mean weight 
  mutate(recdisc_biomass_kg = catchatlength_discard * w_mean) %>% # convert catch in numbers to catch in weight (kg)
  group_by(YEAR) %>%
  summarise(TOTAL_KGS_DISC = sum(recdisc_biomass_kg, na.rm = TRUE),
            TOTAL_MT_DISC = sum(recdisc_biomass_kg, na.rm = TRUE)/1000) %>% #divide by 1000 to get to mt
  ungroup()
  
######## recreational catch ##########

#aggregate recreational catch-at-length

# landings + discards with b2 length frequencies 
reccatchatlength_b2 <- recland_catchatlength %>%
  left_join(recdisc_catchatlength_b2, by = c("YEAR", "LENGTH")) %>%
  mutate(TOTAL_NUM_CATCHATLENGTH = catchatlength_land+catchatlength_discard) %>%
  select(YEAR, LENGTH, TOTAL_NUM_CATCHATLENGTH)

#calculate biomass 

#first from aggregate-catch-at-length and L-W
reccatch_biomass_b2 <- reccatchatlength_b2 %>%
  mutate(HALF = "none") %>% #put this in to left join with LW
  left_join(LW_averaged, by = "HALF") %>% #join data frame
  mutate(w_mean = a * (LENGTH^b)) %>% #convert each length bin to mean weight 
  mutate(reccatch_biomass_kg = TOTAL_NUM_CATCHATLENGTH * w_mean) %>% # convert catch in numbers to catch in weight (kg)
  group_by(YEAR) %>%
  summarise(TOTAL_KGS_CATCH = sum(reccatch_biomass_kg, na.rm = TRUE),
            TOTAL_MT_CATCH = sum(reccatch_biomass_kg, na.rm = TRUE)/1000) %>% #divide by 1000 to get to mt
  ungroup()

#next by adding MRIP query rec landings in kg and calculated discards biomass <- reaches different solution as reccatch_biomass_b2
reccatch_b2 <- recland_year_aggregate %>% 
  left_join(recdisc_biomass_b2, by = "YEAR") %>% 
  mutate(TOTAL_KG_CATCH = TOTAL_KGS_LAND+TOTAL_KGS_DISC,
         TOTAL_MT_CATCH = TOTAL_MT_LAND+TOTAL_MT_DISC)

#this method of calculating by just adding calculated rec landing and discard biomass together reaches same solution as reccatch_biomass_b2
reccatch_b2_2 <- recland_year_aggregate_ab1 %>%
  left_join(recdisc_biomass_b2, by = "YEAR") %>% 
  mutate(TOTAL_KG_CATCH = TOTAL_KGS_LAND+TOTAL_KGS_DISC,
         TOTAL_MT_CATCH = TOTAL_MT_LAND+TOTAL_MT_DISC)

######## commercial landings ##########

#read in landings data 
comland <-  read.csv("~/Desktop/WHAMdiscards/bluefishdata/BLF_COMland_1982_2024.csv")

#aggregate commercial landings in biomass 
comland_year <-  comland %>%
  group_by(YEAR) %>%
  summarise(TOTAL_LBS_LAND = sum(LIVE_POUNDS, na.rm = TRUE),
            TOTAL_KG_LAND = TOTAL_LBS_LAND*0.453592,
            TOTAL_MT_LAND = TOTAL_LBS_LAND/2204.62) %>%
  ungroup()

#commercial landings catch-at-length in numbers 

#read in length data 
comlen <- read.csv("~/Desktop/WHAMdiscards/bluefishdata/BLF_COMLEN_1985_2024.csv")

#get min and max length bins <- makes more sense to just use the exact same for rec and commercial
minlengthbin_comm <- min(reclen$LENGTH) #3 for comm to get to lowest rec discard length bin, 2 for rec
maxlengthbin_comm <- max(reclen$LENGTH) #90 for comm, 100 for rec

#get commercial length frequencies 
comlen_binned <- comlen %>%
  group_by(YEAR, LENGTH) %>% 
  summarise(LENGTH_FREQ = sum(COUNT), .groups = "drop") %>%
  complete(
    YEAR,
    LENGTH = minlengthbin_comm:maxlengthbin_comm,
    fill = list(LENGTH_FREQ = 0)
  ) %>%
  ungroup()

#calculate catch-at-length from landings in biomass and length frequency data 
comlandatlength <- comlen_binned %>% #length observations (not expanded)
  left_join(comland_year, by = "YEAR") %>% #annual landings data frame 
  mutate(HALF = "none") %>% #put this in to left join with LW
  left_join(LW_averaged, by = "HALF") %>% #join data frame
  mutate(w_mean = a * (LENGTH^b)) %>% #convert each length bin to mean weight 
  group_by(YEAR) %>%
  mutate(p = LENGTH_FREQ/sum(LENGTH_FREQ)) %>% #calculate proportion-at-length
  ungroup() %>%
  mutate(commbiomassatlength_kg = p * TOTAL_KG_LAND) %>% #calculate proportion of biomass in each length bin 
  mutate(catchatlength_commland = commbiomassatlength_kg / w_mean, #convert catch-at-length in biomass to catch-at-length in numbers
         catchatlength_commland_1000s =  catchatlength_commland/1000)

#try getting back to aggregate biomass from commercial catch-at-length in numbers
commland_year_aggregate <- comlandatlength %>%
  mutate(comland_biomass_kg = catchatlength_commland * w_mean) %>% # convert catch in numbers to catch in weight (kg)
  group_by(YEAR) %>%
  summarise(TOTAL_KGS_LAND = sum(comland_biomass_kg, na.rm = TRUE),
            TOTAL_MT_LAND = sum(comland_biomass_kg, na.rm = TRUE)/1000) %>% #divide by 1000 to get to mt
  ungroup()
  
######## commercial discards ##########

#read in discards data 
comdisc <- read.csv("~/Desktop/WHAMdiscards/bluefishdata/BLF_COMDISC_1989_2024.csv")

#aggregate commercial discards in biomass 
comdisc_year <-  comdisc %>%
  group_by(YEAR) %>%
  summarise(TOTAL_LBS_DISC = sum(D2..lbs., na.rm = TRUE)*0.32, #calculate dead discard
            TOTAL_KG_DISC = TOTAL_LBS_DISC*0.453592,
            TOTAL_MT_DISC = TOTAL_LBS_DISC/2204.62) %>%
  ungroup()

#commercial discards catch-at-length in numbers 

#using same length frequency data as landings 

#calculate catch-at-length from discards in biomass and length frequency data 
comdiscatlength <- comlen_binned %>%
  left_join(comdisc_year, by = "YEAR") %>%
  mutate(HALF = "none") %>% #put this in to left join with LW
  left_join(LW_averaged, by = "HALF") %>% #join data frame
  mutate(w_mean = a * (LENGTH^b)) %>% #convert each length bin to mean weight 
  group_by(YEAR) %>%
  mutate(p = LENGTH_FREQ/sum(LENGTH_FREQ)) %>% #calculate proportion-at-length
  ungroup() %>%
  mutate(commdiscbiomassatlength_kg = p * TOTAL_KG_DISC) %>% #calculate proportion of biomass in each length bin 
  mutate(catchatlength_commdisc = commdiscbiomassatlength_kg / w_mean, #convert catch-at-length in biomass to catch-at-length in numbers
         catchatlength_commdisc_1000s =  catchatlength_commdisc/1000) %>%
  replace(is.na(.), 0) #for 1985-89 w/no recorded discards

#try getting back to aggregate biomass from commercial discards-at-length in numbers
commdisc_year_aggregate <- comdiscatlength %>%
  mutate(comdisc_biomass_kg = catchatlength_commdisc * w_mean) %>% # convert catch in numbers to catch in weight (kg)
  group_by(YEAR) %>%
  summarise(TOTAL_KGS_LAND = sum(comdisc_biomass_kg, na.rm = TRUE),
            TOTAL_MT_LAND = sum(comdisc_biomass_kg, na.rm = TRUE)/1000) %>% #divide by 1000 to get to mt
  ungroup()
  
######## commercial catch ###########

#aggregate commercial catch from landings data 
comcatch_year <- comland_year %>%
  left_join(comdisc_year, by = "YEAR") %>%
  mutate(TOTAL_LBS_LAND = replace_na(TOTAL_LBS_LAND,0),
         TOTAL_KG_LAND = replace_na(TOTAL_LBS_LAND,0),
         TOTAL_MT_LAND = replace_na(TOTAL_MT_LAND,0),
         TOTAL_LBS_DISC = replace_na(TOTAL_LBS_DISC,0),
         TOTAL_KG_DISC = replace_na(TOTAL_LBS_DISC,0),
         TOTAL_MT_DISC = replace_na(TOTAL_MT_DISC,0),
         TOTAL_LBS_CATCH = TOTAL_LBS_LAND+TOTAL_LBS_DISC,
         TOTAL_KG_CATCH = TOTAL_LBS_LAND+TOTAL_LBS_DISC,
         TOTAL_MT_CATCH = TOTAL_MT_LAND+TOTAL_MT_DISC)

#aggregate commercial catch-at-length

# landings + discards 
comcatchatlength <- comlandatlength %>%
  left_join(comdiscatlength, by = c("YEAR", "LENGTH")) %>%
  mutate(TOTAL_NUM_CATCHATLENGTH = catchatlength_commland+catchatlength_commdisc) %>%
  select(YEAR, LENGTH, TOTAL_NUM_CATCHATLENGTH)

#calculate biomass to see if it adds up 
comcatch_biomass <- comcatchatlength %>%
  mutate(HALF = "none") %>% #put this in to left join with LW
  left_join(LW_averaged, by = "HALF") %>% #join data frame
  mutate(w_mean = a * (LENGTH^b)) %>% #convert each length bin to mean weight 
  mutate(comcatch_biomass_kg = TOTAL_NUM_CATCHATLENGTH * w_mean) %>% # convert catch in numbers to catch in weight (kg)
  group_by(YEAR) %>%
  summarise(TOTAL_KGS_CATCH = sum(comcatch_biomass_kg, na.rm = TRUE),
            TOTAL_MT_CATCH = sum(comcatch_biomass_kg, na.rm = TRUE)/1000) %>% #divide by 1000 to get to mt
  ungroup()
  
#this appears to be adding up properly

############### PUTTING STRATIFICATION INTO THE CATCH-AT-LENGTH CALCULATIONS ###############

######## recreational landings #########

##### stratify by region and season 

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

#calculate aggregate biomass of recreational landings from catch-at-length and seasonal L-W parameters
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
#View(recland_year_aggregate_ab1_strat)

######## recreational discards #########

##### stratify by region and season 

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

#calculate aggregate biomass of recreational discards from catch-at-length and seasonal L-W parameters
recdisc_year_aggregate_b2_strat <- recdisc_catchatlength_strat %>%
  left_join(LW_bound, by = "HALF") %>% #join data frame
  mutate(w_mean = a * (LENGTH^b)) %>% #convert each length bin to mean weight 
  mutate(recdisc_biomass_kg = catchatlength_disc * w_mean) %>% # convert catch in numbers to catch in weight (kg)
  group_by(YEAR) %>%
  summarise(TOTAL_KGS_DISC = sum(recdisc_biomass_kg, na.rm = TRUE),
            TOTAL_MT_DISC = sum(recdisc_biomass_kg, na.rm = TRUE)/1000) %>% #divide by 1000 to get to mt
  ungroup()

######## recreational catch ######## 

#recreational catch-at-length 
recdisc_catchatlength_strat_combined <- recdisc_catchatlength_strat %>%
  group_by(YEAR, LENGTH) %>%
  summarise(catchatlength_disc_total = sum(catchatlength_disc, na.rm = TRUE)) 

recland_catchatlength_strat_combined <- recland_catchatlength_strat %>%
  group_by(YEAR, LENGTH) %>%
  summarise(catchatlength_land_total = sum(catchatlength_land, na.rm = TRUE))

reccatchatlength_combined <- recdisc_catchatlength_strat_combined %>%
  left_join(recland_catchatlength_strat_combined, by = c("YEAR", "LENGTH")) %>%
  mutate(catchatlength_total = catchatlength_disc_total+catchatlength_land_total)

#aggregate recreational biomass 
reccatch_biomass_strat <- recdisc_year_aggregate_b2_strat %>% 
  left_join(recland_year_aggregate_ab1_strat, by = "YEAR") %>%
  mutate(TOTAL_KGS_CATCH = TOTAL_KGS_DISC+TOTAL_KGS_LAND,
         TOTAL_MT_CATCH = TOTAL_MT_DISC+TOTAL_MT_LAND)
#View(reccatch_biomass_strat)

#this actually seems like the closest so far

######## commercial landings #########

#aggregate commercial landings in biomass 
comland_year_region <-  comland %>%
  #mutate(HALF = ifelse(QTR %in% c(1,2), 1,2)) %>%
  #mutate(HALF = as.character(HALF)) %>%
  mutate(
    REGION = case_when(
      STATE_POSTAL %in% c("ME","NH","MA","RI","CT","NY","NJ","DE","MD") ~ "ME-MD",
      STATE_POSTAL %in% c("VA","VA - PRFC","VA (offshore)","VA (inshore)") ~ "VA",
      STATE_POSTAL == "NC" ~ "NC",
      STATE_POSTAL %in% c("SC","GA","FL") ~ "SC-FL",
      TRUE ~ "OTHER"
    )) %>% 
  group_by(YEAR, REGION, MKT, QTR) %>%
  summarise(TOTAL_LBS_LAND = sum(LIVE_POUNDS, na.rm = TRUE),
            TOTAL_KG_LAND = TOTAL_LBS_LAND*0.453592,
            TOTAL_MT_LAND = TOTAL_LBS_LAND/2204.62) %>%
  ungroup()  %>% 
  complete(
    YEAR,
    REGION = c("ME-MD", "VA", "NC", "SC-FL"),
    QTR = 1:4,
    MKT,
    fill = list(
      TOTAL_LBS_LAND = 0,
      TOTAL_KG_LAND  = 0,
      TOTAL_MT_LAND  = 0
    )
  )

#from working paper 
# ME-VA <- length data expanded by market category and quarter, with results merged into half-year periods 
#    market category/quarters with inadequate length samples were filled with length information from adjacent quarters within the same market category 
#    market category/quarters with landings and no associated lengths were combined with landings information from adjacent quarters 
# NC <- "expanded by respective landings, gear, and market grade"
# FL <- same as in assessment report, except "if half year information for length or landings were inadequate, expansion was carried out at an annual level"

###### extract commercial length data 

### ME-VA length observations
comlen_binned_MEVA <- comlen %>%
  filter(ST %in% c("ME", "MA", "MD", "NH", "NJ", "NY", "RI", "VA")) %>% 
  group_by(YEAR, LENGTH, QTR, MARKET) %>% 
  summarise(LENGTH_FREQ = sum(COUNT), .groups = "drop") %>%
  complete(
    YEAR,
    QTR,
    MARKET,
    LENGTH = minlengthbin_comm:maxlengthbin_comm,
    fill = list(LENGTH_FREQ = 0)
  )

#plot to see if it matches WP

#regional by qtr

qtr1 <- comlen_binned_MEVA %>% filter(QTR == 1) %>%
  group_by(LENGTH) %>%
  summarise(TOTALLENGTHBIN = sum(LENGTH_FREQ), .groups = "drop") %>%
  mutate(proportion = TOTALLENGTHBIN/sum(TOTALLENGTHBIN))

qtr2 <- comlen_binned_MEVA %>% filter(QTR == 2) %>%
  group_by(LENGTH) %>%
  summarise(TOTALLENGTHBIN = sum(LENGTH_FREQ), .groups = "drop") %>%
  mutate(proportion = TOTALLENGTHBIN/sum(TOTALLENGTHBIN))

qtr3 <- comlen_binned_MEVA %>% filter(QTR == 3) %>%
  group_by(LENGTH) %>%
  summarise(TOTALLENGTHBIN = sum(LENGTH_FREQ), .groups = "drop") %>%
  mutate(proportion = TOTALLENGTHBIN/sum(TOTALLENGTHBIN))

qtr4 <- comlen_binned_MEVA %>% filter(QTR == 4) %>%
  group_by(LENGTH) %>%
  summarise(TOTALLENGTHBIN = sum(LENGTH_FREQ), .groups = "drop") %>%
  mutate(proportion = TOTALLENGTHBIN/sum(TOTALLENGTHBIN))

plot(qtr1$TOTALLENGTHBIN ~ qtr1$LENGTH, type = "h", lwd = 2)
plot(qtr2$TOTALLENGTHBIN ~ qtr2$LENGTH, type = "h", lwd = 2)
plot(qtr3$TOTALLENGTHBIN ~ qtr3$LENGTH, type = "h", lwd = 2)
plot(qtr4$TOTALLENGTHBIN ~ qtr4$LENGTH, type = "h", lwd = 2) 

### NC length observations 
comlen_binned_NC <- comlen %>%
  filter(ST == "NC") %>% 
  group_by(YEAR, LENGTH, QTR, MARKET) %>% 
  summarise(LENGTH_FREQ = sum(COUNT), .groups = "drop") %>%
  complete(
    YEAR,
    QTR,
    MARKET,
    LENGTH = minlengthbin_comm:maxlengthbin_comm,
    fill = list(LENGTH_FREQ = 0)
  )

#plot to see if it matches WP

#regional by qtr

qtr1 <- comlen_binned_NC %>% filter(QTR == 1) %>%
  group_by(LENGTH) %>%
  summarise(TOTALLENGTHBIN = sum(LENGTH_FREQ), .groups = "drop") %>%
  mutate(proportion = TOTALLENGTHBIN/sum(TOTALLENGTHBIN))

qtr2 <- comlen_binned_NC %>% filter(QTR == 2) %>%
  group_by(LENGTH) %>%
  summarise(TOTALLENGTHBIN = sum(LENGTH_FREQ), .groups = "drop") %>%
  mutate(proportion = TOTALLENGTHBIN/sum(TOTALLENGTHBIN))

qtr3 <- comlen_binned_NC %>% filter(QTR == 3) %>%
  group_by(LENGTH) %>%
  summarise(TOTALLENGTHBIN = sum(LENGTH_FREQ), .groups = "drop") %>%
  mutate(proportion = TOTALLENGTHBIN/sum(TOTALLENGTHBIN))

qtr4 <- comlen_binned_NC %>% filter(QTR == 4) %>%
  group_by(LENGTH) %>%
  summarise(TOTALLENGTHBIN = sum(LENGTH_FREQ), .groups = "drop") %>%
  mutate(proportion = TOTALLENGTHBIN/sum(TOTALLENGTHBIN))

plot(qtr1$TOTALLENGTHBIN ~ qtr1$LENGTH, type = "h", lwd = 2)
plot(qtr2$TOTALLENGTHBIN ~ qtr2$LENGTH, type = "h", lwd = 2)
plot(qtr3$TOTALLENGTHBIN ~ qtr3$LENGTH, type = "h", lwd = 2)
plot(qtr4$TOTALLENGTHBIN ~ qtr4$LENGTH, type = "h", lwd = 2) 

# unclear what gear designations were used to expand NC as there are a lot of them; assessment report says that ME-NC were expanded the same way so will do it like that for now 

### ME-NC length observations
comlen_binned_MENC <- comlen %>%
  filter(ST %in% c("ME", "MA", "MD", "NH", "NJ", "NY", "RI", "VA", "NC")) %>% 
  group_by(YEAR, LENGTH, QTR, MARKET) %>% 
  summarise(LENGTH_FREQ = sum(COUNT), .groups = "drop") %>%
  complete(
    YEAR,
    QTR,
    MARKET,
    LENGTH = minlengthbin_comm:maxlengthbin_comm,
    fill = list(LENGTH_FREQ = 0)
  )

### FL length observations 
comlen_binned_FL <- comlen %>%
  filter(ST == "FL") %>% 
  group_by(YEAR, LENGTH, QTR, MARKET) %>% 
  summarise(LENGTH_FREQ = sum(COUNT), .groups = "drop") %>%
  complete(
    YEAR,
    QTR,
    MARKET,
    LENGTH = minlengthbin_comm:maxlengthbin_comm,
    fill = list(LENGTH_FREQ = 0)
  )

###### expand commercial length frequencies 

### ME-NC 

# filter out landings data 
comland_year_region_MENC <- comland_year_region %>%
  filter(REGION %in% c("ME-MD", "VA", "NC")) %>%
  group_by(YEAR, QTR, MKT) %>%
  summarise(TOTAL_LBS_LAND = sum(TOTAL_LBS_LAND),
            TOTAL_KG_LAND = sum(TOTAL_KG_LAND),
            TOTAL_MT_LAND = sum(TOTAL_MT_LAND)) %>%
  rename(MARKET = MKT)

#remove instances where there are no landings in a year/market/qtr category
comlandatlength_MENC_landings <- comlen_binned_MENC %>%
  left_join(comland_year_region_MENC, by = c("YEAR", "MARKET", "QTR")) %>%
  mutate(HALF = ifelse(QTR %in% c(1:2), "1", "2")) %>% #put this in to left join with LW
  group_by(YEAR, MARKET, QTR) %>%
  filter(!is.na(TOTAL_KG_LAND) & TOTAL_KG_LAND > 0) %>%
  ungroup()

#remove year/market/quarter groupings with no length observations <- I don't understand what is meant by combining groups with landings and no length observations with landings from an adjacent groups
#for now I am just going to also borrow length distributions in similar fashion for the groups with <30 and >0 
comlen_filtered_MENC <- comlen_binned_MENC %>%
  group_by(YEAR, MARKET, QTR) %>%
  #filter(sum(LENGTH_FREQ, na.rm = TRUE) > 0) %>% #remove this to test effect of doing this on everything <30, including 0 
  ungroup()

#identify reference table that has >30 observations to be "donor" group (not sure what number was the cutoff for "inadequate" so using 30 for now since it was the cutoff for b2s)
donors <- comlen_binned_MENC %>%
  group_by(YEAR, MARKET, QTR) %>%
  summarise(total_freq = sum(LENGTH_FREQ, na.rm = TRUE), .groups = "drop") %>%
  filter(total_freq >= 30) %>%
  mutate(time_val = YEAR + (as.numeric(QTR) - 1) / 4) %>%
  select(MARKET, total_freq, donor_year = YEAR, donor_qtr = QTR, donor_time = time_val)

#identify reference table that has <30 observations to be "recipient" group
recipients <- comlen_binned_MENC %>%
  group_by(YEAR, MARKET, QTR) %>%
  summarise(total_freq = sum(LENGTH_FREQ, na.rm = TRUE), .groups = "drop") %>%
  filter(total_freq < 30) %>%
  mutate(time_val = YEAR + (as.numeric(QTR) - 1) / 4) %>%
  select(MARKET, total_freq, recipient_year = YEAR, recipient_qtr = QTR, recipient_time = time_val) #%>%
#filter(total_freq > 0) #remove this to test effect of doing this on everything <30, including 0 

#expand length frequencies, borrowing from nearest quarter within market category if sum(LENGTH_FREQ) within year/market/qtr < 30 
LW_bound$HALF <- as.character(LW_bound$HALF)

comlandatlength_final_0to30_MENC <- comlen_filtered_MENC %>%
  left_join(comland_year_region_MENC, by = c("YEAR", "MARKET", "QTR")) %>% 
  filter(!is.na(TOTAL_KG_LAND) & TOTAL_KG_LAND > 0) %>%
  group_by(YEAR, MARKET, QTR) %>%   # calculate current group totals to identify instances where length distributions need to be borrowed
  mutate(
    total_freq = sum(LENGTH_FREQ, na.rm = TRUE),
    has_enough_data = ifelse(total_freq >= 30, "yes", "no"),
    current_time = YEAR + (as.numeric(QTR) - 1) / 4
  ) %>%
  ungroup() %>%
  left_join(donors, by = "MARKET", relationship = "many-to-many") %>% #find the nearest "donor" within the same market category
  mutate(time_dist = abs(current_time - donor_time)) %>%
  group_by(YEAR, MARKET, QTR, LENGTH) %>%
  filter(time_dist == min(time_dist, na.rm = TRUE) | is.na(time_dist)) %>%
  slice(1) %>% # handle ties in distance
  ungroup() %>%
  left_join(
    comlen_binned_MENC %>% select(YEAR, MARKET, QTR, LENGTH, donor_freq = LENGTH_FREQ),   # pull the length frequencies from the donors
    by = c("donor_year" = "YEAR", "MARKET" = "MARKET", "donor_qtr" = "QTR", "LENGTH" = "LENGTH")
  ) %>%
  mutate(
    LENGTH_FREQ_FINAL = ifelse(has_enough_data == "no", donor_freq, LENGTH_FREQ),     # if the current group has < 30 samples, use the donor's frequency
    HALF = ifelse(QTR %in% c(1, 2), "1", "2")
  ) %>%
  left_join(LW_bound, by = "HALF") %>%
  mutate(w_mean = a * (LENGTH^b)) %>%
  group_by(YEAR, MARKET, QTR) %>%
  mutate(p = LENGTH_FREQ_FINAL / sum(LENGTH_FREQ_FINAL, na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(
    commbiomassatlength_kg = p * TOTAL_KG_LAND,
    catchatlength_commland = commbiomassatlength_kg / w_mean,
    catchatlength_commland_1000s = catchatlength_commland / 1000
  )

#clean up the dataframe
comlandatlength_final_0to30_MENC_clean <- comlandatlength_final_0to30_MENC %>%
  select(YEAR, MARKET, QTR, LENGTH, TOTAL_LBS_LAND, TOTAL_KG_LAND, TOTAL_MT_LAND, 
         LENGTH_FREQ_FINAL, HALF, a, b, w_mean, p, commbiomassatlength_kg, catchatlength_commland, 
         catchatlength_commland_1000s)

### do NC separately so we can borrow donor/recipient length frequency data for FL 1985-1991

# filter out landings data 
comland_year_region_NC <- comland_year_region %>%
  filter(REGION %in% c("NC")) %>%
  group_by(YEAR, QTR, MKT) %>%
  summarise(TOTAL_LBS_LAND = sum(TOTAL_LBS_LAND),
            TOTAL_KG_LAND = sum(TOTAL_KG_LAND),
            TOTAL_MT_LAND = sum(TOTAL_MT_LAND)) %>%
  rename(MARKET = MKT)

#remove instances where there are no landings in a year/market/qtr category
comlandatlength_NC_landings <- comlen_binned_NC %>%
  left_join(comland_year_region_NC, by = c("YEAR", "MARKET", "QTR")) %>%
  mutate(HALF = ifelse(QTR %in% c(1:2), "1", "2")) %>% #put this in to left join with LW
  group_by(YEAR, MARKET, QTR) %>%
  filter(!is.na(TOTAL_KG_LAND) & TOTAL_KG_LAND > 0) %>%
  ungroup()

#remove year/market/quarter groupings with no length observations <- I don't understand what is meant by combining groups with landings and no length observations with landings from an adjacent groups
#for now I am just going to also borrow length distributions in similar fashion for the groups with <30 and >0 
comlen_filtered_NC <- comlen_binned_NC %>%
  group_by(YEAR, MARKET, QTR) %>%
  #filter(sum(LENGTH_FREQ, na.rm = TRUE) > 0) %>% #remove this to test effect of doing this on everything <30, including 0 
  ungroup()

#identify reference table that has >30 observations to be "donor" group
donors <- comlen_binned_NC %>%
  group_by(YEAR, MARKET, QTR) %>%
  summarise(total_freq = sum(LENGTH_FREQ, na.rm = TRUE), .groups = "drop") %>%
  filter(total_freq >= 30) %>%
  mutate(time_val = YEAR + (as.numeric(QTR) - 1) / 4) %>%
  select(MARKET, total_freq, donor_year = YEAR, donor_qtr = QTR, donor_time = time_val)

#identify reference table that has <30 observations to be "recipient" group
recipients <- comlen_binned_NC %>%
  group_by(YEAR, MARKET, QTR) %>%
  summarise(total_freq = sum(LENGTH_FREQ, na.rm = TRUE), .groups = "drop") %>%
  filter(total_freq < 30) %>%
  mutate(time_val = YEAR + (as.numeric(QTR) - 1) / 4) %>%
  select(MARKET, total_freq, recipient_year = YEAR, recipient_qtr = QTR, recipient_time = time_val) #%>%
#filter(total_freq > 0) #remove this to test effect of doing this on everything <30, including 0 

#expand length frequencies, borrowing from nearest quarter within market category if sum(LENGTH_FREQ) within year/market/qtr < 30 
LW_bound$HALF <- as.character(LW_bound$HALF)

comlandatlength_final_0to30_NC <- comlen_filtered_NC %>%
  left_join(comland_year_region_NC, by = c("YEAR", "MARKET", "QTR")) %>% 
  filter(!is.na(TOTAL_KG_LAND) & TOTAL_KG_LAND > 0) %>%
  group_by(YEAR, MARKET, QTR) %>%   # calculate current group totals to identify instances where length distributions need to be borrowed
  mutate(
    total_freq = sum(LENGTH_FREQ, na.rm = TRUE),
    has_enough_data = ifelse(total_freq >= 30, "yes", "no"),
    current_time = YEAR + (as.numeric(QTR) - 1) / 4
  ) %>%
  ungroup() %>%
  left_join(donors, by = "MARKET", relationship = "many-to-many") %>% #find the nearest "donor" within the same market category
  mutate(time_dist = abs(current_time - donor_time)) %>%
  group_by(YEAR, MARKET, QTR, LENGTH) %>%
  filter(time_dist == min(time_dist, na.rm = TRUE) | is.na(time_dist)) %>%
  slice(1) %>% # handle ties in distance
  ungroup() %>%
  left_join(
    comlen_binned_NC %>% select(YEAR, MARKET, QTR, LENGTH, donor_freq = LENGTH_FREQ),   # pull the length frequencies from the donors
    by = c("donor_year" = "YEAR", "MARKET" = "MARKET", "donor_qtr" = "QTR", "LENGTH" = "LENGTH")
  ) %>%
  mutate(
    LENGTH_FREQ_FINAL = ifelse(has_enough_data == "no", donor_freq, LENGTH_FREQ),     # if the current group has < 30 samples, use the donor's frequency
    HALF = ifelse(QTR %in% c(1, 2), "1", "2")
  ) %>%
  left_join(LW_bound, by = "HALF") %>%
  mutate(w_mean = a * (LENGTH^b)) %>%
  group_by(YEAR, MARKET, QTR) %>%
  mutate(p = LENGTH_FREQ_FINAL / sum(LENGTH_FREQ_FINAL, na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(
    commbiomassatlength_kg = p * TOTAL_KG_LAND,
    catchatlength_commland = commbiomassatlength_kg / w_mean,
    catchatlength_commland_1000s = catchatlength_commland / 1000
  )

#clean up the dataframe
comlandatlength_final_0to30_NC_clean <- comlandatlength_final_0to30_NC %>%
  select(YEAR, MARKET, QTR, LENGTH, TOTAL_LBS_LAND, TOTAL_KG_LAND, TOTAL_MT_LAND, 
         LENGTH_FREQ_FINAL, HALF, a, b, w_mean, p, commbiomassatlength_kg, catchatlength_commland, 
         catchatlength_commland_1000s)

### FL 

# 1985-1991 expand using NC length information; 1992-2001; expand by half year
# if half year information for lengths or landings were inadequate, expansion was carried out at annual level 

# filter out landings data 
comland_year_region_FL <- comland_year_region %>%
  filter(REGION %in% c("SC-FL")) %>%
  group_by(YEAR, QTR, MKT) %>%
  summarise(TOTAL_LBS_LAND = sum(TOTAL_LBS_LAND),
            TOTAL_KG_LAND = sum(TOTAL_KG_LAND),
            TOTAL_MT_LAND = sum(TOTAL_MT_LAND)) %>%
  rename(MARKET = MKT)

#1985-1991

#filter out years
comland_year_region_FL_1985 <- comland_year_region_FL %>% 
  filter(YEAR %in% c(1982:1991))

#filter out final length frequencies for NC (we don't need the expanded length information, just the final length frequencies w/substitutions)
comlandatlength_final_0to30_NC_clean_1985 <-comlandatlength_final_0to30_NC_clean %>%
  filter(YEAR %in% c(1982:1991)) %>%
  select(YEAR, QTR, MARKET, LENGTH, LENGTH_FREQ_FINAL)

LW_bound$HALF <- as.character(LW_bound$HALF)

#merge dataframes together and expand length frequencies for FL 1985-1991
comlandatlength_FL_1985 <- comlandatlength_final_0to30_NC_clean_1985 %>%
  left_join(comland_year_region_FL_1985, by = c("YEAR", "MARKET", "QTR")) %>%
  mutate(HALF = ifelse(QTR %in% c(1:2), "1", "2")) %>% #put this in to left join with LW
  group_by(YEAR, MARKET, QTR) %>%
  filter(!all(is.na(TOTAL_KG_LAND))) %>%
  ungroup() %>%
  left_join(LW_bound, by = "HALF") %>% #join data frame
  mutate(w_mean = a * (LENGTH^b)) %>% #convert each length bin to mean weight 
  group_by(YEAR, QTR, MARKET) %>%
  mutate(p = LENGTH_FREQ_FINAL/sum(LENGTH_FREQ_FINAL)) %>% #calculate proportion-at-length
  ungroup() %>%
  mutate(commbiomassatlength_kg = p * TOTAL_KG_LAND) %>% #calculate proportion of biomass in each length bin 
  mutate(catchatlength_commland = commbiomassatlength_kg / w_mean, #convert catch-at-length in biomass to catch-at-length in numbers
         catchatlength_commland_1000s =  catchatlength_commland/1000)

#1992-present

#filter out years, group by half year
comland_year_region_FL_1992 <- comland_year_region_FL %>% 
  filter(YEAR >= 1992) %>%
  mutate(HALF = ifelse(QTR %in% c(1,2), 1, 2)) %>%
  group_by(YEAR, HALF) %>% 
  summarise(TOTAL_LBS_LAND = sum(TOTAL_LBS_LAND, na.rm = TRUE),
            TOTAL_KG_LAND = sum(TOTAL_KG_LAND, na.rm = TRUE),
            TOTAL_MT_LAND = sum(TOTAL_MT_LAND, na.rm = TRUE))

# filter out lengths 
comlen_binned_FL_1992_halves <- comlen %>%
  filter(ST == "FL",
         YEAR >= 1992) %>%
  mutate(HALF = ifelse(QTR %in% c(1,2), 1, 2)) %>%
  group_by(YEAR, LENGTH, HALF) %>% 
  summarise(LENGTH_FREQ = sum(COUNT), .groups = "drop") %>%
  complete(
    YEAR,
    HALF,
    LENGTH = minlengthbin_comm:maxlengthbin_comm,
    fill = list(LENGTH_FREQ = 0)
  )

#for pulling years where we use annual frequencies <- double it so we can still merge by half and apply seasonal L-W
comlen_binned_FL_1992_annual <- comlen %>%
  filter(ST == "FL",
         YEAR >= 1992) %>%
  # Sum frequencies by Year and Length first (collapsing quarters)
  group_by(YEAR, LENGTH) %>% 
  summarise(LENGTH_FREQ = sum(COUNT, na.rm = TRUE), .groups = "drop") %>%
  complete(
    YEAR,
    LENGTH = minlengthbin_comm:maxlengthbin_comm,
    fill = list(LENGTH_FREQ = 0)
  ) %>%
  arrange(YEAR, LENGTH) %>%
  uncount(2) %>%
  group_by(YEAR, LENGTH) %>%
  mutate(HALF = row_number()) %>% 
  ungroup() %>%
  arrange(YEAR, HALF, LENGTH)

#identify recipient group <- no donor groups from adjacent categories here just annual length frequencies 
recipients <- comlen_binned_FL_1992_halves %>%
  group_by(YEAR, HALF) %>%
  summarise(total_freq = sum(LENGTH_FREQ, na.rm = TRUE), .groups = "drop") %>%
  filter(total_freq < 30) 

#extract years + halves with >30 length observations
halves_lengths <- comlen_binned_FL_1992_halves %>%
  group_by(YEAR, HALF) %>%
  mutate(total_freq = sum(LENGTH_FREQ, na.rm = TRUE)) %>%
  ungroup() %>%
  filter(total_freq >= 30)

#extract years and halves identified as recipient group
annual_lengths <- comlen_binned_FL_1992_annual %>%
  semi_join(recipients, by = c("YEAR", "HALF"))

#combine the dataframes
combined_florida_lengths <- bind_rows(halves_lengths, annual_lengths) %>%
  select(YEAR, HALF, LENGTH, LENGTH_FREQ_FINAL = LENGTH_FREQ)

LW_bound$HALF <- as.double(LW_bound$HALF)

#calculate expanded catch at length for FL post-1991 
comlandatlength_FL_1992 <- combined_florida_lengths %>%
  left_join(comland_year_region_FL_1992, by = c("YEAR", "HALF")) %>%
  group_by(YEAR, HALF) %>%
  filter(!all(is.na(TOTAL_KG_LAND))) %>%
  ungroup() %>%
  left_join(LW_bound, by = "HALF") %>% #join data frame
  mutate(w_mean = a * (LENGTH^b)) %>% #convert each length bin to mean weight 
  group_by(YEAR, HALF) %>%
  mutate(p = LENGTH_FREQ_FINAL/sum(LENGTH_FREQ_FINAL)) %>% #calculate proportion-at-length
  ungroup() %>%
  mutate(commbiomassatlength_kg = p * TOTAL_KG_LAND) %>% #calculate proportion of biomass in each length bin 
  mutate(catchatlength_commland = commbiomassatlength_kg / w_mean, #convert catch-at-length in biomass to catch-at-length in numbers
         catchatlength_commland_1000s =  catchatlength_commland/1000)

### combine ME-NC and FL to get annual catch-at-length vectors

## sum expanded catch-at-length per year for ME-NC
comlandatlength_final_0to30_MENC_clean_combined <- comlandatlength_final_0to30_MENC_clean %>%
  group_by(YEAR, LENGTH) %>%
  summarise(catchatlength_commland_combined = sum(catchatlength_commland, na.rm = TRUE),
            catchatlength_commland_combined_1000s = sum(catchatlength_commland_combined, na.rm = TRUE)/1000)

## sum expanded catch-at-length per year for FL
comlandatlength_FL_1985_grouped <- comlandatlength_FL_1985 %>%
  group_by(YEAR, LENGTH) %>%
  summarise(catchatlength_commland_combined = sum(catchatlength_commland, na.rm = TRUE),
            catchatlength_commland_combined_1000s = sum(catchatlength_commland_combined/1000, na.rm = TRUE))

comlandatlength_FL_1992_grouped <- comlandatlength_FL_1992 %>%
  group_by(YEAR, LENGTH) %>%
  summarise(catchatlength_commland_combined = sum(catchatlength_commland, na.rm = TRUE),
            catchatlength_commland_combined_1000s = sum(catchatlength_commland_combined/1000, na.rm = TRUE))

comlandatlength_FL_clean_combined <- rbind(comlandatlength_FL_1985_grouped,comlandatlength_FL_1992_grouped)

#form the final commercial landings catch-at-length dataframe
combined_commercial_catchatlength <- comlandatlength_final_0to30_MENC_clean_combined %>% 
  left_join(comlandatlength_FL_clean_combined, by = c("YEAR", "LENGTH")) %>%
  mutate(catchatlength_commland_combined_total = catchatlength_commland_combined.x + catchatlength_commland_combined.y , 
         catchatlength_commland_combined_total_000s = catchatlength_commland_combined_1000s.x + catchatlength_commland_combined_1000s.y) %>%
  select(YEAR, LENGTH, catchatlength_commland_combined_total, catchatlength_commland_combined_total_000s)

#form aggregate commercial landings biomass 

comlandatlength_final_0to30_MENC_clean_biomass <- comlandatlength_final_0to30_MENC_clean %>%
  group_by(YEAR) %>%
  summarise(TOTAL_KG_LAND = sum(commbiomassatlength_kg, na.rm = TRUE),
            TOTAL_MT_LAND = TOTAL_KG_LAND/1000) %>%
  ungroup()

comlandatlength_FL_1985_grouped_biomass <- comlandatlength_FL_1985 %>%
  group_by(YEAR) %>%
  summarise(TOTAL_KG_LAND = sum(commbiomassatlength_kg, na.rm = TRUE),
            TOTAL_MT_LAND = TOTAL_KG_LAND/1000) %>%
  ungroup()

comlandatlength_FL_1992_grouped_biomass <- comlandatlength_FL_1992 %>%
  group_by(YEAR) %>%
  summarise(TOTAL_KG_LAND = sum(commbiomassatlength_kg, na.rm = TRUE),
            TOTAL_MT_LAND = TOTAL_KG_LAND/1000) %>%
  ungroup()

comlandatlength_FL_clean_biomass <- rbind(comlandatlength_FL_1985_grouped_biomass, comlandatlength_FL_1992_grouped_biomass)

#form final aggregate biomass

commland_year_aggregate_strat <- comlandatlength_final_0to30_MENC_clean_biomass %>%
  left_join(comlandatlength_FL_clean_biomass, by = "YEAR") %>%
  mutate(TOTAL_KG_LAND = TOTAL_KG_LAND.x + TOTAL_KG_LAND.y,
         TOTAL_MT_LAND = TOTAL_MT_LAND.x + TOTAL_MT_LAND.y) %>%
  select(YEAR, TOTAL_KG_LAND, TOTAL_MT_LAND)

######## commercial discards #########

# extract discards data <- group by season (WP says that comm landed lengths are used for comm discards, but there are no market categories in discard data and it is unclear if the "GROUP" region definitions in discard data frame are consistent with length data)
# just stratifying by season for now since we need it to be like this to use seasonal L-W parameters 

comdisc_year <-  comdisc %>%
  mutate(HALF = ifelse(QTR %in% c(1:2), 1,2)) %>%
  group_by(YEAR, HALF) %>%
  summarise(TOTAL_LBS_DISC = sum(D2..lbs., na.rm = TRUE)*0.32, #calculate dead discard
            TOTAL_KG_DISC = TOTAL_LBS_DISC*0.453592,
            TOTAL_MT_DISC = TOTAL_LBS_DISC/2204.62) %>%
  ungroup()

# group commercial lengths by season 
comlen_season <- comlen %>%
  mutate(HALF = ifelse(QTR %in% c(1:2), 1,2)) %>%
  group_by(YEAR, LENGTH, HALF) %>% 
  summarise(LENGTH_FREQ = sum(COUNT), .groups = "drop") %>%
  complete(
    YEAR,
    HALF,
    LENGTH = minlengthbin_comm:maxlengthbin_comm,
    fill = list(LENGTH_FREQ = 0)
  ) %>%
  ungroup() %>%
  group_by(YEAR) %>%
  fill(HALF, .direction = "downup") %>%
  ungroup()

# before we go further we need to make sure there aren't year/halves with discards but without any length data, because then we'd need to borrow some cumulative vector
lowvalues <- comlen_season %>%
  group_by(YEAR, HALF) %>%
  summarise(total_lenfreq = sum(LENGTH_FREQ, na.rm = TRUE), .groups = "drop") %>%
  filter(total_lenfreq == 0)
lowvalues #none; we have commercial length data for every year but not discards observations for every year 

# expand commercial length frequencies by season
comdisc_catchatlength_strat <- comlen_season %>%
  left_join(comdisc_year, by = c("YEAR", "HALF")) %>%
  group_by(YEAR, HALF) %>%
  ungroup() %>%
  left_join(LW_bound, by = "HALF") %>% #join data frame
  mutate(w_mean = a * (LENGTH^b)) %>% #convert each length bin to mean weight 
  group_by(YEAR, HALF) %>%
  mutate(p = LENGTH_FREQ/sum(LENGTH_FREQ)) %>% #calculate proportion-at-length
  ungroup() %>%
  mutate(commbiomassatlength_kg = p * TOTAL_KG_DISC) %>% #calculate proportion of biomass in each length bin 
  mutate(catchatlength_commdisc = commbiomassatlength_kg / w_mean, #convert catch-at-length in biomass to catch-at-length in numbers
         catchatlength_commdisc_1000s =  catchatlength_commdisc/1000) %>%
  replace(is.na(.), 0) 

#modify dataframe to merge more easily with commercial landings at length
combined_commercial_discatlength <- comdisc_catchatlength_strat %>%
  group_by(YEAR, LENGTH) %>%
  summarise(catchatlength_commdisc_combined_total = sum(catchatlength_commdisc, na.rm = TRUE),
            catchatlength_commland_combined_total_000s = sum(catchatlength_commdisc_1000s, na.rm = TRUE)) %>%
  ungroup()

# convert back to aggregate biomass to check calculations
commdisc_year_aggregate_strat <- comdisc_catchatlength_strat %>%
  mutate(comdisc_biomass_kg = catchatlength_commdisc * w_mean) %>% # convert catch in numbers to catch in weight (kg)
  group_by(YEAR) %>%
  summarise(TOTAL_KGS_DISC = sum(comdisc_biomass_kg, na.rm = TRUE),
            TOTAL_MT_DISC = sum(comdisc_biomass_kg, na.rm = TRUE)/1000) %>% #divide by 1000 to get to mt
  ungroup()

######## commercial catch ########

#aggregate commercial biomass <- can just be pulled from initial dataframe like shown above in non-stratified version; doing this to check calculations

commcatch_year_aggregate_strat <- commland_year_aggregate_strat %>%
  left_join(commdisc_year_aggregate_strat, by = "YEAR") %>%
  mutate(TOTAL_KG_CATCH = TOTAL_KG_LAND+TOTAL_KGS_DISC, 
         TOTAL_MT_CATCH = TOTAL_MT_LAND + TOTAL_MT_DISC)

#aggregate commercial catch-at-length

# landings + discards 
comcatchatlength_strat <- combined_commercial_catchatlength %>%
  left_join(combined_commercial_discatlength, by = c("YEAR", "LENGTH")) %>%
  mutate(TOTAL_NUM_CATCHATLENGTH = catchatlength_commland_combined_total+catchatlength_commdisc_combined_total) %>%
  select(YEAR, LENGTH, TOTAL_NUM_CATCHATLENGTH)
