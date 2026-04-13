
#initial practice code for calculating catch-at-length from bluefish data 

#Questions/things I'm unsure about from this 3-10-11
# 1. discrepancies between MRIP weight and calculated weight from catch-at-length
# 2. methodology for back-calculating catch-at-length in numbers from commercial landings in weight
# 3. for bluefish catch-at-length, are commercial landings and discards in weight combined before or after applying the length frequencies if there are shared length frequencies? 

#It seems like the actual annual length frequencies look correct, but when I add them into catch-at-length they look wrong even with rec harvest that's pretty much already fully expanded in the length frequency data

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

########################################
######## NO STRATIFICATION #############
########################################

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
  summarise(recdisc_dead = sum(recdisc_dead, na.rm = TRUE)) #aggregate dead discards by number 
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

#get min and max length bins 
minlengthbin_comm <- min(comlen$LENGTH) #3 to get to lowest rec discard length bin 
maxlengthbin_comm <- max(comlen$LENGTH) #90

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
comlandatlength <- comlen_binned %>%
  left_join(comland_year, by = "YEAR") %>%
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
  reclen_b2_strat_cumulative_north1 %>% mutate(REGION = "NORTH", HALF = 1),
  reclen_b2_strat_cumulative_north2 %>% mutate(REGION = "NORTH", HALF = 2),
  reclen_b2_strat_cumulative_south1 %>% mutate(REGION = "SOUTH", HALF = 1),
  reclen_b2_strat_cumulative_south2 %>% mutate(REGION = "SOUTH", HALF = 2)
) 

#find years, regions, and seasons with <30 observations
lowvalues <- reclen_b2_strat %>%
  group_by(YEAR, HALF, REGION) %>%
  summarise(total_lenfreq = sum(LENGTH_FREQ, na.rm = TRUE), .groups = "drop") %>%
  filter(total_lenfreq < 30)
lowvalues

#replace <30 observation groups with cumulative vector
reclen_b2_strat_updated <- reclen_b2_strat %>%
  left_join(lowvalues %>%
              select(YEAR, HALF, REGION) %>%
              mutate(replace_flag = TRUE), 
            by = c("YEAR", "HALF", "REGION")) %>%
  left_join(reclen_b2_strat_cumulative_bound %>%
              rename(FREQ_POOL = TOTALLENGTHBIN),
            by = c("REGION", "LENGTH", "HALF")) %>%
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
            TOTAL_MT_DISC = sum(recdisc_biomass_kg, na.rm = TRUE)/1000) #divide by 1000 to get to mt

## total recreational catch 

reccatch_biomass_strat <- recdisc_year_aggregate_b2_strat %>% 
  left_join(recland_year_aggregate_ab1_strat, by = "YEAR") %>%
  mutate(TOTAL_KGS_CATCH = TOTAL_KGS_DISC+TOTAL_KGS_LAND,
         TOTAL_MT_CATCH = TOTAL_MT_DISC+TOTAL_MT_LAND)
#View(reccatch_biomass_strat)

#this actually seems like the closest so far
