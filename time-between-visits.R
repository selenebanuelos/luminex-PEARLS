### Author: Selene Banuelos
### Date: 5/15/2026
### Description: calculate mean, min, and max of time between PEALRS visits

# setup
library(dplyr)
library(tidyr)

# import data
################################################################################
# data from visits 1-4
#t1_t4 <- read.csv('data-raw/pearls_dataset_2022-07-08.csv')

# age at visits 2-5
age <- read.csv('data-raw/pearls_data_LauraDiaz_2025_11_20.csv')

# data wrangling
################################################################################
# difference in age between all visits
time <- age %>% 
    select(pearls_id, collectionage_t2, collectionage_t4, collectionage_t5) %>%
    mutate(t2_t4_time = collectionage_t4 - collectionage_t2,
           t4_t5_time = collectionage_t5 -collectionage_t4)

# summarize range of times between visits
################################################################################
# time between t4 and t4
mean(time$t2_t4_time, na.rm = TRUE) # 1.01
min(time$t2_t4_time, na.rm = TRUE) # 0.86
max(time$t2_t4_time, na.rm = TRUE) # 1.31

# time between t4 and t5
mean(time$t4_t5_time, na.rm = TRUE) # 4.23
min(time$t4_t5_time, na.rm = TRUE) # 3.05
max(time$t4_t5_time, na.rm = TRUE) # 6.34