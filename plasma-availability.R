### Author: Selene Banuelos
### Date: 3/14/2025
### Description: Identify participants that had blood plasma drawn at each timepoint

# setup
library(tidyverse)

# import data 
################################################################################
# plasma data
plasma <- read.csv('data-raw/PEARLSBio-Plasma_DATA_2023-06-28_1451.csv')

# demographics data to cross-reference all participant IDs for each timepoint
demo <- read.csv('data-raw/pearls_dataset_2022-07-08.csv')

# data wrangling
################################################################################
# clean up plasma data
plasma <- plasma %>%
    select(c('subjectid', 'visitnum', 'plasma')) %>%
    # change ID var name to make consistent for joining
    rename(id = subjectid) 

# get IDs of all participants from each timepoint
ids <- demo %>%
    # plasma not collected at visitnum = 1
    filter(visitnum != 1) %>%
    select(c('pearls_id', 
             'visitnum',
             # was child at least 1 year old at time of exam? (criteria to draw blood)
             'child_age_atleastone_exam_calc' # 1=no (<1), 2=yes (>=1)
             )) %>%
    # make ID var name consistent for join
    rename(id = pearls_id)

# combine IDs and plasma availability
merged <- full_join(plasma, ids, by = c('id', 'visitnum')) %>%
    # replace any NA for plasma with 0 (no plasma available)
    mutate(plasma = replace_na(plasma, 0))

# summarise plasma availability
################################################################################
# obtain counts of t2 participants with plasma collected  
plasma_counts <- merged %>%
    filter(!is.na(visitnum)) %>%
    group_by(visitnum) %>%
    mutate(plasma_available = sum(plasma == 1))

# # identify participant IDs that were missing from one dataset but found in other
# # to investigate the source of missingness
# mismatched_ids <- symdiff(t2_participants$id, plasma$id)
# 
# # check how many participants with missing plasma were <1 years old
# # child_age_atleastone_exam = 1 if child was <1 years at exam, 2 else
# why_no_plasma <- filter(merged, plasma == 0)

## RESULTS:
# 555 participants met eligibility criteria to join cohort
# 422 participants returned for timepoint 2
# 384 participants had plasma collected at t2 and 38 didn't
# of the 38 missing plasma:
# 32 participants <1 year old
# 6 participants >= 1 year old but didn't provide plasma

# output
################################################################################
write.csv(plasma_counts, 
          'data-processed/plasma-availability.csv', 
          row.names = FALSE)