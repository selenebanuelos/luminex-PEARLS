### Author: Selene Banuelos
### Date: 5/15/2026
### Description: Make dot plot to show which biomarkers were measured at each 
### time point with Luminex assay

# setup
library(dplyr)
library(tidyr)
library(ggplot2)
library(stringr)
library(paletteer)
options(scipen = 999)

# import data
################################################################################
# all Luminex data available for t2 and t4
luminex <- read.csv('data-processed/pearls_luminex_data.csv')

# data wrangling
###############################################################################
# vector of biomarkers
biomarkers <- c(
    # 3-plex assay
    'BDNF',
    'MPO',
    'CRP',
    # 4-plex assay
    'CHI3L1',
    'IGFBP.3',
    'IGFBP.1',
    'Leptin',
    # 6-plex assay and HS cytokine assay
    'TNF.a',
    'VEGF',
    'IL.1B',
    'IL.8',
    # 6-plex assay only
    'IL.6',
    'IL.10')

# check which biomarkers have data available at each time point
luminex_avail <- luminex %>%
    select(pearls_id, visitnum, contains('conc')) %>%
    # remove _conc suffix from column names
    rename_with(~str_remove(., '_conc')) %>% 
    pivot_wider(
        names_from = visitnum,
        values_from = biomarkers
    ) %>%
    # get counts of non-NA values per column
    summarize_all(~ sum(!is.na(.))) %>%
    pivot_longer(
        cols = -pearls_id,
        names_sep = '_',
        names_to = c('biomarker', 'visitnum'),
        values_to = 'count'
    ) %>%
    # if no participants have biomarker data for timepoint, mark "unavailable"
    mutate(availability = case_when(count == 0 ~ 'Unavailable',
                                    count != 0 ~ 'Available')
           )

# calculate average concentration of each analyte at each timepoint
luminex_conc <- luminex %>%
    select(pearls_id, visitnum, contains('conc')) %>%
    # remove _conc suffix from column names
    rename_with(~str_remove(., '_conc')) %>% 
    pivot_wider(
        names_from = visitnum,
        values_from = biomarkers
    ) %>%
    select(-pearls_id) %>%
    # get counts of non-NA values per column
    summarize_all(~ mean(., na.rm = TRUE)) %>%
    pivot_longer(
        cols = everything(),
        names_sep = '_',
        names_to = c('biomarker', 'visitnum'),
        values_to = 'avg_conc'
    ) %>%
    # log-transformed concentrations for better visualization
    mutate(log_conc = log(avg_conc)) %>%
    # factor to control display order of biomarkers in plot
    mutate(biomarker = factor(biomarker, levels = biomarkers))

# data visualization
################################################################################
avail_plot <- luminex_avail %>%
    ggplot(aes(x = visitnum,
               y = biomarker,
               fill = availability)
           ) +
    geom_point(shape = 21, # circle
               size = 10, # size of circles
               color = '#BCE9C5FF', # outline of circles
               stroke = 1.5 # width of outline
    ) +
    scale_fill_manual(values = c('Unavailable' = 'white',
                                 'Available' = '#18BDB0FF')
    ) +
    theme_minimal() +
    labs(
        title = 'Luminex data available at each timepoint',
        x = 'Timepoint',
        y = 'Biomarker',
        fill = 'Availability' 
    ) +
    theme(
        panel.grid = element_blank(),
        plot.title = element_text(size = 15, hjust = 1),
        legend.position = 'bottom'
        )

conc_plot <- luminex_conc %>%
    ggplot(aes(x = visitnum,
               y = biomarker,
               fill = log_conc)
    ) +
    geom_point(shape = 21, # circle
               size = 10, # size of circles
               color = '#BCE9C5FF', # outline of circles
               stroke = 1.5 # width of outline
    ) + 
    scale_fill_paletteer_c("grDevices::YlGnBu", na.value = '#F08080') +
    theme_minimal() +
    labs(
        title = 'Luminex data available at each timepoint',
        x = 'Timepoint',
        y = 'Biomarker',
        fill = 'Concentration, log(pg/mL)' 
    ) +
    theme(
        panel.grid = element_blank(),
        plot.title = element_text(size = 15, hjust = 1),
        legend.position = 'bottom'
    )

# output
################################################################################
ggsave('figures/dotplot-luminex-availability.png', 
       avail_plot,
       width = 4,
       height = 7,
       units = 'in')

ggsave('figures/dotplot-luminex-conc.png', 
       conc_plot,
       width = 4,
       height = 7,
       units = 'in')