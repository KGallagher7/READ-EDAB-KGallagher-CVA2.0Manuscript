### pull distribution shift data

#set directory
here::i_am('READ-EDAB-KGallagher-CVA2.0Manuscript/data/build_shift_table.R')

cva_summary <- read.csv(here::here('READ-EDAB-KGallagher-CVA2.0Manuscript/data', 'cva_2_0_results_summary.csv'))
cva_summary <- cva_summary[cva_summary$CommonName != 'Softshell clam',]
cva_summary$Name <- gsub(' ', '', cva_summary$CommonName)

ids <- cva_summary[,c(1,18,2:5)] #subset to just what we need which is the species identifying variables 

#for each species
cva_shift <- NULL 
for(x in 1:nrow(ids)){
  #pull averages that have already been saved
  shifts <- readRDS(paste0(
    file.path(here::here('AdditionalMetrics/DistributionChange'), ids$Name[x], 'distribution_shift_metrics.rds')
  ))
  
  #calculate percent change - commented out because these are all very small 
  shifts$core_percent_change <- shifts$area_core_change/shifts$kde_core_area[1]
  shifts$range_percent_change <- shifts$area_all_change/shifts$kde_all_area[1]
  shifts$species <- ids$Name[x]
  
  df <- shifts[,c('species', 'timestep', 'centroid_y', 'leading_edge_y', 'trailing_edge_y', 'area_core_change', 'core_percent_change', 'range_percent_change')]
  
  cva_shift <- dplyr::bind_rows(cva_shift, df)
  print(x)
  
} #end for spp

#shift to wide 
library(dplyr)
library(tidyr)

# 1. Clean the timestep names (replace dashes with underscores so column names are valid in R)
cva_shift_clean <- cva_shift %>%
  mutate(timestep = gsub("-", "_", timestep))

# 2. Pivot the dataset from long to wide
shift_data_wide <- cva_shift_clean %>%
  pivot_wider(
    id_cols = species,
    names_from = timestep,
    values_from = c(centroid_y, leading_edge_y, trailing_edge_y, 
                    area_core_change, core_percent_change, range_percent_change)
  )

shift_data_final <- shift_data_wide %>%
  rename(
    CommonName = species,
    Lat_1993 = centroid_y_1993_1997,
    Lat_2023 = centroid_y_2019_2023,
    Lat_2035 = centroid_y_2031_2035,
    # The 2019_2023 change represents the first interval (1993 -> 2023)
    AreaChange_93_23 = area_core_change_2019_2023, 
    # The 2031_2035 change represents the second interval (2023 -> 2035)
    AreaChange_23_35 = area_core_change_2031_2035  
  )


write.csv(shift_data_final, here::here('READ-EDAB-KGallagher-CVA2.0Manuscript/data', 'distribution_shifts_2_0.csv'), row.names = F)
