###make exposure factor table 

#set directory
here::i_am('READ-EDAB-KGallagher-CVA2.0Manuscript/data/build_exposure_table.R')

cva_summary <- read.csv(here::here('READ-EDAB-KGallagher-CVA2.0Manuscript/data', 'cva_2_0_results_summary.csv'))
cva_summary <- cva_summary[cva_summary$CommonName != 'Softshell clam',]
cva_summary$Name <- gsub(' ', '', cva_summary$CommonName)

#variables to identify which forecast-hindcast combination to pull; will need to be updated on subsequent runs
forecast_release = 'r20250925'
forecast_init = 'i202501'
hindcast_release = 'r20250715'
hindcast_yr_range = '20142023'

ids <- cva_summary[,c(1,18,2:5)] #subset to just what we need which is the species identifying variables 

#for each species
cva_exposure <- NULL 
for(x in 1:nrow(ids)){
#pull averages that have already been saved
rastMeans <- readRDS(paste0(
  file.path(here::here('Exposure'), cva_summary$Name[x], 'Data'),
  paste0(
    '/total_exposure_map_averages_',
    forecast_release,
    '_',
    forecast_init,
    '_',
    hindcast_release,
    '_',
    hindcast_yr_range,
    '.rds'
  )
))
#remove totals because we only want variables 
varMeans <- rastMeans[,-grep('total', colnames(rastMeans))]

if(!is.null(nrow(varMeans))){
  varMeans <- varMeans[varMeans$stock == 'global',]
  varMeans <- varMeans[,-which(colnames(varMeans) == 'stock')]
  df <- cbind(ids[x,], varMeans)
} else {
  df <- cbind(ids[x,], t(varMeans))
}

cva_exposure <- dplyr::bind_rows(cva_exposure, df)
print(x)

} #end for spp


write.csv(cva_exposure, here::here('READ-EDAB-KGallagher-CVA2.0Manuscript/data', 'global_exposure_factors_2_0.csv'), row.names = F)
