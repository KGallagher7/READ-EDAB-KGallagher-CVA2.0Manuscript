###make exposure factor table 

#set directory
here::i_am('READ-EDAB-KGallagher-CVA2.0Manuscript/data/build_exposure_table.R')

cva_summary <- read.csv(here::here('READ-EDAB-KGallagher-CVA2.0Manuscript/data', 'cva_2_0_results_summary.csv'))
cva_summary <- cva_summary[cva_summary$CommonName != 'Softshell clam',]
cva_summary$Name <- gsub(' ', '', cva_summary$CommonName)

### set up variable dataframe to make pretty names - not exact MOM6 names to make sure they fit
varDF <- data.frame(
  Long.Name = c(
    'Bottom Temperature',
    'Bottom Oxygen',
    'Bottom Salinity',
    'Bottom Aragonite Solubility',
    'Sea Surface Temperature',
    'Sea Surface Salinity',
    'Surface pH',
    'Mixed layer depth',
    'Diazotroph\nintegrated prim. prod.',
    'Small phyto.\nintegrated prim. prod.',
    'Medium phyto.\nintegrated prim. prod.',
    'Large phyto.\nintegrated prim. prod.',
    'Small zooplankton\nintegrated biomass',
    'Medium zooplankton\nintegrated biomass',
    'Large zooplankton\nintegrated biomass',
    'Net primary production',
    'Downward Flux of\nParticulate Organic Carbon'
  ),
  Short.Name = c(
    'bottomT',
    'bottomO2',
    'bottomS',
    'bottomArg',
    'surfaceT',
    'surfaceS',
    'surfacepH',
    'MLD',
    'diazPP',
    'smallPP',
    'mediumPP',
    'largePP',
    'smallZoo',
    'mediumZoo',
    'largeZoo',
    'intNPP',
    'POC'
  )
)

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
