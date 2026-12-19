library(tidyverse)
library(sf)
source('scripts/functions/Theme+Settings.R')

well_info <- read_csv(file.path('data','wells','well_info.csv')) %>%
  st_as_sf(., coords = c('lon','lat'), crs = 'epsg:4269') 

wimas <- read_csv('data/pumping/wimas/wimas_clean.csv') %>%
  st_as_sf(., coords = c('lon','lat'), crs = 'epsg:4269') %>%
  filter(source == 'G')

for(well in well_info$well){
  well_select <- well
  index_well <- filter(well_info, well == well_select)
  gwl <- read_csv(file.path('data','wells','clean','15min', paste0(well_select,'.csv')))
  avg_gw <- gwl %>%
    group_by(year = year(dateTime)) %>%
    summarise(gwl = mean(gwl, na.rm = TRUE))
  
  distance_threshold <- 4
  
  selected_wells <- wimas %>%
    mutate(distance = as.numeric(st_distance(index_well, .))) %>%
    filter(distance <= distance_threshold*1000) #%>%
    # filter(avg_2013_2022 > 0)
  
  use <- selected_wells %>%
    group_by(year, use) %>%
    summarise(amt = sum(amt)) %>%
    st_drop_geometry()
  
  plot <- ggplot(use, aes(x = year, y = amt, fill = use)) +
    geom_col() +
    xlab('') +
    ylab('') +
    ggtitle(paste0('Water use [acre-ft/yr] from wells within ',distance_threshold,' km of well ',well_select))
  plot
  ggsave(file.path('figures','water_use',paste0(well,'_use_bars.png')), plot, height = 4, width = 20/3, units = 'in')
}
