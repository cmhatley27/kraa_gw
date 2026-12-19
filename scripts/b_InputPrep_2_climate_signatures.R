library(tidyverse)
source('scripts/functions/climate_sigs.R')

climate_radius = 2
#calculate signatures for historical gridmet
precip_in <- read_csv('data/climate/gridmet/precip.csv') %>%
  filter(radius == climate_radius) %>%
  filter(date <= '2025-12-31') #filter to only complete years
et_in <- read_csv('data/climate/gridmet/eta_kc.csv') %>%
  filter(radius == climate_radius) %>%
  filter(date <= '2025-12-31')

precip_sigs <- precip_in %>%
  group_by(well) %>%
  reframe(calc_p_sigs(precip, date))

et_sigs <- et_in %>%
  group_by(well) %>%
  reframe(calc_et_sigs(eta, date))

climate_sigs <- left_join(precip_sigs, et_sigs, by = join_by(well, year)) %>%
  mutate(gcm = 'hist',
         rcp = 'hist')

#calculate signatures for projections
maca_dirs <- list.dirs('data/climate/maca/', full.names = T, recursive = F)

for(scenario in maca_dirs){
  scenario_name = word(scenario, start = -1, sep = '/')
  gcm = word(scenario_name, 1, sep = '_')
  rcp = word(scenario_name, 2, sep = '_')
  
  precip_in <- read_csv(paste0(scenario, '/precip.csv')) %>%
    filter(radius == climate_radius)
  et_in <- read_csv(paste0(scenario, '/eta_kc.csv')) %>%
    filter(radius == climate_radius)
  
  precip_sigs_s <- precip_in %>%
    group_by(well) %>%
    reframe(calc_p_sigs(precip, date))
  
  et_sigs_s <- et_in %>%
    group_by(well) %>%
    reframe(calc_et_sigs(eta, date))
  
  climate_sigs_s <- left_join(precip_sigs_s, et_sigs_s, by = join_by(well, year)) %>%
    mutate(gcm = gcm,
           rcp = rcp)
  climate_sigs <- rbind(climate_sigs, climate_sigs_s)
}

climate_sigs$ann_bal <- climate_sigs$ann_p - climate_sigs$ann_et
climate_sigs$winter_bal <- climate_sigs$winter_p - climate_sigs$winter_et
climate_sigs$spring_bal <- climate_sigs$spring_p - climate_sigs$spring_et
climate_sigs$summer_bal <- climate_sigs$summer_p - climate_sigs$summer_et
climate_sigs$fall_bal <- climate_sigs$fall_p - climate_sigs$fall_et

climate_sigs <- select(climate_sigs, well, gcm, rcp, year, everything())

write_csv(climate_sigs, 'data/climate/climate_sigs.csv')
