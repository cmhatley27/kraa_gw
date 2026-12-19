# select well and load data -----------------------------------------------
library(tidyverse)
source('scripts/functions/utilities.R')
source('scripts/functions/theme.R')

wells_sel <- c('rl02', 'wb01', 'sn01', 'dg01')

model_name <- rep(c('flex_irr_lump4_bau', 'flex_irr_lump4_exp'), each = length(wells_sel))

#data paths
model_dir <- paste0('data/models/',wells_sel,'/',model_name,'/')
input_dir <- paste0(model_dir,'in/')
output_dir <- paste0(model_dir,'out/')

train_files <- list.files(paste0(output_dir,'train_series/'), full.names = T)
et <- read_csv(paste0(input_dir,'et.csv')) 
pump <- read_csv(paste0(input_dir,'pump.csv'))
precip <- read_csv('data/climate/gridmet/precip.csv')



# historical period -------------------------------------------------------
dat_hist <- read_csv(train_files[str_detect(train_files, 'full_cal')]) %>%
  rename(date = 1) %>%
  left_join(pump)
dat_hist_annual <- dat_hist %>%
  group_by(well, model_name, year = year(date)) %>%
  summarise(across(c(rmodel_p, rmodel_e, rmodel_irr, rmodel_r, pump), sum)) %>%
  mutate(scenario = 'hist') %>%
  rename(mm = pump)

ggplot(filter(dat_hist_annual)) +
  geom_point(aes(x = mm, y = rmodel_irr)) +
  facet_wrap(vars(well), scales = 'free')
dat_hist_annual %>%
  group_by(well) %>%
  reframe(summary(lm(rmodel_irr~pump))$coefficients[2,1])

# projection period -------------------------------------------------------
proj_pump_files <- list.files('data/pumping/projections/', full.names = T, recursive = T)
proj_pump <- read_csv(proj_pump_files[str_detect(proj_pump_files, 'annual_bau') | str_detect(proj_pump_files, 'annual_exp')]) %>%
  filter(radius == 4) %>%
  rename(scenario = climate_scenario) %>%
  mutate(model_name = paste0('flex_irr_lump4_', irrigation_scenario)) %>%
  select(well, year, mm, scenario, model_name)

proj_out_files <- list.files(paste0(output_dir,'projections/'), full.names = T)
dat_proj <- read_csv(proj_out_files)
dat_proj_annual <- dat %>%
  group_by(well, model_name, scenario, year = year(date)) %>%
  summarise(across(c(rmodel_p, rmodel_e, rmodel_irr, rmodel_r), sum)) %>%
  left_join(proj_pump) %>%
  filter(year >= 2026) %>%
  rbind(dat_hist_annual)


ggplot(filter(dat_proj_annual)) +
  geom_point(aes(x = mm, y = rmodel_irr, color = year <= 2025)) +
  facet_wrap(vars(well, model_name), scales = 'free')

dat_proj_annual %>%
  filter(year >= 2025) %>%
  group_by(well, model_name) %>%
  reframe(summary(lm(rmodel_irr ~ mm))$coefficients[2,1])
