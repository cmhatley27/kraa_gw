# data --------------------------------------------------------------------
library(tidyverse)
source('scripts/functions/utilities.R')
source('scripts/functions/theme.R')

climate_radius <- 2 #climate values are not sensitive to the radius since they are already area normalized [mm]

projs <- list.files('data/climate/maca/')
projs <- projs[!str_detect(projs, 'elev')]

proj_month <- tibble()
for(i in 1:length(projs)){
  proj <- projs[i]
  precip_i <- read_csv(paste0('data/climate/maca/',proj,'/precip.csv')) %>%
    mutate(gcm = proj) %>%
    filter(radius == climate_radius) %>%
    select(gcm, date, well, precip) %>%
    group_by(gcm, year = year(date), month = month(date), well) %>%
    summarise(precip_ex = sum(precip > 25, na.rm = T),
              precip_gs = sum(precip[month %in% 5:9], na.rm = T),
              precip_days = sum(precip > 0, na.rm = T),
              precip = sum(precip, na.rm = T))
  eto_i <- read_csv(paste0('data/climate/maca/',proj,'/eto.csv')) %>%
    mutate(gcm = proj) %>%
    filter(radius == climate_radius) %>%
    select(gcm, date, well, eto) %>%
    group_by(gcm, year = year(date), month = month(date), well) %>%
    summarise(eto = sum(eto, na.rm = T))
  eta_i <- read_csv(paste0('data/climate/maca/',proj,'/eta_kc.csv')) %>%
    mutate(gcm = proj) %>%
    filter(radius == climate_radius) %>%
    select(gcm, date, well, eta) %>%
    group_by(gcm, year = year(date), month = month(date), well) %>%
    summarise(eta = sum(eta, na.rm = T))
  climate_i <- left_join(precip_i, eto_i) %>% left_join(., eta_i)
  
  proj_month <- rbind(proj_month, climate_i)
  rm('precip_i', 'eto_i', 'eta_i', 'climate_i')
}
proj_annual <- proj_month %>%
  group_by(gcm, year, well) %>%
  summarise(across(c(precip, precip_ex, precip_gs, precip_days, eto, eta), sum)) %>%
  pivot_longer(c(precip, precip_ex, precip_gs, precip_days, eto, eta), names_to = 'var', values_to = 'val') %>%
  filter(year >= 2025)

hist_precip <- read_csv('data/climate/gridmet/precip.csv') %>%
  filter(radius == climate_radius) %>%
  group_by(year = year(date), month = month(date), well) %>%
  summarise(precip_ex = sum(precip > 25, na.rm = T),
            precip_gs = sum(precip[month %in% 5:9], na.rm = T),
            precip_days = sum(precip > 0),
            precip = sum(precip))
hist_eto <- read_csv('data/climate/gridmet/eto.csv') %>%
  filter(radius == climate_radius) %>%
  group_by(year = year(date), month = month(date), well) %>%
  summarise(eto = sum(eto))
hist_eta <- read_csv('data/climate/gridmet/eta_kc.csv') %>%
  filter(radius == climate_radius) %>%
  group_by(year = year(date), month = month(date), well) %>%
  summarise(eta = sum(eta))
hist_month <- left_join(hist_precip, hist_eto) %>% left_join(., hist_eta) %>%
  mutate(gcm = 'hist', .before = year)
hist_annual <- hist_month %>%
  group_by(gcm, year, well) %>%
  summarise(across(c(precip, precip_ex, precip_gs, precip_days, eto, eta), sum)) %>%
  pivot_longer(c(precip, precip_ex, precip_gs, precip_days, eto, eta), names_to = 'var', values_to = 'val') %>%
  filter(year %in% 2000:2024)

# box plot ----------------------------------------------------------------
wells_sel <- c('rl02','wb01','sn01','jf01','dg01')

dat_annual <- rbind(hist_annual, proj_annual) %>%
  filter(var %in% c('eta', 'precip'),
         well %in% wells_sel) %>%
  mutate(period = cut(year, c(0,2025,2050,2075,2100), labels = c('hist', '1','2','3'), right = F)) %>%
  mutate(rcp = word(gcm,2,sep = '_')) %>%
  filter(!(period == 'hist' & gcm != 'hist')) %>%
  mutate(well = factor(well, levels = wells_sel),
         rcp = ifelse(is.na(rcp), 'hist', rcp),
         var = factor(var, levels = c('precip','eta')))

ggplot(subset(dat_annual, well == 'sn01'), aes(x = period, y = val, fill = rcp)) +
  geom_boxplot() +
  facet_wrap(vars(var,well), scales = 'free_y', nrow = 1) +
  ylab(NULL) +
  scale_x_discrete(labels = c('00-24', '25-49', '50-74', '75-99'), name = 'Period') +
  theme(legend.position = 'none',
        strip.text = element_blank(),
        text = element_text(size = 16))
ggsave('figures/model_outputs/projections/drivers_boxes.png', height = 3, width = 7, units = 'in')

ggplot(subset(dat_annual, well %in% wells_sel & var == 'precip'), aes(x = year, y = val, color = gcm)) +
  geom_line() +
  geom_smooth(method = 'lm', se = F) +
  facet_wrap(vars(well))



dat_month <- rbind(hist_month, proj_month) %>%
  pivot_longer(c(precip, eto, eta), names_to = 'var', values_to = 'val') %>%
  mutate(period = cut(year, c(0,2025,2050,2075,2100), labels = c('hist', '1','2','3'), right = F)) %>%
  filter(var %in% c('eta', 'precip'),
         well %in% wells_sel) %>%
  mutate(rcp = word(gcm,2,sep = '_')) %>%
  filter(!(period == 'hist' & gcm != 'hist')) %>%
  mutate(var = factor(var, levels = c('precip', 'eta')),
         well = factor(well, levels = wells_sel))
ggplot(subset(dat_month, var == 'precip'), aes(x = period, y = val, fill = rcp)) +
  geom_boxplot() +
  facet_wrap(vars(well, month), scales = 'free_y', nrow = 5)


dat_growing_season <- dat_month %>%
  filter(month %in% 4:9) %>%
  group_by(well, var, gcm, period, year) %>%
  summarise(val = sum(val)) %>%
  mutate(rcp = word(gcm,2,sep = '_'))
ggplot(subset(dat_growing_season, var == 'eta' & is.na(rcp) | rcp == 'rcp45'), aes(x = period, y = val, fill = well)) +
  geom_boxplot(outliers = T) +
  facet_wrap(vars(well), scales = 'free_y', nrow = 1)


dat_season <- dat_month %>%
  mutate(season = cut(month, c(0,3,6,9,12), labels = c('Winter', 'Spring', 'Summer', 'Fall'))) %>%
  group_by(well, var, gcm, period, year, season) %>%
  summarise(val = sum(val)) %>%
  mutate(rcp = word(gcm,2,sep = '_')) %>%
  mutate(season = factor(season, levels = c('Winter', 'Spring', 'Summer', 'Fall')))
ggplot(subset(dat_season, var == 'precip'), aes(x = period, y = val, fill = rcp)) +
  geom_boxplot(outliers = T) +
  facet_wrap(vars(well, season), scales = 'free_y', nrow = 5)


dat_profile_45 <- filter(dat_month, is.na(rcp) | rcp == 'rcp45') %>%
  group_by(well, month, period, var) %>%
  summarise(val = mean(val))
ggplot(subset(dat_profile_45, var == 'precip'), aes(x = month, y = val, color = period)) +
  geom_line() +
  facet_wrap(vars(well))

dat_profile_85 <- filter(dat_month, is.na(rcp) | rcp == 'rcp85') %>%
  group_by(well, month, period, var) %>%
  summarise(val = mean(val))
ggplot(subset(dat_profile_85, var == 'precip'), aes(x = month, y = val, color = period)) +
  geom_line() +
  facet_wrap(vars(well))


precip_trends <- dat_month %>%
  filter(var == 'precip', gcm != 'hist') %>%
  group_by(well, gcm, month) %>%
  summarise(
    coef = summary(lm(val~year))$coefficients[2,1],
    p = summary(lm(val~year))$coefficients[2,4],
    mk = mmkh(val)['Tau'],
    mk_p = mmkh(val)['new P-value']
  )


ensemble_mean <- dat_month %>%
  filter(gcm != 'hist') %>%
  group_by(well, year, month, var) %>%
  summarise(val = mean(val))
ensemble_trends <- ensemble_mean %>%
  group_by(well, month, var) %>%
  summarise(
    oef = summary(lm(val~year))$coefficients[2,1],
    p = summary(lm(val~year))$coefficients[2,4],
    mk = mmkh(val)['Tau'],
    mk_p = mmkh(val)['new P-value']
  )
