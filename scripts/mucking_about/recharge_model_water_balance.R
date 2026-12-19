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

srmax <- read_csv(paste0(output_dir,'params/full_cal.csv')) %>%
  rename(param = 1) %>%
  filter(param == 'recharge_srmax') %>%
  select(well, model_name, srmax = optimal)

rmodel_output <- read_csv(train_files[str_detect(train_files, 'full_cal')]) %>%
  rename(date = 1) %>%
  mutate(rmodel_r = -1*rmodel_r, rmodel_e = -1*rmodel_e,
         rmodel_irr = replace(rmodel_irr, is.na(rmodel_irr), 0)) %>%
  left_join(et) %>%
  rename(obs_e = et) %>%
  left_join(pump) %>%
  mutate(e_error = obs_e-rmodel_e) %>%
  left_join(srmax) %>%
  mutate(s_pct = rmodel_s/srmax)


# plot time series --------------------------------------------------------

well_sel <- 'dg01'
model_sel <- 'flex_lump4'
years_sel <- 2018

plot_dat <- filter(rmodel_output, 
                  well == well_sel, model_name == model_sel, year(date) %in% years_sel) %>%
  pivot_longer(c(Simulation, rmodel_r, rmodel_e, rmodel_s, s_pct, obs_e, e_error), names_to = 'var', values_to = 'val') %>%
  mutate(var = factor(var, levels = c('Simulation', 'rmodel_s', 's_pct', 'rmodel_e', 'rmodel_r', 'obs_e', 'e_error')))

ggplot(filter(plot_dat, var %in% c('rmodel_s', 'rmodel_e', 'rmodel_r', 'e_error')), aes(x = date, y = val, color = var)) +
  geom_line() +
  ylab(NULL) +
  xlab(NULL) +
  scale_color_manual(guide = NULL, values = c('black', 'red', 'blue', 'red')) +
  facet_wrap(vars(var), ncol = 1, scales = 'free_y')
ggsave('figures/model_outputs/recharge_details/et_ts.png',
       width = 10, height = 5, units = 'in')
  

# summarise annual water balances -----------------------------------------
pumping_mm <- read_csv('data/pumping/wimas/annual_lumped.csv') %>%
  filter(radius == 4, use == 'IRR', year >= 1984) %>%
  select(well, year, pump_mm = mm, pump_mm_pdiv = mm_pdiv)

pumping_total <- read_csv('data/pumping/wimas/annual_lumped.csv') %>%
  filter(radius == 4, year >= 1984) %>%
  group_by(well, year) %>%
  summarise(amt_total = sum(amt))

amounts <- rmodel_output %>%
  group_by(well, model_name, year = year(date)) %>%
  summarise(across(c(rmodel_r, rmodel_e, rmodel_p, rmodel_irr, obs_e, pump), sum)) %>%
  mutate(et_diff = obs_e-rmodel_e,
         rch_water_bal = rmodel_p - obs_e,
         water_bal = rmodel_p + rmodel_irr - obs_e - rmodel_r,
         water_bal_pct = abs(water_bal/rmodel_p),
         pump_conv_factor = et_diff/pump,
         obs_water_bal = rmodel_p - obs_e) %>%
  left_join(pumping_mm) %>%
  left_join(pumping_total) %>%
  mutate(pump_conv_factor_mm = et_diff/pump_mm,
         pump_conv_factor_mm_pdiv = et_diff/pump_mm_pdiv,)

year_amounts <- group_by(amounts, well, model_name) %>%
  summarise(across(everything(), mean)) %>%
  select(well, model_name, precip = rmodel_p, et = obs_e, recharge = rmodel_r, rmodel_irr, rch_water_bal, water_bal, water_bal_pct, modeled_et = rmodel_e, et_diff, pump, pump_mm)

#compare et error to pumping rates
ggplot(filter(amounts, model_name == 'flex_lump4'), aes(x = pump_mm, y = et_diff)) +
  geom_abline(slope = 1) +
  geom_point() +
  xlab('Annual Pumping over irrigated areas [mm]') +
  ylab('Annual ET Error [mm]') +
  facet_wrap(vars(well), scales = 'free')
summary(lm(et_diff~pump_mm, data = filter(amounts, model_name == 'flex_lump4', well == 'dg01')))


ggplot(filter(amounts, model_name == 'flex_irr_lump4_exp'), aes(x = pump_mm, y = rmodel_irr)) +
  geom_abline(slope = 1) +
  geom_point() +
  xlab('Annual Pumping over irrigated areas [mm]') +
  ylab('Annual modeled irrigation application [mm]') +
  facet_wrap(vars(well), scales = 'free')

filter(amounts, model_name == 'flex_irr_lump4_exp') %>%
  group_by(well) %>%
  summarise(slope = summary(lm(rmodel_irr~pump_mm))[['coefficients']][2,1])

# cumsum graphs -----------------------------------------------------------
rmodel_cumsum <- rmodel_output %>%
  mutate(year = year(date)) %>%
  group_by(well, model_name, year) %>%
  mutate(across(c(obs_e, rmodel_e, rmodel_r), ~cumsum(.x)))
ggplot(filter(rmodel_cumsum, year %in% 2016:2025), aes(x = date, y = rmodel_e, color = model_name)) +
  geom_line() +
  geom_line(data = filter(rmodel_cumsum, year %in% 2016:2025, model_name == 'flex_lump4'), aes(y = obs_e), color = 'black') +
  facet_wrap(vars(well), ncol = 1)


# monthly error -----------------------------------------------------------
monthly_error <- rmodel_output %>%
  mutate(year = year(date), month = month(date)) %>%
  group_by(well, model_name, year, month) %>%
  summarise(across(c(obs_e, e_error), sum)) %>%
  group_by(well, model_name, month) %>%
  summarise(across(c(obs_e, e_error), mean))

ggplot(monthly_error, aes(x = factor(month), y = e_error)) +
  geom_col() +
  xlab('Month') +
  ylab('Avg ET Error') +
  facet_wrap(vars(model_name, well), nrow = 1)
ggsave('figures/model_outputs/recharge_details/et_error_monthly.png',
       width = 9, height = 2, units = 'in')

ggplot(filter(amounts, model_name == 'flex_lump4'), aes(x = well, y = abs(water_bal_pct))) +
  geom_boxplot()

ggplot(filter(amounts, model_name == 'flex_lump4'), aes(x = well, y = et_diff)) +
  geom_boxplot()

ggplot(filter(amounts, model_name == 'flex_lump4'), aes(x = well, y = pump)) +
  geom_boxplot()



# monthly stats -----------------------------------------------------------

monthly_stuff <- rmodel_output %>%
  mutate(year = year(date), month = month(date)) %>%
  group_by(well, model_name, year, month) %>%
  summarise(across(c(rmodel_p, obs_e, rmodel_irr, rmodel_r), sum)) %>%
  group_by(well, model_name, month) %>%
  summarise(across(c(rmodel_p, obs_e, rmodel_irr, rmodel_r), mean)) %>%
  mutate(water_bal = rmodel_p - obs_e,
         water_bal_rch = ifelse(water_bal < 0, 0, water_bal))

monthly_bal <- monthly_stuff %>%
  group_by(well, model_name) %>%
  summarise(across(c(rmodel_p, obs_e, rmodel_irr, rmodel_r, water_bal, water_bal_rch), sum))
