library(tidyverse)
source('scripts/functions/utilities.R')
source('scripts/functions/theme.R')

well_sel <- c('rl02', 'wb01', 'sn01', 'sn02', 'dg01')
model_name <- c('flex_irr_lump4')


model_dir <- paste0('data/models/',well_sel,'/',model_name)

obs_files <- list.files(paste0(model_dir,'/out/train_series'), full.names = T)
obs <- read_csv(obs_files[str_detect(obs_files, 'full_cal.csv')])  %>%
  rename(date = 1, gwl = 3) %>%
  mutate(#gwl = gwl-step,
         scenario = 'obs') %>%
  select(date, gwl, well, model_name, scenario) %>%
  filter(year(date) %in% 2006:2025)

proj_files <- list.files(paste0(model_dir,'/out/hist_projections'), full.names = T)
hist_proj <- read_csv(proj_files) %>%
  rename(gwl = Simulation)

dat <- rbind(obs, hist_proj) %>%
  mutate(gcm = word(scenario, 1,, sep = '_'))
dat$scenario <- factor(dat$scenario, levels = unique(dat$scenario))
dat$gcm <- factor(dat$gcm, levels = unique(dat$gcm))

ggplot(dat, aes(x = scenario, y = gwl, fill = gcm)) +
  geom_boxplot() +
  facet_wrap(vars(well), scales = 'free', ncol = 1)

