# data --------------------------------------------------------------------
library(tidyverse)

pumping <- read_csv('./data/pumping/wimas/annual_lumped.csv') %>%
  filter(use == 'IRR', year >= 1984)

wells_sel <- c('rl02', 'wb01', 'sn01', 'sn02', 'dg01')
model_name <- 'flex_lump4'

gwl <- read_csv(paste0('data/models/',wells_sel,'/',model_name,'/out/train_series/full_cal.csv')) %>%
  rename(date = 1, obs = 2) %>%
  mutate(obs = obs - step) %>%
  group_by(well, year = year(date)) %>%
  summarise(gwl = mean(obs, na.rm = T))


comp <- left_join(pumping, gwl) %>%
  filter(well %in% wells_sel)

ggplot(comp, aes(x = amt, y = gwl)) +
  geom_point() +
  facet_wrap(vars(well, radius), scales = 'free')

cors <- comp %>%
  group_by(well, radius) %>%
  summarise(cor = cor(gwl, mm, use = 'pairwise.complete'))

ggplot(cors, aes(x = radius, y = abs(cor), color = well)) +
  geom_point() +
  geom_line()


ggplot(comp, aes(x = year, y = amt, color = well)) +
  geom_line() +
  facet_wrap(vars(radius))
