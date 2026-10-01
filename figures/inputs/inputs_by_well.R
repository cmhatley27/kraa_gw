library(tidyverse)
source('scripts/functions/utilities.R')
source('scripts/functions/theme.R')

wells_sel <- c('rl02','wb01','sn01','jf01','dg01')
climate_radius = 2
pumping_radius = 4



# precip ------------------------------------------------------------------
precip <- read_csv('data/climate/gridmet/precip.csv') %>%
  filter(radius == climate_radius) %>%
  filter(well %in% wells_sel) %>%
  mutate(well = factor(well, levels = wells_sel))

# ggplot(precip, aes(x = date, y = precip, color = well)) +
#   geom_line() +
#   facet_wrap(vars(well))

precip_annual <- group_by(precip, well, year = year(date)) %>%
  summarise(precip = sum(precip))

ggplot(precip_annual, aes(x = well, y = precip, fill = well)) +
  geom_boxplot() 

# eta ----------------------------------------------------------------------
eta <- read_csv('data/climate/gridmet/eta_kc.csv') %>%
  filter(radius == climate_radius) %>%
  filter(well %in% wells_sel) %>%
  mutate(well = factor(well, levels = wells_sel))

# ggplot(eta, aes(x = date, y = eta, color = well)) +
#   geom_line() +
#   facet_wrap(vars(well))

eta_annual <- group_by(eta, well, year = year(date)) %>%
  summarise(eta = sum(eta))

ggplot(eta_annual, aes(x = well, y = eta, fill = well)) +
  geom_boxplot() 



# eto ---------------------------------------------------------------------
eto <- read_csv('data/climate/gridmet/eto.csv') %>%
  filter(radius == climate_radius) %>%
  filter(well %in% wells_sel) %>%
  mutate(well = factor(well, levels = wells_sel))

# ggplot(eto, aes(x = date, y = eto, color = well)) +
#   geom_line() +
#   facet_wrap(vars(well))

eto_annual <- group_by(eto, well, year = year(date)) %>%
  summarise(eto = sum(eto))

ggplot(eto_annual, aes(x = well, y = eto, fill = well)) +
  geom_boxplot() 



# pumping -----------------------------------------------------------------
pump <- read_csv('data/pumping/wimas/annual.csv') %>%
  filter(use == 'IRR') %>%
  filter(radius == pumping_radius) %>%
  filter(well %in% wells_sel) %>%
  filter(year >= 1981) %>%
  mutate(well = factor(well, levels = wells_sel))

ggplot(pump, aes(x = well, y = amt, fill = well)) +
  geom_boxplot() 


# eta openet ----------------------------------------------------------------------
eta_o <- read_csv('data/climate/openet/eta.csv') %>%
  filter(radius == climate_radius) %>%
  filter(well %in% wells_sel) %>%
  mutate(well = factor(well, levels = wells_sel))

# ggplot(eta, aes(x = date, y = eta, color = well)) +
#   geom_line() +
#   facet_wrap(vars(well))

eta_o_annual <- group_by(eta_o, well, year = year(date)) %>%
  summarise(eta_o = sum(eta))

ggplot(eta_o_annual, aes(x = well, y = eta_o, fill = well)) +
  geom_boxplot(outliers = F) 

