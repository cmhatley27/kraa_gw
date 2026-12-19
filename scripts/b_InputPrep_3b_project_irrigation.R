# base on climate and acreage ---------------------------------------------
source('scripts/functions/utilities.R')
library(trend)
library(tidyverse)

pumping <- read_csv('data/pumping/wimas/annual_lumped.csv') %>%
  filter(use == 'IRR', year >= 1981)
ag_area <- read_csv('data/wells/ag_area.csv') %>%
  #set upper limit of irrigated land to the most recent value, change later
  filter(year == 2024) %>%
  select(!year)

#Select the climate radius for establishing irrigation-climate relationships.
#Annual water balances are not sensitive to this radius so the choice doesn't
#really matter.
climate_radius <- 2

precip <- read_csv('data/climate/gridmet/precip.csv')
eta <- read_csv('data/climate/gridmet/eta_kc.csv')

dat <- left_join(precip, eta) %>%
  filter(radius == climate_radius) %>%
  filter(year(date) >= 1981, year(date) < 2026) %>%
  mutate(bal = precip-eta) %>%
  group_by(well, year = year(date)) %>%
  summarise(across(c(precip, eta, bal), sum)) %>%
  left_join(pumping)

#plot historical relationship
ggplot(filter(dat, radius == 4, well %in% c('dg01', 'rl02', 'sn01', 'wb01')),
       aes(x = mm, y = predict(lm(mm~bal+acres_irr)), color = well)) +
  geom_abline(slope = 1, lty = 'dashed') +
  geom_point() +
  xlab('Observed') +
  ylab('Predicted') +
  scale_color_discrete() +
  ggtitle('Annual irrigation [af]') +
  # facet_wrap(vars(well)) +
  theme(text = element_text(size = 14))
ggsave('figures/projections/dg01_multilinear.png',
       height = 2.5, width = 3, units = 'in', dpi = 1200)
summary(lm(mm~bal+acres_irr, data = filter(dat, well %in% c('dg01', 'rl02', 'sn01', 'wb01'), radius == 4)))

#irrigated acreages vs water balance
# ggplot(filter(dat, well %in% c('dg01', 'rl02', 'sn01', 'wb01'), radius == 4),
#        aes(x = bal, y = acres_irr, color = well)) +
#   geom_point() +
#   facet_wrap(vars(well), scales = 'free') #+
#   geom_smooth(method = 'lm')
# summary(lm(mm~bal*acres_irr, data = filter(dat, well == 'sn01', radius == 4)))

#get last observed acreage for intercept purposes
acres_2025 <- filter(dat, year == 2025) %>%
  select(well, radius, acres_2025 = acres_irr)

ggplot(filter(acres_2025, well %in% c('dg01', 'rl02', 'sn01', 'wb01'), radius == 4)) +
  geom_col(aes(x = well, y = acres_2025, fill = well))

#project acreage using sens slope
sen_slopes <- dat %>%
  group_by(well, radius) %>%
  filter(year >= 1985) %>%
  summarise(sen = sens.slope(acres_irr)[['estimates']])
sen_preds <- expand.grid(year = 2026:2099, well = unique(dat$well), radius = unique(dat$radius)) %>%
  left_join(select(sen_slopes, well, radius, sen)) %>%
  left_join(acres_2025) %>%
  mutate(acres_irr = (year-2025)*sen+acres_2025) %>% #calculate acreage using the sens slope
  left_join(ag_area) %>%
  mutate(acres_irr = ifelse(acres_irr > ag_area, ag_area, acres_irr)) %>% #cap acreage at total ag area
  select(well, radius, year, acres_irr) %>%
  rbind(select(dat, well, radius, year, acres_irr))

#project acreage using a linear regression
lm_preds <- dat %>%
  filter(year >= 1985) %>%
  group_by(well, radius) %>%
  reframe(acres_irr = predict(lm(acres_irr~year), newdata = data.frame(year = 2026:2099))) %>%
  group_by(well, radius) %>%
  mutate(year = 2026:2099) %>%
  left_join(ag_area) %>%
  mutate(acres_irr = ifelse(acres_irr > ag_area, ag_area, acres_irr)) %>% #cap acreage at total ag area
  select(well, radius, year, acres_irr) %>%
  rbind(select(dat, well, radius, year, acres_irr))

#plot to see how irrigated acres are projected to change
wells_sel <- 'sn01'
ggplot(filter(dat, well %in% wells_sel, radius == 4),
       aes(x = year, y = acres_irr)) +
  geom_line(data = filter(sen_preds, well %in% wells_sel, radius == 4),
            aes(x = year, y = acres_irr), lty = 'dashed', color = "firebrick", size = 0.7) +
  geom_line(size = 0.7) +
  geom_hline(data = filter(ag_area, well %in% wells_sel, radius == 4),
             aes(yintercept = ag_area), lty = 'dashed') +
  geom_segment(data = filter(acres_2025, well %in% wells_sel, radius == 4),
            aes(y = acres_2025), x = 2026, xend = 2099, lty = 'dashed', color = "steelblue", size = 0.7) +
  # facet_wrap(vars(well), scales = 'fixed') +
  xlab(NULL) +
  # ggtitle('Acres Irrigated') +
  ylab(NULL) +
  theme(text = element_text(size = 14),
        plot.margin = unit(c(3,3,3,3), 'mm'))
ggsave(paste0('figures/projections/',wells_sel,'_acreage_projs.png'),
       height = 2.5, width = 3.2, units = 'in', dpi = 1200)


#loop through GCMs and use climate balance + acreage to project pumping amounts
proj_dirs <- list.dirs('data/climate/maca', recursive = F)
for(i in 1:length(proj_dirs)){
  proj_dir <- proj_dirs[i]
  scenario <- word(proj_dir, -1, sep = '/')
  
  proj_precip <- read_csv(paste0(proj_dir,'/precip.csv'))
  proj_eta <- read_csv(paste0(proj_dir,'/eta_kc.csv'))
  proj_climate <- left_join(proj_precip, proj_eta) %>%
    filter(radius == climate_radius) %>%
    mutate(bal = precip-eta) %>%
    group_by(well, year = year(date)) %>%
    summarise(bal = sum(bal))
  
  #get 'business as usual' acreage - observed acreage until 2025, then repeat the 2025 acreage until 2099 
  dat_bau <- proj_climate %>%
    left_join(acres_2025) %>%
    left_join(select(dat, well, radius, year, acres_irr)) %>%
    mutate(acres_irr = ifelse(year > 2025, acres_2025, acres_irr)) %>% #replace 2006-2025 acreage with observations
    select(!acres_2025)
  
  dat_exp <- proj_climate %>%
    left_join(sen_preds)
  
  pred_bau <- data.frame()
  pred_exp <- data.frame()
  for(w in unique(dat$well)){
    for(r in unique(dat$radius)){
      hist_dat <- filter(dat, well == w, radius == r)
      if(nrow(hist_dat) < 30) next #skip well-radius combo if not enough data
      amt_lm <- lm(amt~bal+acres_irr, data = hist_dat)
      mm_lm <- lm(mm~bal+acres_irr, data = hist_dat)
      
      pred_bau_r <- data.frame(
        year = 2006:2099,
        amt = predict(amt_lm, newdata = filter(dat_bau, well == w, radius == r)),
        mm = predict(mm_lm, newdata = filter(dat_bau, well == w, radius == r)),
        well = w,
        radius = r,
        climate_scenario = scenario,
        irrigation_scenario = 'bau') %>%
        select(well, radius, year, amt, mm, climate_scenario, irrigation_scenario)
      
      pred_exp_r <- data.frame(
        year = 2006:2099,
        amt = predict(amt_lm, newdata = filter(dat_exp, well == w, radius == r)),
        mm = predict(mm_lm, newdata = filter(dat_exp, well == w, radius == r)),
        well = w,
        radius = r,
        climate_scenario = scenario,
        irrigation_scenario = 'exp') %>%
        select(well, radius, year, amt, mm, climate_scenario, irrigation_scenario)
      
      pred_bau <- rbind(pred_bau, pred_bau_r)
      pred_exp <- rbind(pred_exp, pred_exp_r)
    }
  }
  write_csv(pred_bau, paste0('data/pumping/projections/',scenario,'/annual_bau.csv'))
  write_csv(pred_exp, paste0('data/pumping/projections/',scenario,'/annual_exp.csv'))
}


