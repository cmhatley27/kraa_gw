library(MuMIn)
source('scripts/functions/utilities.R')
library(tidyverse)

sigs <- read_csv('data/climate/climate_sigs.csv') %>%
  filter(gcm == 'hist', year >= 1981)
hist_pumping <- read_csv('data/pumping/wimas/annual_lumped.csv') %>%
  filter(use == 'IRR', year >= 1981)

wells_sel <- c('rl02', 'wb01', 'sn01', 'sn02', 'dg01')

dat <- left_join(hist_pumping, sigs) %>%
  select(!c(use, mm, gcm, rcp)) %>%
  mutate(growing_bal = summer_bal + spring_bal) %>%
  filter(well %in% wells_sel)

cors <- filter(dat, radius == 4, well == 'dg01') %>%
  select(!c(well, radius, year)) %>%
  cor(.)

lm_summary <- data.frame()
for(w in wells_sel){
  well_sel <- w
  
  lm_dat <- filter(dat, radius == 4, well == well_sel) %>%
    select(!c(well, radius, year))  %>%
    select(!c(n99, f99, sii, ssn_index, max_5d, max_1d, winter_p, fall_p, winter_bal, fall_bal))
  
  global <- lm(amt ~ ., data = lm_dat, na.action = na.fail)
  lm_summary_w <- dredge(global, extra = 'adjR^2') %>%
    mutate(well = well_sel)
  
  lm_summary <- rbind(lm_summary, lm_summary_w)
}


        
lms <- dat %>%
  group_by(well, radius) %>%
  summarise(r2 = summary(lm(amt~ann_bal + n_wet))$r.squared)
summary(lms$r2[lms$radius == 4])


lm_sel <- lm(amt ~ ann_bal + n_wet, data = filter(dat, well == 'sn01', radius == 4))
summary(lm_sel)



ggplot(filter(dat, well == 'sn01', radius == 4), aes(x = predict(lm_sel), y = amt)) +
  geom_point() +
  geom_smooth(method = 'lm', lty = 'dashed', se = F)


