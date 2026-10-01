library(tidyverse)
library(modifiedmk)
source('scripts/functions/utilities.R')
source('scripts/functions/theme.R')

wells_sel <- c('rl02','wb01','sn01','jf01','dg01')
model_name <- 'warmup_step_proj'

gcm_order <- c('bcc', 'gfdl', 'ccsm4', 'canesm', 'cnrm')

sim_files <- list.files(paste0('data/models/',wells_sel,'/',model_name,'/out/projections/'), full.names = T)
dat <- read_csv(sim_files) %>%
  select(date, sim = Simulation, rch = recharge, irr, step, well, scenario) %>%
  mutate(well = factor(well, levels = wells_sel),
         sim = sim-step)

trends <- dat %>%
  filter(year(date) >= 2025) %>%
  group_by(well, scenario) %>%
  summarise(coef = summary(lm(sim~date))$coefficients[2,1],
            p = summary(lm(sim~date))$coefficients[2,4]) %>%
  mutate(gcm = word(scenario, 1, sep = '_'),
         rcp = word(scenario, 2, sep = '_'),
         sig = ifelse(p <= 0.05, gcm,'zzz')) %>%
  mutate(well = factor(toupper(well), levels = toupper(wells_sel)),
         gcm = factor(gcm, levels = gcm_order))


line_dat <- dat %>%
  filter(well == 'rl02') %>%
  mutate(gcm = word(scenario, 1, sep = '_'),
         rcp = word(scenario, 2, sep = '_')) %>%
  mutate(well = factor(well, levels = wells_sel),
         gcm = factor(gcm, levels = gcm_order))
#daily lines for a well
ggplot(subset(line_dat, year(date) >= 1985), aes(x = date, y = sim, color = gcm)) +
  geom_line() +
  geom_line(data = subset(line_dat, year(date) %in% seq(1985,2024)), 
            aes(x = date, y = sim), color = 'black') +
  geom_smooth(data = subset(line_dat, year(date) >= 2025), method = 'lm', se = F, linetype = 'dashed') +
  facet_grid(rows = vars(gcm), cols = vars(rcp))



dat_annual <- dat %>%
  group_by(well, scenario, year = year(date)) %>%
  summarise(across(c(sim, rch, irr), mean)) %>%
  mutate(gcm = word(scenario, 1, sep = '_'),
         rcp = word(scenario, 2, sep = '_')) %>%
  mutate(well = factor(well, levels = wells_sel),
         gcm = factor(gcm, levels = gcm_order))

trends_annual <- dat_annual %>%
  filter(year >= 2025) %>%
  group_by(well, scenario) %>%
  summarise(across(c(sim, rch, irr),
                   list(
                     coef = ~summary(lm(.x~year))$coefficients[2,1],
                     p = ~summary(lm(.x~year))$coefficients[2,4],
                     mk = ~mmkh(.x)['Tau'],
                     mk_p = ~mmkh(.x)['new P-value']
                   ))) %>%
  ungroup(.) %>%
  mutate(gcm = word(scenario, 1, sep = '_'),
         rcp = word(scenario, 2, sep = '_')) %>%
  mutate(across(ends_with('mk_p'),
                list(sig = ~ifelse(.x <= 0.05, gcm, 'zzz')))) %>%
  mutate(across(ends_with('sig'),
                ~ifelse(is.na(.x),'zzz',.x))) %>%
  mutate(well = factor(toupper(well), levels = toupper(wells_sel)),
         gcm = factor(gcm, levels = gcm_order))

#annual lines for a well
ggplot(subset(dat_annual, year >= 1985 & well == 'rl02'), aes(x = year, y = sim, color = gcm)) +
  geom_line() +
  geom_line(data = subset(dat_annual, year %in% seq(1985,2024) & well == 'rl02'), 
            aes(x = year, y = sim), color = 'black') +
  geom_smooth(data = subset(dat_annual, year >= 2025 & well == 'rl02'), method = 'lm', se = F, linetype = 'dashed') +
  facet_grid(rows = vars(gcm), cols = vars(rcp))

ggplot(subset(dat_annual, year >= 1985 & well == 'rl02'), aes(x = year, y = rch, color = gcm)) +
  geom_line() +
  geom_line(data = subset(dat_annual, year %in% seq(1985,2024) & well == 'rl02'), 
            aes(x = year, y = rch), color = 'black') +
  geom_smooth(data = subset(dat_annual, year >= 2025 & well == 'rl02'), method = 'lm', se = F, linetype = 'dashed') +
  facet_grid(rows = vars(gcm), cols = vars(rcp))

ggplot(subset(dat_annual, year >= 1985 & well == 'rl02'), aes(x = year, y = irr, color = gcm)) +
  geom_line() +
  geom_line(data = subset(dat_annual, year %in% seq(1985,2024) & well == 'rl02'), 
            aes(x = year, y = irr), color = 'black') +
  geom_smooth(data = subset(dat_annual, year >= 2025 & well == 'rl02'), method = 'lm', se = F, linetype = 'dashed') +
  facet_grid(rows = vars(gcm), cols = vars(rcp))


#annual bars
ggplot(trends_annual, aes(x = rcp, color = gcm, fill = sim_mk_p_sig, y = sim_mk)) +
  geom_col(position = position_dodge2(padding = 0.15), width = 0.75) +
  geom_hline(yintercept = 0) +
  facet_wrap(vars(well), nrow = 1) +
  scale_x_discrete(limits = c('rcp45', 'rcp85'), labels = c('4.5', '8.5'), name = 'RCP') +
  scale_color_manual(limits = gcm_order,
                     values = gg_color_hue(5), guide = NULL) +
  scale_fill_manual(limits = c(gcm_order, 'zzz'),
                    values = c(gg_color_hue(5), 'white'), guide = NULL) +
  ylab('M-K Trend')
ggsave('figures/model_outputs/projections/sim_trend_bars.png',
       height = 2.5, width = 10, units = 'in')

ggplot(trends_annual, aes(x = rcp, color = gcm, fill = rch_mk_p_sig, y = rch_mk)) +
  geom_col(position = position_dodge2(padding = 0.15), width = 0.75) +
  geom_hline(yintercept = 0) +
  facet_wrap(vars(well), nrow = 1) +
  scale_x_discrete(limits = c('rcp45', 'rcp85'), labels = c('4.5', '8.5'), name = 'RCP') +
  scale_color_manual(limits = gcm_order,
                     values = gg_color_hue(5), guide = NULL) +
  scale_fill_manual(limits = c(gcm_order, 'zzz'),
                    values = c(gg_color_hue(5), 'white'), guide = NULL) +
  ylab('M-K Trend')
ggsave('figures/model_outputs/projections/rch_trend_bars.png',
       height = 2.5, width = 10, units = 'in')

ggplot(trends_annual, aes(x = rcp, color = gcm, fill = irr_mk_p_sig, y = irr_mk)) +
  geom_col(position = position_dodge2(padding = 0.15), width = 0.75) +
  geom_hline(yintercept = 0) +
  facet_wrap(vars(well), nrow = 1) +
  scale_x_discrete(limits = c('rcp45', 'rcp85'), labels = c('4.5', '8.5'), name = 'RCP') +
  scale_color_manual(limits = gcm_order,
                     values = gg_color_hue(5), guide = NULL) +
  scale_fill_manual(limits = c(gcm_order, 'zzz'),
                    values = c(gg_color_hue(5), 'white'), guide = NULL) +
  ylab('M-K Trend')
ggsave('figures/model_outputs/projections/irr_trend_bars.png',
       height = 2.5, width = 10, units = 'in')




# ensemble means ----------------------------------------------------------
dat_means <- dat_annual %>%
  group_by(well, year, rcp) %>%
  summarise(across(c(sim, rch, irr),
                   list(mean = mean, min = min, max = max, median = median,
                        q80 = ~quantile(.x, 0.8),
                        q20 = ~quantile(.x, 0.2)))) %>%
  mutate(well = factor(well, levels = wells_sel))
  
ggplot(subset(dat_means, year >= 2025), aes(x = year, color = well)) +
  geom_ribbon(aes(ymin = sim_min, ymax = sim_max, fill = well), alpha = 0.3) +
  geom_line(aes(y = sim_mean), linewidth = 1) +
  geom_smooth(aes(y = sim_mean), method = 'lm', se = F, linetype = 'dashed', color = 'black', alpha = 0.7) +
  # geom_smooth(aes(y = sim_min), method = 'lm', se = F, linetype = 'dashed', color = 'black', alpha = 0.7) +
  # geom_smooth(aes(y = sim_max), method = 'lm', se = F, linetype = 'dashed', color = 'black', alpha = 0.7) +
  geom_line(data = subset(dat_means, year %in% seq(1985,2025)), 
            aes(y = sim_mean), color = 'black') +
  facet_wrap(vars(rcp,well), scales = 'free_y', nrow = 2) +
  ylab('Groundwater Level [m]') +
  xlab(NULL) +
  theme(legend.position = 'none',
        strip.text = element_blank(),
        text = element_text(size = 16))
ggsave('figures/model_outputs/projections/drivers_boxes.png',
       height = 3, width = 5, units = 'in')

mean_trends <- dat_means %>%
  group_by(well, rcp) %>%
  summarise(across(ends_with('mean'),
            list(
              coef = ~summary(lm(.x~year))$coefficients[2,1],
              p = ~summary(lm(.x~year))$coefficients[2,4],
              mk = ~mmkh(.x)['Tau'],
              mk_p = ~mmkh(.x)['new P-value']
            )))
bar_dat <- pivot_longer(mean_trends, ends_with('mean_mk'), names_to = 'var', values_to = 'mk') %>%
  pivot_longer(ends_with('mk_p'), names_to = 'var2', values_to = 'mk_p') %>%
  mutate(var = word(var,1,sep = '_'),
         var2 = word(var2,1,sep='_')) %>%
  filter(var == var2) %>% 
  select(well, rcp, var, mk, mk_p) %>%
  mutate(var = factor(var, levels = c('sim', 'rch', 'irr')),
         sig = mk_p <= 0.05)

ggplot(subset(bar_dat), aes(x = var, y = mk, fill = well)) +
  geom_col(position = position_dodge2(padding = 0), color = 'black', width = 0.8) +
  geom_hline(yintercept = 0) +
  geom_text(aes(y = 0.75*mk, alpha = sig), label = '*') +
  scale_alpha_manual(values = c(0,1)) +
  facet_wrap(vars(rcp,well), nrow = 2) +
  ylab('Mann-Kendall Trend') +
  scale_x_discrete(name = NULL, labels = c('GWL', 'RCH', 'IRR')) +
  theme(legend.position = 'none',
        strip.text = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 1),
        text = element_text(size = 16))
ggsave('figures/model_outputs/projections/trend_bars.png',
       height = 4, width = 9, units = 'in')
