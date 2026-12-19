# data --------------------------------------------------------------------
library(tidyverse)
library(modifiedmk)
source('scripts/functions/utilities.R')
source('scripts/functions/theme.R')

wells_sel <- c('rl02','wb01','sn01','sn02','dg01')
# wells_sel <- 'dg01'
model_name <- c('flex_irr_lump4_bau', 'flex_irr_lump4_exp')
files <- expand.grid(wells_sel, model_name)

# gcm_order <- c('bcc', 'gfdl', 'ccsm4', 'canesm', 'cnrm')

sim_files <- list.files(paste0('data/models/',files[,1],'/',files[,2],'/out/projections/'), full.names = T)
dat <- read_csv(sim_files) %>%
  select(date, sim = Simulation, rch = recharge, irr, step, well, model_name, scenario) %>%
  mutate(well = factor(well, levels = wells_sel),
         sim = sim-step)

dat_annual <- dat %>%
  group_by(well, model_name, scenario, year = year(date)) %>%
  summarise(across(c(sim, rch, irr), mean)) %>%
  mutate(gcm = word(scenario, 1, sep = '_'),
         rcp = word(scenario, 2, sep = '_')) %>%
  mutate(well = factor(well, levels = wells_sel),
         gcm = factor(gcm))


# scenario trends ---------------------------------------------------------
library(trend)

well_sel <- c('rl02')
ggplot(filter(dat_annual, well == well_sel), aes(x = year, y = sim, color = gcm)) +
  geom_line(alpha = 0.3) +
  geom_line(data = filter(dat_annual, year %in% 1985:2025 & gcm == 'bcc-csm1-1', well == well_sel),
            aes(x = year, y = sim), color = 'black') +
  geom_smooth(se = F) +
  xlab(NULL) +
  ylab(NULL) +
  scale_color_discrete(guide = NULL) +
  facet_wrap(vars(model_name, rcp), scales = 'fixed', nrow = 4) +
  theme(strip.text = element_blank(),
        text = element_text(size = 14))
ggsave('figures/model_outputs/projections/rl02_spaghetti.png',
       height = 8, width = 4, units = 'in', dpi = 1000)

scenario_trends <- dat_annual %>%
  filter(year >= 2026) %>%
  group_by(well, model_name, gcm, rcp) %>%
  summarise(across(c(sim, rch, irr),
                   list(mk_tau = ~mk.test(.x)$estimates[['tau']],
                        mk_p = ~mk.test(.x)$p.value,
                        sen = ~sens.slope(.x)$estimates[["Sen's slope"]]))) %>%
  pivot_longer(ends_with('_tau'), names_to = 'var', values_to = 'mk') %>%
  pivot_longer(ends_with('_p'), names_to = 'var2', values_to = 'p') %>%
  pivot_longer(ends_with('_sen'), names_to = 'var3', values_to = 'sen') %>%
  mutate(var = word(var,1,sep = '_'),
         var2 = word(var2,1,sep='_'),
         var3 = word(var3,1,sep='_')) %>%
  filter(var == var2,
         var == var3) %>% 
  select(well, gcm, rcp, var, mk, sen, p) %>%
  mutate(var = factor(var, levels = c('sim', 'rch', 'irr')),
         sig = p <= 0.05)

ggplot(subset(scenario_trends, model_name == 'flex_irr_lump4_exp'), aes(x = var, y = mk, fill = var)) +
  geom_hline(yintercept = c(-0.154, 0.154), lty = 'dashed', alpha = 0.5) +
  geom_hline(yintercept = 0) +
  geom_boxplot() +
  # geom_point(size = 2) +#position = position_dodge2(padding = 0), color = 'black', width = 0.8) +
  # geom_text(aes(y = 0.75*mk, alpha = sig), label = '*') +
  scale_alpha_manual(values = c(0,1)) +
  facet_wrap(vars(rcp,well), nrow = 2) +
  ylab('Mann-Kendall Trend') +
  scale_x_discrete(name = NULL, labels = c('GWL', 'RCH', 'IRR')) +
  scale_fill_manual(values = c('#F8766D', '#619CFF', '#00BA38')) +
  theme(legend.position = 'none',
        # strip.text = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 1),
        text = element_text(size = 12))
ggsave('figures/model_outputs/projections/driver_boxes_exp.png',
       height = 5, width = 8, units = 'in', dpi = 1000)


# isolate sens slopes -----------------------------------------------------

obs_files <- list.files(paste0('data/models/',files[,1],'/',files[,2],'/out/train_series/'), full.names = T)
obs <- read_csv(obs_files[str_detect(obs_files, 'full_cal.csv')]) %>%
  rename(date = 1) %>%
  mutate(gwl = Simulation - step) %>%
  group_by(well, year = year(date)) %>%
  summarise(gwl = mean(gwl))



projs <- dat_annual %>%
  mutate(scen = paste0(rcp,'_',word(model_name, -1, sep = '_')),
         scen = factor(scen, levels = c('rcp45_bau', 'rcp85_bau', 'rcp45_exp', 'rcp85_exp'))) %>%
  filter(year >= 2026) %>%
  select(well, scen, gcm, year, gwl = sim)
projs_ribbon <- projs %>%
  group_by(well, scen, year) %>%
  summarise(gwl_mean = mean(gwl),
            gwl_upper = quantile(gwl, 0.95),
            gwl_lower = quantile(gwl, 0.05))
  
sens <- scenario_trends %>%
  filter(var == 'sim') %>%
  group_by(well, model_name, rcp) %>%
  summarise(median_sen = median(sen),
            upper_sen = quantile(sen, p = 0.95),
            lower_sen = quantile(sen, p = 0.05)) %>%
  mutate(scen = paste0(rcp,'_',word(model_name, -1, sep = '_')),
         scen = factor(scen, levels = c('rcp45_bau', 'rcp85_bau', 'rcp45_exp', 'rcp85_exp'))) %>%
  ungroup(.)

projs_trends <- expand.grid(well = unique(sens$well), scen = unique(sens$scen), year = 2026:2099) %>%
  left_join(select(filter(obs, year == 2025), well, int = gwl)) %>%
  left_join(select(sens, well, scen, contains('sen'))) %>%
  mutate(median_trend = median_sen*(year-2025) + int,
         upper_trend = upper_sen*(year-2025) + int,
         lower_trend = lower_sen*(year-2025) + int)
projs_trends_sigs <- scenario_trends %>%
  filter(var == 'sim') %>%
  group_by(well, model_name, rcp) %>%
  summarise(sig = t.test(mk)$p.value)

wells_sel <- c('rl02', 'wb01', 'sn01', 'dg01')
wells_sel <- c('sn01')
scen_labels <- c('4.5\nCons.', '8.5\nCons.', '4.5\nExp.', '8.5\nExp.')
scen_colors <- c("#00BFC4", "#F8766D", "#7CAE00", "#C77CFF")
ggplot() +
  geom_line(data = filter(obs, well %in% wells_sel), aes(x = year, y = gwl), color = 'black', size = 0.7) +
  # geom_line(data = filter(projs, well %in% wells_sel), aes(x = year, y = gwl, color = scen, lty = gcm), alpha = 0.1) +
  scale_linetype_manual(values = rep('solid', length(unique(projs$gcm))), guide = NULL) +
  # geom_ribbon(data = filter(projs_trends, well %in% wells_sel), aes(x = year, ymax = upper_trend, ymin = lower_trend, fill = scen), alpha = 0.2) +
  geom_ribbon(data = filter(projs_ribbon, well %in% wells_sel), aes(x = year, ymax = gwl_upper, ymin = gwl_lower, fill = scen), alpha = 0.1, size = 0.4) +
  geom_line(data = filter(projs_ribbon, well %in% wells_sel), aes(x = year, y = gwl_mean, color = scen), size = 0.7) +
  # geom_line(data = filter(projs_trends, well %in% wells_sel), aes(x = year, y = median_trend, color = scen), linewidth = 1, lty = 'dashed') +
  # geom_hline(data = filter(well_info, well %in% wells_sel), aes(yintercept = river_datum/3.281)) +
  scale_color_manual(guide = NULL, values = scen_colors) +
  scale_fill_discrete(guide = NULL) +
  ylab(NULL) +
  xlab(NULL) +
  facet_wrap(vars(factor(well, levels = wells_sel)), scales = 'free', nrow = 1)+
  theme(text = element_text(size = 14),
        strip.text = element_blank(),
        plot.margin = unit(c(3,3,3,3), 'mm'))
        # panel.spacing = unit(0.25, 'in'))
ggsave(paste0('figures/model_outputs/projections/',wells_sel,'_trend_ts.png'),
       height = 2.8, width = 3.5, units = 'in', dpi = 1200)


ggplot(filter(sens, well %in% wells_sel), aes(x = scen, y = median_sen*100, fill = scen)) +
  geom_hline(yintercept = 0) +
  geom_col(color = 'black') +
  geom_errorbar(aes(ymin = lower_sen*100, ymax = upper_sen*100), color = 'grey30', width = 0.5) +
  ylim(c(min(sens$lower_sen)*100, max(sens$upper_sen)*100)) +
  ylab(NULL) +
  scale_x_discrete(labels = scen_labels, name = NULL) +
  scale_fill_manual(guide = NULL, values = scen_colors) +
  facet_wrap(vars(factor(well, levels = wells_sel)), scales = 'fixed', nrow = 1) +
  theme(text = element_text(size = 14),
        strip.text = element_blank())
        # panel.spacing = unit(0.25, 'in'))
ggsave(paste0('figures/model_outputs/projections/',wells_sel,'_trend_bars.png'),
       height = 2.5, width = 3.2, units = 'in', dpi = 1200)
# compare drivers between models ------------------------------------------

mean_dat_annual <- dat_annual %>%
  group_by(well, model_name, year) %>%
  summarise(across(c(sim, rch, irr), mean))

ggplot(mean_dat_annual, aes(x = year, y = irr, color = model_name)) +
  geom_line()

lm_dat <- filter(mean_dat_annual, year >= 2027) %>%
  pivot_wider(id_cols = c(well, year), names_from = model_name, values_from = irr)

lm(flex_lump4_upirr10 ~ flex_lump4, data = lm_dat)
lm(flex_lump4_upirr20 ~ flex_lump4, data = lm_dat)

ggplot(lm_dat, aes(x = flex_lump4)) +
  geom_abline(slope = 1.5) +
  geom_point(aes(y = flex_lump4_upirr10), color = 'forestgreen') +
  geom_point(aes(y = flex_lump4_upirr20), color = 'steelblue') +
  xlim(c(-1,0)) +
  ylim(c(-1.1,0))
