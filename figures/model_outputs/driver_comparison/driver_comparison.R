# select well and load data -----------------------------------------------
library(tidyverse)
source('scripts/functions/utilities.R')
source('scripts/functions/theme.R')

# model comparison --------------------------------------------------------
wells_sel <- c('rl02','wb01','sn01','jf01','dg01')
model_name <- 'warmup_step'
ts <- tibble()
for(i in 1:length(wells_sel)){
  well_sel <- wells_sel[i]
  output_dir <- paste0('data/models/',well_sel,'/',model_name,'/out/')
  
  gwl <- read_csv(paste0('data/models/',well_sel,'/',model_name,'/in/gwl.csv'))
  
  params <- read_csv(list.files(paste0(output_dir,'params/'), full.names = T)) %>% rename(param = 1)
  constant_d <- params$optimal[params$param == 'constant_d' & params$train_set == max(params$train_set)]
  
  ts_files <- list.files(paste0(output_dir,'train_series/'), full.names = T)
  ts_i <- read_csv(ts_files[length(ts_files)], col_types = cols(Head_Calibration = 'd')) %>%
    rename(date = 1) %>%
    select(date, sim = Simulation, obs_cal = Head_Calibration, rch = recharge, irr, step, well, model_name) %>%
    left_join(gwl) %>%
    mutate(well = well) %>%
    rename(obs_all = gwl) %>%
    mutate(irr_frac = abs(irr)/rch,
           sim_correct = sim-step-constant_d,
           sim_destep = sim-step,
           obs_correct = obs_all-step-constant_d,
           d = constant_d)
  
  ts <- rbind(ts, ts_i)
}
ts$well <- factor(ts$well, levels = wells_sel)

ggplot(ts, aes(x = well, fill = well, y = irr_frac)) +
  geom_hline(yintercept = 1, linetype = 'dashed') +
  geom_boxplot(outliers = F) 
ggplot(ts, aes(x = well, fill = well, y = rch)) +
  geom_hline(yintercept = 1, linetype = 'dashed') +
  geom_boxplot(outliers = F) 
ggplot(ts, aes(x = well, fill = well, y = irr)) +
  geom_hline(yintercept = 1, linetype = 'dashed') +
  geom_boxplot(outliers = F) 
ggplot(ts, aes(x = date, y = rch, color = well)) +
  geom_line() +
  geom_hline(yintercept = 1, linetype = 'dashed') +
  facet_wrap(vars(well))

ts_med <- ts %>%
  group_by(well) %>%
  summarise(across(c(sim_correct, rch, irr, irr_frac), median))

ts_var <- ts %>%
  group_by(well) %>%
  summarise(across(c(sim_correct, rch, irr, irr_frac), ~sqrt(var(.x)))) %>%
  mutate(sum = irr+rch,
         ratio = irr/rch)

ts_cors <- ts %>%
  group_by(well) %>%
  summarise(across(c(rch, irr), ~cor(.x, sim_correct, use = 'pairwise.complete')^2))

ggplot(subset(ts, well == 'rl02'), aes(x = rch, y = sim_correct)) +
  geom_point()
ggplot(subset(ts, well == 'rl02'), aes(x = irr, y = sim_correct)) +
  geom_point()

plot_dat <- pivot_longer(ts_cors, c(rch, irr), names_to = 'var', values_to = 'val') %>%
  mutate(var = factor(var, levels = c('rch', 'irr')))
ggplot(plot_dat, aes(x = var, y = val, fill = well)) +
  geom_hline(yintercept = seq(0,1,.25), lty = 'longdash', alpha = 0.3) +
  geom_col(color = 'black') +
  geom_text(aes(y = val-.05, label = round(val,2))) +
  facet_wrap(vars(well), nrow = 1)  +
  scale_y_continuous(limits = c(0,1), name = NULL) +
  scale_x_discrete(labels = c('Recharge', 'Irrigation'), name = NULL) +
  theme(legend.position = 'none',
        axis.text.x = element_text(angle = 45, hjust = 1),
        strip.text = element_blank(),
        text = element_text(size = 16),
        panel.spacing = unit(0.25, 'in'))
ggsave('figures/model_outputs/driver_comparison/r2_bars.png',
       height = 3.5, width = 12, units = 'in')

asf <- tibble(
  frac_med = ts_med$irr_frac,
  r2 = ts_cors$ratio
)
ggplot(asf, aes(frac_med, r2)) + geom_point()


irr_tot <- read_csv('data/pumping/wimas/annual.csv') %>%
  filter(use == 'IRR' & radius == 4) %>%
  group_by(well) %>%
  summarize(amt = mean(amt))
irr_comp <- left_join(ts_cors, irr_tot) %>%
  mutate(well = factor(well, levels = wells_sel))
ggplot(irr_comp, aes(x = amt, y = irr, color = well)) +
  geom_point() +
  scale_x_continuous(name = 'Annual Irrigation [af]',
                     expand = expansion(0.2)) +
  scale_y_continuous(name = 'Irrigation Impact R2',
                     expand = expansion(0.2)) +
  theme(legend.position = 'none',
        text = element_text(size = 14))
ggsave('figures/model_outputs/driver_comparison/irr_impact_v_amount.png',
       height = 3, width = 3, units = 'in')


pct_coarse <- tibble(
  well = c('rl02', 'wb01', 'sn01', 'jf01', 'dg01'),
  pct = c(50, 75, 70, 60, 45)
)
pct_comp <- left_join(ts_cors, pct_coarse) %>%
  mutate(well = factor(well, levels = wells_sel))
ggplot(pct_comp, aes(x = pct, y = irr, color = well)) +
  geom_point() +
  scale_x_continuous(name = 'Percent Coarse',
                     expand = expansion(0.2)) +
  scale_y_continuous(name = 'Irrigation Impact R2',
                     expand = expansion(0.2)) +
  theme(legend.position = 'none',
        text = element_text(size = 14))
ggsave('figures/model_outputs/driver_comparison/irr_impact_v_coarse.png',
       height = 3, width = 3, units = 'in')


# annual stuff ------------------------------------------------------------
ts_annual <- mutate(ts, wateryear = ifelse(month(date) >= 10, year(date)+1, year(date))) %>%
  filter(wateryear %in% 1985:2024) %>%
  group_by(well, wateryear) %>%
  summarise(across(c(sim, rch, irr, sim_correct), ~mean(.x, na.rm = T))) %>%
  mutate(irr_frac = abs(irr)/rch)

ts_annual_med <- group_by(ts_annual, well) %>%
  summarise(across(c(sim_correct, rch, irr, irr_frac), median))

ts_annual_var <- ts_annual %>%
  group_by(well) %>%
  summarise(across(c(sim_correct, rch, irr, irr_frac), var)) %>%
  mutate(sum = irr+rch,
         ratio = irr/rch)

ts_annual_cors <- ts_annual %>%
  group_by(well) %>%
  summarise(across(c(rch, irr), ~cor(.x, sim_correct)^2)) %>%
  mutate(ratio = irr/rch)

ts_annual_long <- pivot_longer(ts_annual, !c(wateryear, well), names_to = 'var', values_to = 'val') %>%
  filter(var %in% c('rch', 'irr')) %>%
  mutate(var = factor(var, levels = c('rch', 'irr')),
         well = factor(well, levels = wells_sel))

#lines
ggplot(ts_annual_long, aes(x = wateryear, y = abs(val), color = var)) +
  geom_line() +
  facet_wrap(vars(well), ncol = 1) +
  ylab('|GWL Contribution| [m]') +
  scale_color_manual(limits = c('rch', 'irr'), values = c('steelblue', 'red3'))

#boxes
ggplot(ts_annual_long, aes(x = var, y = abs(val), fill = var)) +
  geom_boxplot() +
  facet_wrap(vars(well), ncol = 3) +
  ylab('|GWL Contribution| [m]') +
  scale_fill_manual(limits = c('rch', 'irr'), values = c('steelblue', 'red3'))

#irr frac boxes
ggplot(ts_annual, aes(x = well, fill = well, y = irr_frac)) +
  geom_boxplot() +
  scale_fill_discrete() +
  ylab('Irr / Rch') +
  ylim(c(0,2))
