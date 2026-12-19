# dat ---------------------------------------------------------------------
library(tidyverse)
source('scripts/functions/utilities.R')

sigs <- read_csv('data/climate/climate_sigs.csv') %>%
  mutate(period = case_when(
           year %in% 2000:2025 ~ 'hist',
           year %in% 2026:2049 ~ 'early',
           year %in% 2050:2074 ~ 'mid',
           year %in% 2075:2099 ~ 'late',
           .default = NA
         )) %>%
  mutate(period = factor(period, levels = c('hist', 'early', 'mid', 'late')))
sigs$gcm <- factor(sigs$gcm, levels = unique(sigs$gcm))

#optionally add annual pumping if already projected
pumping <- read_csv('data/pumping/comparison.csv')
sigs <- left_join(sigs, pumping)

sigs_order <- colnames(sigs)
sigs_order <- sigs_order[sigs_order %nin% c('well', 'gcm', 'rcp', 'year', 'period')]

# historical period comparison ---------------------------------------------
well_sel <- 'dg01'
rcp <- 'rcp45'

plot_dat <- filter(sigs, well == well_sel, period == 'hist', rcp == rcp)  %>%
  pivot_longer(!c(well, gcm, rcp, year, period), names_to = 'var', values_to = 'val')
plot_dat$var <- factor(plot_dat$var, levels = sigs_order)
plot_dat$gcm <- factor(plot_dat$gcm, levels = unique(plot_dat$gcm))


ggplot(plot_dat, aes(x = gcm, fill = gcm, y = val)) +
  geom_boxplot() +
  scale_x_discrete(name = NULL, labels = NULL) +
  ylab(NULL) +
  facet_wrap(vars(var), scales = 'free')
ggsave('figures/projections/climate_sig_hist_comparison_rcp45.png',
       height = 7.5, width = 13.33, units = 'in')

# projection changes ------------------------------------------------------
well_sel <- 'dg01'
var_sel <- 'ann_p'

plot_dat <- filter(sigs, well == well_sel, !is.na(period), gcm != 'hist') %>%
  pivot_longer(!c(well, gcm, rcp, year, period), names_to = 'var', values_to = 'val') %>%
  filter(var %in% var_sel)

ggplot(plot_dat, aes(x = period, y = val, fill = gcm, lty = rcp)) +
  geom_boxplot() +
  facet_wrap(vars(gcm))


# mean projection changes -------------------------------------------------
well_sel <- 'dg01'

plot_dat <- filter(sigs, well == well_sel, !is.na(period), gcm != 'hist') %>%
  pivot_longer(!c(well, gcm, rcp, year, period), names_to = 'var', values_to = 'val') %>%
  group_by(gcm, rcp, period, var) %>%
  summarise(mean_val = mean(val))
plot_dat$var <- factor(plot_dat$var, levels = sigs_order)


ggplot(plot_dat, aes(x = period, y = mean_val, fill = rcp)) +
  geom_boxplot() +
  xlab(NULL) +
  ylab(NULL) +
  facet_wrap(vars(var), scales = 'free_y')
ggsave('figures/projections/climate_sig_future_changes.png',
       height = 5, width = 8, units = 'in')


# selected projection changes ---------------------------------------------
well_sel <- 'dg01'
well_sel <- c('rl02', 'wb01', 'sn01', 'sn02', 'dg01')

vars_sel <- c('ann_bal')
vars_label <- c(' Ensemble Annual Water Balance [mm]')

rcp_label <- c('RCP 4.5', 'RCP 8.5')

period_label <- c('2026-49', '50-74', '75-99')

plot_dat <- filter(sigs, well %in% well_sel, !is.na(period), period != 'hist') %>%
  pivot_longer(!c(well, gcm, rcp, year, period), names_to = 'var', values_to = 'val') %>%
  group_by(well, gcm, rcp, period, var) %>%
  summarise(mean_val = mean(val)) %>%
  filter(var %in% vars_sel) %>%
  mutate(var = factor(var, levels = vars_sel, labels = vars_label))

hist_levels <- filter(sigs, well %in% well_sel, gcm == 'hist', period == 'hist') %>%
  pivot_longer(!c(well, gcm, rcp, year, period), names_to = 'var', values_to = 'val') %>%
  group_by(well, var) %>%
  summarise(mean_val = mean(val)) %>%
  filter(var %in% vars_sel) %>%
  mutate(var = factor(var, levels = vars_sel, labels = vars_label))


ggplot(plot_dat, aes(x = period, y = mean_val, fill = rcp)) +
  geom_hline(data = hist_levels, aes(yintercept = mean_val), lty = 'dashed') +
  geom_boxplot() +
  scale_x_discrete(name = 'Projection Year', labels = period_label) +
  ylab(NULL) +
  scale_fill_manual(name = NULL, labels = rcp_label, values = c("#00BFC4", "#F8766D")) +
  ggtitle(vars_label) +
  facet_wrap(vars(factor(well, levels = well_sel)), scales = 'free_y', nrow = 1) +
  theme(text = element_text(size = 14),
        legend.position = 'bottom')
ggsave('figures/projections/dg01_climate_changes.png',
       height = 3, width = 5.25, units = 'in', dpi = 1200)
# growing season water balance --------------------------------------------
bal <- sigs %>%
  mutate(summer_bal_pct = summer_bal/summer_p,
         spring_bal_pct = spring_bal/spring_p,
         grow_bal = summer_bal+spring_bal,
         grow_bal_pct = grow_bal/(summer_p+spring_p),
         ann_bal_pct = ann_bal/ann_p)

bal_fil <- filter(bal, gcm == 'hist')

bal_fil %>%
  group_by(well) %>%
  summarise(mean(ann_bal_pct))


# pumping change ----------------------------------------------------------
well_sel <- 'dg01'

pump_dat <- filter(sigs, well == well_sel, !is.na(period), gcm != 'hist') %>%
  pivot_longer(!c(well, gcm, rcp, year, period), names_to = 'var', values_to = 'val') %>%
  group_by(gcm, rcp, period, var) %>%
  summarise(mean_val = mean(val)) %>%
  group_by(rcp, period, var) %>%
  summarise(mean_val = mean(mean_val, na.rm = T)) %>%
  filter(var == 'pump') %>%
  pivot_wider(id_cols = rcp, names_from = period, values_from = mean_val) %>%
  mutate(pct_change = late/hist)

