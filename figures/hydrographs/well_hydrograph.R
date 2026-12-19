# Load --------------------------------------------------------------------
library(tidyverse)
source('scripts/functions/theme.R')

wells <- map(list.files(file.path('data','wells','clean','daily'), full.names = T), read_csv) %>%
  list_rbind() %>%
  filter(date >= '1981-01-01') %>%
  mutate(well = factor(well, levels = c(
    'rl01', 'rl02', 'wb01', 'pt02', 'pt01', 'wb02', 'sn01', 'sn02',
    'jf01', 'jf02', 'dg03', 'dg01', 'gems', 'dg02', 'lv01', 'wy01'
  )))

# Select well and plot ----------------------------------------------------
well_sel <- 'sn01'
trim_value <- 200

plot_dat <- wells %>%
  filter(well == well_sel & gwl >= trim_value)

ggplot(plot_dat, aes(x = date, y = gwl)) +
  geom_point() +
  xlab('') +
  ylab('Elev.')

mean(plot_dat$gwl[plot_dat$type == 'index'], na.rm = T) - mean(plot_dat$gwl[plot_dat$type == 'prev'], na.rm = T)

# Save --------------------------------------------------------------------
ggsave(file.path('figures','hydrographs',paset0(well,'_hydrograph.png')),
       width = 6.5, height = 2, units = 'in')


# plot all wells ----------------------------------------------------------
ggplot(filter(wells), aes(x = date, y = gwl, color = type)) +
  geom_point(size = 0.6) +
  facet_wrap(vars(well), scales = 'free_y', ncol = 1) +
  xlab(NULL) +
  ylab(NULL) +
  scale_color_manual(values = c('red','blue'), labels = c('Index Well', 'Previous Well'), name = NULL) +
  theme(legend.position = 'bottom')

ggsave('./figures/hydrographs/all_wells2.png', height = 6, width = 12, units = 'in')



# wells subset ------------------------------------------------------------
wells_sel <- c('rl02', 'wb01', 'sn01', 'sn02', 'dg01')

ggplot(filter(wells, well %in% wells_sel, type == 'index'), aes(x = date, y = gwl)) +
  geom_point(size = 0.6) +
  facet_wrap(vars(well), scales = 'free_y', ncol = 1) +
  xlab(NULL) +
  ylab(NULL)

ggsave('./figures/hydrographs/wells_subset.png', height = 7, width = 4, units = 'in')
