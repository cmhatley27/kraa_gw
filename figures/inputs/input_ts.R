library(tidyverse)
source('scripts/functions/utilities.R')
source('scripts/functions/theme.R')

well_sel <- 'dg01'
model_name <- 'flex_lump4'
metric_sel <- 'r2'

save <- F

model_dir <- paste0('data/models/',well_sel,'/',model_name,'/')
input_dir <- paste0(model_dir,'in/')
output_dir <- paste0(model_dir,'out/')

precip <- read_csv(paste0(input_dir,'precip.csv'))
et <- read_csv(paste0(input_dir,'et.csv'))
pump <- read_csv(paste0(input_dir,'pump.csv'))
gwl <- read_csv(paste0(input_dir,'gwl.csv'))

ggplot(precip, aes(x = date, y = precip)) +
  geom_col(color = 'steelblue') +
  ylab('Precip [mm]') +
  xlab(NULL)
ggsave(paste0('figures/inputs/',well_sel,'/',model_name,'/','precip.png'),
       height = 1.5, width = 3, units = 'in')

ggplot(et, aes(x = date, y = et)) +
  geom_line(color = 'red') +
  ylab('ETa [mm]') +
  xlab(NULL)
ggsave(paste0('figures/inputs/',well_sel,'/',model_name,'/','et.png'),
       height = 1.5, width = 3, units = 'in')

ggplot(pump, aes(x = date, y = pump)) +
  geom_line(color = 'forestgreen') +
  ylab('Pumping') +
  xlab(NULL)
