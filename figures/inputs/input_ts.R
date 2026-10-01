library(tidyverse)
source('scripts/functions/utilities.R')
source('scripts/functions/theme.R')

well_sel <- 'rl02'
model_name <- 'warmup_step'
metric_sel <- 'kge'

save <- F

model_dir <- paste0('data/models/',well_sel,'/',model_name,'/')
input_dir <- paste0(model_dir,'in/')
output_dir <- paste0(model_dir,'out/')

precip <- read_csv(paste0(input_dir,'precip.csv'))
et <- read_csv(paste0(input_dir,'et.csv'))
pump <- read_csv(paste0(input_dir,'pump.csv'))
gwl <- read_csv(paste0(input_dir,'gwl.csv'))