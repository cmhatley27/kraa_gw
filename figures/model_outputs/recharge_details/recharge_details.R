# select well and load data -----------------------------------------------
library(tidyverse)
source('scripts/functions/utilities.R')
source('scripts/functions/theme.R')
source('scripts/functions/rch_models.R')

well_sel <- 'dg01'
model_name <- 'flex_lump4'
year_sel <- 2018:2025

save <- F

model_dir <- paste0('data/models/',well_sel,'/',model_name,'/')
input_dir <- paste0(model_dir,'in/')
output_dir <- paste0(model_dir,'out/')
settings <- read_csv(paste0(model_dir, 'input_settings.csv'))
recharge_tf <- settings$value[settings$setting == 'rch_function']

precip <- read_csv(paste0(input_dir,'precip.csv'))
et <- read_csv(paste0(input_dir,'et.csv'))
gwl <- read_csv(paste0(input_dir,'gwl.csv'))

sim_files <- list.files(paste0(output_dir,'train_series/'), full.names = T)
sim <- read_csv(sim_files[length(sim_files)]) %>%
  select(date = 1, well, model_name, sim = Simulation)

param_files <- list.files(paste0(output_dir,'params/'), full.names = T)
params <- read_csv(param_files[length(param_files)]) %>%
  rename(param = 1)


# gwl plot ----------------------------------------------------------------
gwl_dat <- left_join(sim, gwl)
gwl_plot <- ggplot(subset(gwl_dat, year(date) %in% year_sel), aes(x = date, y = gwl)) +
  geom_line() +
  geom_line(aes(y = sim), color = 'red') +
  scale_x_date(name = NULL) +
  ylab('Groundwater Level')
gwl_plot

# recharge model ----------------------------------------------------------
gam = params$optimal[params$param == 'recharge_gamma']
ks = params$optimal[params$param == 'recharge_ks']
srmax = params$optimal[params$param == 'recharge_srmax']
if('recharge_alpha' %in% params$param){
  alpha = params$optimal[params$param == 'recharge_alpha']
  model_output <- smodel(precip$date, precip$precip, et$et, gam, ks, srmax, alpha, bal_correct = T)
} else{
  model_output <- smodel(precip$date, precip$precip, et$et, gam, ks, srmax, bal_correct = F)
}
model_output <- model_output %>%
  left_join(gwl)

annual_rch <- group_by(model_output, year = year(date)) %>%
  summarise(r = sum(r))
print(paste0('Mean Annual Recharge: ',mean(annual_rch$r)))
print(paste0('Selected Annual Recharge: ',annual_rch$r[annual_rch$year %in% year_sel]))

sm_plot <- ggplot(subset(model_output, year(date) %in% year_sel),
                  aes(x = date, y = s)) +
  geom_hline(yintercept = 0) +
  geom_line(color = 'red') +
  geom_col(aes(y = p/max(p)), alpha = 0.2) +
  # ylim(c(0,1)) +
  scale_x_date(name = NULL) +
  ylab('Soil Moisture [mm]')
sm_plot

sm_rch_relationship <- ggplot(subset(model_output, year(date) %in% year_sel),
                              aes(y = ks*(s/srmax)^gam, x = s)) +
  geom_line(color = 'black') +
  xlab('Soil Moisture [mm]') +
  # scale_y_continuous(name = 'Soil Moisture [%]', limits = c(0,1)) +
  ylab('Recharge [mm]')
sm_rch_relationship
ggsave(paste0('figures/model_outputs/recharge_details/',well_sel,'_',model_name,'_function.png'),
       height = 2, width = 2.5, units= 'in')


rch_plot <- ggplot(subset(model_output, year(date) %in% year_sel),
                   aes(x = date, y = r)) +
  geom_hline(yintercept = 0) +
  geom_line(color = 'blue') +
  geom_col(aes(y = p), alpha = 0.2) +
  scale_x_date(name = NULL) +
  ylab('Recharge [mm]')
rch_plot

# convolutions ------------------------------------------------------------
ef <- function(x,A,a) (A/a)*(exp(-x/a))
gamf <- function(x,A,n,a) A*(x^(n-1))*exp(-x/a)/((a^n)*gamma(n))

rch_A = params$optimal[params$param == 'recharge_A']
rch_a = params$optimal[params$param == 'recharge_a']
rch_n = params$optimal[params$param == 'recharge_n']

if(recharge_tf == 'exponential') rch_tf <- ef(seq(1, nrow(model_output)), rch_A, rch_a)
if(recharge_tf == 'gamma') rch_tf <- gamf(seq(1, nrow(model_output)), rch_A, rch_n, rch_a)

rch_conv <- convolve(model_output$r, rev(rch_tf), type = 'open')[1:length(rch_tf)]

tf_plot <- tibble(x = seq(1,length(rch_tf)), y = rch_tf) %>%
  ggplot(., aes(x,y)) +
    geom_line() +
    scale_x_continuous(name = 'Days', limits = c(0, 365*5)) +
    ylab('GW Rise [m]')
tf_plot

conv_plot <- tibble(date = precip$date, r = rch_conv) %>%
  filter(year(date) %in% year_sel) %>%
  ggplot(., aes(x = date, y = r)) +
    geom_line() +
    scale_x_date(name = NULL) +
    ylab('GW Rise [m]')
conv_plot

# combine -----------------------------------------------------------------
library(patchwork)

(sm_plot + sm_rch_relationship + rch_plot) /
(tf_plot + conv_plot + gwl_plot)

if(save == T){
ggsave(paste0('figures/model_outputs/recharge_details/',well_sel,'_',model_name,'.png'),
       height = 6, width = 9)
}

