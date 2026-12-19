# data --------------------------------------------------------------------
library(tidyverse)
source('scripts/functions/utilities.R')
source('scripts/functions/theme.R')

well_sel <- 'dg01'
model_name <- 'flex_irr_lump4_bau'
metric_sel <- 'r2'

save <- F

model_dir <- paste0('data/models/',well_sel,'/',model_name,'/')
input_dir <- paste0(model_dir,'in/')
output_dir <- paste0(model_dir,'out/')

precip <- read_csv(paste0(input_dir,'precip.csv'))
et <- read_csv(paste0(input_dir,'et.csv'))
pump <- read_csv(paste0(input_dir,'pump.csv'))
gwl <- read_csv(paste0(input_dir,'gwl.csv'))

train_files <- list.files(paste0(output_dir,'train_series/'), full.names = T)
ts <- read_csv(train_files[length(train_files)], col_types = cols(Head_Calibration = 'd')) %>%
  rename(date = 1) %>%
  select(date, sim = Simulation, obs_cal = Head_Calibration, step, rch = recharge, irr, rmodel_r, model_name) %>%
  left_join(gwl) %>%
  rename(obs_all = gwl)

tf_files <- list.files(paste0(output_dir,'transfer_functions/'), full.names = T)
rch_tf <- read_csv(tail(tf_files[str_detect(tf_files, 'rch_pulse')], 1)) %>%
  rename(days = 1)
irr_tf <- read_csv(tail(tf_files[str_detect(tf_files, 'irr_pulse')], 1)) %>%
  rename(days = 1)

param_files <- list.files(paste0(output_dir,'params/'), full.names = T)
params <- read_csv(param_files[length(param_files)]) %>%
  select(param = 1, value = optimal)

perf_files <- list.files(paste0(output_dir,'metrics/'), full.names = T)
train_perf <- read_csv(perf_files[length(perf_files)]) %>%
  mutate(metric = tolower(metric),
         set = 'train') %>%
  select(metric, value, set)

test_files <- list.files(paste0(output_dir,'test_series/'), full.names = T)
test_perf <- lapply(test_files[1:(length(test_files)-1)], read_csv) %>%
  list_rbind(.) %>%
  rename(date = 1) %>%
  select(date, sim = Simulation, model_name, train_set) %>%
  left_join(select(ts, date, obs_cal)) %>%
  summarise(kge = kge(sim, obs_cal),
            r2 = r2(sim, obs_cal),
            rmse = rmse(sim, obs_cal)) %>%
  pivot_longer(everything(), names_to = 'metric', values_to = 'value') %>%
  mutate(set = 'test') %>%
  select(metric, value, set)
perf <- rbind(train_perf, test_perf)


# input timeseries --------------------------------------------------------
precip_ts <- ggplot(precip, aes(x = date, y = precip)) +
  geom_line() +
  xlab(NULL) +
  ylab('Precip [mm]') +
  theme(text = element_text(size = 16))
precip_ts
# ggsave('figures/methods_flowchart/precip.png', height = 2, width = 3.5, units = 'in')

et_ts <- ggplot(et, aes(x = date, y = et)) +
  geom_line() +
  xlab(NULL) +
  ylab('ET [mm]') +
  theme(text = element_text(size = 16))
et_ts
# ggsave('figures/methods_flowchart/et.png', height = 2, width = 3.5, units = 'in')

pump_ts <- ggplot(filter(pump, year(date) >= 1984), aes(x = date, y = pump)) +
  geom_line(color = 'forestgreen') +
  xlab(NULL) +
  ylab('Irrigation [af]') +
  ylab(NULL) +
  ggtitle('Irrigation [af]') +
  theme(text = element_text(size = 14))
pump_ts
ggsave('figures/methods_flowchart/pump.png', height = 2, width = 3.5, units = 'in')


# recharge details --------------------------------------------------------
smodel <- function(date, p, e, gam, ks, srmax){
  s0 = double(length(date))
  r = double(length(date))
  s = double(length(date))
  
  for(i in 1:length(date)){
    if(i == 1) s0[i] = srmax*0.5 else s0[i] = s[i-1]
    r[i] = ks*((s0[i]/srmax)^gam)
    s[i] = max((s0[i] + p[i] - e[i] - r[i]), 0) 
  }
  out <- tibble(date, s0, p, e, r, s) %>% mutate(r_lin = p-e)
  return(out)
}

gam = params$value[params$param == 'recharge_gamma']
ks = params$value[params$param == 'recharge_ks']
srmax = params$value[params$param == 'recharge_srmax']

model_output <- smodel(precip$date, precip$precip, et$et, gam, ks, srmax) %>%
  left_join(gwl)

annual_rch <- group_by(model_output, year = year(date)) %>%
  summarise(r = sum(r))
print(paste0('Mean Annual Recharge: ',mean(annual_rch$r)))

sm_plot <- ggplot(subset(model_output),
                  aes(x = date, y = s/srmax)) +
  geom_hline(yintercept = 0) +
  geom_line(color = 'red') +
  geom_col(aes(y = p/max(p)), alpha = 0.2) +
  ylim(c(0,1.15)) +
  scale_x_date(name = NULL) +
  ylab('Soil Moisture [%]')
sm_plot

sm_rch_relationship <- ggplot(subset(model_output),
                              aes(x = s/srmax, y = ks*(s/srmax)^gam)) +
  geom_line(color = 'black') +
  scale_x_continuous(name = 'Soil Moisture [%]', limits = c(0,1.15)) +
  ylab('Recharge [mm]')
sm_rch_relationship


rch_plot <- ggplot(subset(ts),
                   aes(x = date, y = -1*rmodel_r)) +
  geom_hline(yintercept = 0) +
  geom_line(color = 'blue') +
  # geom_col(aes(y = p), alpha = 0.2) +
  scale_x_date(name = NULL) +
  ylab('Recharge [mm]') +
  ylab(NULL) +
  ggtitle('Recharge [mm]') +
  theme(text = element_text(size = 14))
rch_plot
ggsave('figures/methods_flowchart/rch.png', height = 2, width = 3.5, units = 'in')


# transfer functions ------------------------------------------------------
rch_pulse <- ggplot(rch_tf, aes(x = days, y = recharge*1000)) +
  geom_line() +
  xlim(c(0,365*3)) +
  xlab('Days') +
  ylab('Rch. Impact [mm]') +
  ylab(NULL) +
  ggtitle('Rch. TF [mm]') +
  theme(text = element_text(size = 14))
rch_pulse
ggsave('figures/methods_flowchart/rch_tf.png', height = 2, width = 2, units = 'in')

irr_pulse <- ggplot(irr_tf, aes(x = days, y = irr*29.57641)) +
geom_line() +
  xlim(c(0,365*3)) +
  xlab('Days') +
  ylab('Irrigation Contribution [m]') +
  ylab(NULL) +
  ggtitle('Irr. TF [mm]') +
  scale_y_continuous(breaks = c(0,-1)) +
  theme(text = element_text(size = 14))
irr_pulse
ggsave('figures/methods_flowchart/irr_tf.png', height = 2, width = 2, units = 'in')

# output timeseries -------------------------------------------------------
ts_rearrange <- arrange(ts, !is.na(obs_cal)) #rearrange output time series so that calibrated points plot on top of uncalibrated points
sim_obs <- ggplot(ts_rearrange, aes(x = date)) +
  geom_point(aes(y = obs_cal, color = !is.na(obs_cal))) +
  scale_color_manual(limits = c(F,T), values = c('grey80', 'black'), guide = 'none') +
  geom_line(aes(y = sim), color = 'red') +
  ylab('Groundwater Level [m]') +
  ylab(NULL) +
  scale_y_continuous(breaks = c(297,299)) +
  ggtitle('Groundwater Level [m]') +
  theme(text = element_text(size = 14)) +
  xlab(NULL)
sim_obs
ggsave('figures/methods_flowchart/sim_obs.png', height = 2, width = 3.5, units = 'in')

rch <- ggplot(ts, aes(x = date, y = rch)) +
  geom_line(color = 'blue') +
  # ylab('Recharge Contribution [m]') +
  ylab(NULL) +
  ggtitle('Recharge Impact [m]') +
  theme(text = element_text(size = 14)) +
  xlab(NULL)
rch
ggsave('figures/methods_flowchart/rch_impact.png', height = 2, width = 3.5, units = 'in')

irr <- ggplot(ts, aes(x = date, y = irr)) +
  geom_line(color = 'forestgreen') +
  # ylab('Irrigation Contribution [m]') +
  ylab(NULL) +
  ggtitle('Irrigation Impact [m]') +
  theme(text = element_text(size = 14)) +
  scale_y_continuous(breaks = c(0,-1)) +
  xlab(NULL)
irr
ggsave('figures/methods_flowchart/irr_impact.png', height = 2, width = 3.5, units = 'in')

# model performance -----------------------------------------------------
perf_plot <- ggplot(subset(perf, metric == metric_sel), 
                    aes(x = value, y = set, fill = set)) +
  geom_col(color = 'black') +
  scale_y_discrete(name = NULL,
                   limits = c('test', 'train'), labels = c('Test', 'Train')) +
  scale_fill_discrete(name = NULL, guide = NULL,
                      limits = c('train', 'test'), labels = c('Train', 'Test')) +
  scale_x_continuous(name = toupper(metric_sel), limits = c(0,1)) +
  theme(text = element_text(size = 14))
perf_plot
# ggsave('figures/methods_flowchart/perf.png', height = 1, width = 5, units = 'in')


# climate-irr relationship ------------------------------------------------
hist_pumping <- read_csv('data/pumping/wimas/annual.csv') %>%
  filter(use == 'IRR', year >= 1981)

climate_radius <- 2

hist_precip <- read_csv('data/climate/gridmet/precip.csv')
hist_eta <- read_csv('data/climate/gridmet/eta_kc.csv')
hist_eto <- read_csv('data/climate/gridmet/eto.csv')
hist_climate <- left_join(hist_precip, hist_eta) %>%
  left_join(hist_eto) %>%
  filter(radius == climate_radius) %>%
  # filter(month(date) %in% 4:9) %>%
  mutate(eta_bal = precip-eta,
         eto_bal = eto-precip,
         et_dif = eto - eta) %>%
  group_by(well, year = year(date)) %>%
  summarise(across(c(eta_bal, eto_bal, et_dif, precip, eta, eto), sum))
hist <- left_join(hist_pumping, hist_climate)

hist_lms <- hist %>%
  group_by(well, radius) %>%
  summarise(slp = lm(amt~eta_bal)$coefficients[2],
            int = lm(amt~eta_bal)$coefficients[1],
            r2 = summary(lm(amt~eta_bal))$r.squared)
summary(hist_lms$r2[hist_lms$radius == 4 & hist_lms$well == well_sel])

ggplot(subset(hist, well == well_sel & radius == 4), aes(x = eta_bal, y = amt)) +
  geom_smooth(method = 'lm', se = F, color = 'black', lty = 'dashed') +
  geom_point() +
  facet_wrap(vars(radius), scales = 'free') +
  xlab('Water Balance (P-ET) [mm]') +
  scale_x_continuous(breaks = seq(-300,600,by=300)) +
  ylab('Irrigation [acre-ft]') +
  theme(legend.position = 'none',
        strip.text = element_blank(),
        text = element_text(size = 16))
ggsave('figures/methods_flowchart/irr_projections.png', height = 3, width = 3.5, units = 'in')
