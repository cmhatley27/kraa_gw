# select well and load data -----------------------------------------------
library(tidyverse)
source('scripts/functions/utilities.R')
source('scripts/functions/theme.R')
source('scripts/functions/rch_models.R')

save <- T
save_name <- 'summary'

well_sel <- 'dg02'#c('rl02', 'wb01', 'sn01', 'sn02', 'jf01', 'dg01', 'dg02')
model_name <-   rep(c('flex_nopump', 'flex_nopump_river',
                      'flex_lump2', 'flex_lump2_river',
                      'flex_lump4', 'flex_lump4_river',
                      'flex_ind2', 'flex_ind2_river',
                      'flex_ind4', 'flex_ind4_river'),
                    each = length(well_sel))
  
#data paths
model_dir <- paste0('data/models/',well_sel,'/',model_name,'/')
input_dir <- paste0(model_dir,'in/')
output_dir <- paste0(model_dir,'out/')

# training set performance metrics ----
perf_files <- list.files(paste0(output_dir,'metrics/'), full.names = T)
train_perf <- read_csv(perf_files[str_detect(perf_files, 'full_cal')]) %>%
  mutate(metric = tolower(metric)) %>%
  pivot_wider(id_cols = c(well, model_name), names_from = metric, values_from = value) %>%
  rename_with(function(x) paste0(x,'_train'), c(r2, rmse, kge))

# testing set performance metrics ----
#get dates of calibration points
train_files <- list.files(paste0(output_dir,'train_series/'), full.names = T)
cal_dates <- lapply(train_files[str_detect(train_files, 'full_cal')],
                    read_csv, col_types = cols(Head_Calibration = 'd')) %>%
  lapply(., rename, date = 1, obs_cal = Head_Calibration) %>%
  lapply(., select, c(date, obs_cal, well, model_name)) %>%
  list_rbind(.) %>%
  filter(!is.na(obs_cal))
#calculate metrics
test_files <- list.files(paste0(output_dir,'test_series/'), full.names = T)
test_perf <- read_csv(test_files[str_detect(test_files, 'cv')]) %>%
  rename(date = 1, sim = Simulation) %>%
  right_join(cal_dates) %>%
  group_by(well, model_name) %>%
  summarise(kge_test = kge(sim, obs_cal),
            r2_test = r2(sim, obs_cal),
            rmse_test = rmse(sim, obs_cal))
  
# noise diagnostics ----
#noise mean
train_files <- list.files(paste0(output_dir,'train_series/'), full.names = T)
noise_ts <- lapply(train_files[str_detect(train_files, 'full_cal')],
                    read_csv, col_types = cols(Noise = 'd')) %>%
  lapply(., rename, date = 1, noise = Noise) %>%
  lapply(., select, c(date, noise, well, model_name)) %>%
  list_rbind(.) %>%
  filter(!is.na(noise))
noise_mean <- noise_ts %>%
  group_by(well, model_name) %>%
  summarise(noise_mean = round(mean(noise),3))
#noise autocorrelation
acf_files <- list.files(paste0(output_dir,'noise_acf/'), full.names = T)
noise_acf <- lapply(acf_files[str_detect(acf_files, 'full_cal')],
                    read_csv) %>%
  list_rbind(.) %>%
  mutate(sig_ac = abs(acf) > conf) %>%
  group_by(well, model_name) %>%
  summarise(noise_ac = case_when(
    sum(sig_ac) > 0 ~ Lags[sig_ac][1],
    sum(sig_ac) == 0 ~ 'none'
  ))

# recharge transfer function ----
tf_files <- list.files(paste0(output_dir,'transfer_functions/'), full.names = T)
rch_tf <- read_csv(tf_files[str_detect(tf_files, 'full_cal_rch_pulse')]) %>%
  rename(days = 1) %>%
  group_by(well, model_name) %>%
  mutate(gain = sum(recharge),
         cumrch = cumsum(recharge)) %>%
  summarise(rch_gain = gain[1],
            rch_y0 = recharge[1],
            rch_t50 = days[cumrch >= gain*0.5][1],
            rch_t95 = days[cumrch >= gain*0.95][1])

# irr transfer function ----
tf_files <- list.files(paste0(output_dir,'transfer_functions/'), full.names = T)
irr_tf <- read_csv(tf_files[str_detect(tf_files, 'full_cal_irr_pulse')]) %>%
  rename(days = 1) %>%
  group_by(well, model_name) %>%
  mutate(gain = sum(irr),
         cumirr = cumsum(irr)) %>%
  summarise(irr_gain = gain[1],
            irr_t50 = days[cumirr <= gain*0.5][1],
            irr_t95 = days[cumirr <= gain*0.95][1])


# river stage transfer function ----
tf_files <- list.files(paste0(output_dir,'transfer_functions/'), full.names = T)
stage_tf <- read_csv(tf_files[str_detect(tf_files, 'full_cal_stage_pulse')]) %>%
  rename(days = 1) %>%
  group_by(well, model_name) %>%
  mutate(gain = sum(stage),
         cumstage = cumsum(stage),
         gain999 = .999*gain) %>%
  summarise(stage_gain = gain[1],
            stage_y0 = stage[1],
            stage_t50 = days[cumstage >= gain*0.5][1],
            stage_t95 = days[cumstage >= gain*0.95][1])

# driver r2 with simulated values ----
#function to add up contributions from individual wells where applicable
irr_adder <- function(x){
  if(any(str_detect(colnames(x), '^\\d'))){
    x <- mutate(x, irr = rowSums(select(x, matches('^\\d'))))
  } else {x<-x}
  return(x)
}
train_files <- list.files(paste0(output_dir,'train_series/'), full.names = T)
driver_r2 <- lapply(train_files[str_detect(train_files, 'full_cal')],
             read_csv) %>%
  lapply(., rename, date = 1, sim = Simulation, rch = recharge) %>%
  lapply(., mutate, sim = sim-step) %>%
  lapply(., irr_adder) %>%
  lapply(., select, any_of(c('date', 'sim', 'rch', 'irr', 'stage', 'well', 'model_name')))
#function to calculate r2s for different time aggregations
driver_r2inator <- function(x, t = 'd'){
  dat <- x %>%
    {if(t == 'd') lapply(., group_by, well, model_name, date) else .} %>%
    {if(t == 'm') lapply(., group_by, well, model_name, year = year(date), month = month(date)) else .} %>%
    {if(t == 's') lapply(., group_by, well, model_name, year = year(date), month = month(round_date(date, 'season'))) else .} %>%
    {if(t == 'y') lapply(., group_by, well, model_name, year = year(date)) else .} %>%
    lapply(., summarise, across(any_of(c('sim', 'rch', 'irr', 'stage')), mean)) %>%
    lapply(., group_by, well, model_name) %>%
    lapply(., summarise, across(any_of(c('rch', 'irr', 'stage')), ~cor(.x, sim)^2, .names = paste0('{.col}_r2_',t))) %>%
    lapply(., pivot_longer, !c(well, model_name), names_to = 'driver', values_to = 'r2') %>%
    list_rbind(.) %>%
    pivot_wider(id_cols = c(well, model_name), names_from = driver, values_from = r2)
  return(dat)
}
driver_r2_daily <- driver_r2inator(driver_r2, t='d')
driver_r2_monthly <- driver_r2inator(driver_r2, t='m')
driver_r2_seasonal <- driver_r2inator(driver_r2, t='s')
driver_r2_yearly <- driver_r2inator(driver_r2, t='y')

# recharge estimate and water balance error ----
#load input series and parameters
precip <- read_csv(paste0(input_dir,'precip.csv'))
et <- read_csv(paste0(input_dir,'et.csv'))
param_files <- list.files(paste0(output_dir,'params/'), full.names = T)
params <- read_csv(param_files[str_detect(param_files, 'full_cal')]) %>%
  select(param = 1, value = optimal, well, model_name)
#run recharge model using calibrated parameters
smodel_output <- tibble()
for(w in 1:length(well_sel)){
  for(m in 1:length(model_name)){
    well_i = well_sel[w]
    model_i = model_name[m]
    
    smodel_output_i = smodel(
      date = subset(precip, well == well_i & model_name == model_i)$date,
      p = subset(precip, well == well_i & model_name == model_i)$precip,
      e = subset(et, well == well_i & model_name == model_i)$et,
      gam = subset(params, param == 'recharge_gamma' & well == well_i & model_name == model_i)$value,
      ks = subset(params, param == 'recharge_ks' & well == well_i & model_name == model_i)$value,
      srmax = subset(params, param == 'recharge_srmax' & well == well_i & model_name == model_i)$value
    ) %>%
      mutate(well = well_i,
             model_name = model_i)
    smodel_output <- rbind(smodel_output, smodel_output_i)
  }
}
#summarize recharge and water balance error
smodel_summary <- smodel_output %>%
  group_by(well, model_name) %>%
  summarise(rch_ratio = sum(r)/sum(p),
            bal_error = sum(p-e-r-q)/sum(p))


# join everything together ----
chain_join <- function(x){
  df <- x[[1]]
  for(i in 2:length(x)){
    df <- left_join(df, x[[i]])
  }
  return(df)
}
summary <- chain_join(list(train_perf,
                           test_perf,
                           noise_mean,
                           noise_acf,
                           rch_tf,
                           irr_tf,
                           stage_tf,
                           driver_r2_daily,
                           driver_r2_monthly,
                           driver_r2_seasonal,
                           driver_r2_yearly,
                           smodel_summary))
if(save == T) write_csv(summary, paste0('data/models/',save_name,'.csv'))