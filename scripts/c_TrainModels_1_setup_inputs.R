library(tidyverse)

# wells <- c(
#   'rl01', 'rl02', 'wb01', 'pt02', 'pt01', 'wb02', 'sn01', 'sn02',
#   'jf01', 'jf02', 'dg03', 'dg01', 'gems', 'dg02', 'lv01', 'wy01'
# )
wells <- c('rl02', 'wb01', 'sn01', 'dg01', 'jf01')
# wells <- 'dg01'

for(w in 1:length(wells)){
  well_sel <- wells[w]
  
  # choose settings and prep model folder
  model_name <- 'flex_irr_lump4'
  
  start_date <- ymd('1981-01-01')
  end_date <- ymd('2025-12-31')
  
  #recharge settings
  rch_model <- 'flex_irr' #linear or flex or pet or twos or flex_alpha or flex_if
  rch_function <- 'exponential' #exponential, gamma, or fourparam
  runoff <- NA #NA, linear, or nonlinear. only works with flex_alpha rch model
  gw_uptake <- F #correct water balance error with gw uptake of unaccounted ET
  et_source <- 'eta'
  climate_radius <- 2
  
  #pumping settings
  pumping_source <- 'wimas' #wimas or NA
  pumping_radius <- 4
  pumping_ag <- 'lumped' #lumped or ind
  pumping_disag <- 'even' #even or dist
  pumping_unit <- 'mm' #af or mm
  
  #river stage settings
  river_gage <- NA #NA for no river stage, anything else to include stage
  if(!is.na(river_gage)){
  river_gage <- case_when(
    well_sel %in% c('rl01', 'rl02', 'wb01', 'pt02', 'pt01', 'wb02', 'sn01', 'sn02') ~ 'Wamego',
    well_sel %in% c('jf01', 'jf02', 'dg03', 'dg01', 'gems', 'dg02', 'lv01', 'wy01') ~ 'Lecompton')
  }

  
  #projection settings
  projections <- F
  pumping_scenario <- 'exp'
  
  #misc settings
  warmup <- T #include 3 year warmup period prior to calibration?
  period_correction <- 'none' #none, mean_center, or step
  eval_method <- 'blocked_cv' #sliding_window, growing_window, blocked_cv, or none
  return_flows <- F #model irrigation application as additional 'precip'
  
  
  #create directories for model inputs and outputs
  model_dir <- paste0('data/models/',well_sel,'/',model_name,'/')
  input_dir <- paste0(model_dir,'in/')
  output_dir <- paste0(model_dir,'out/')
  output_metrics_dir <- paste0(output_dir,'metrics/')
  output_noise_acf_dir <- paste0(output_dir,'noise_acf/')
  output_params_dir <- paste0(output_dir,'params/')
  output_train_dir <- paste0(output_dir,'train_series/')
  output_test_dir <- paste0(output_dir,'test_series/')
  output_tf_dir <- paste0(output_dir,'transfer_functions/')
  output_proj_dir <- paste0(output_dir,'projections/')
  output_hist_proj_dir <- paste0(output_dir,'hist_projections/')
  dirs = list(model_dir, input_dir, output_dir, 
              output_metrics_dir, output_noise_acf_dir, output_params_dir, 
              output_train_dir, output_test_dir, output_tf_dir,
              output_proj_dir, output_hist_proj_dir)
  for(i in 1:length(dirs)){
    dir = dirs[[i]]
    if(!dir.exists(dir)) dir.create(dir, recursive = T)
  }
  
  #save settings as csv
  input_settings <- tibble(setting = c('well', 'model_name', 'start_date', 'end_date', 'warmup', 'eval_method',
                                       'rch_model', 'rch_function', 'runoff', 'gw_uptake', 'et_source',
                                       'climate_radius', 
                                       'period_correction',
                                       'pumping_source', 'pumping_radius', 'pumping_ag', 'pumping_disag', 'pumping_unit',
                                       'river_gage',
                                       'projections', 'pumping_scenario'),
                           value = c(well_sel, model_name, start_date, end_date, warmup, eval_method,
                                     rch_model, rch_function, runoff, gw_uptake, et_source,
                                     climate_radius, 
                                     period_correction,
                                     pumping_source, pumping_radius, pumping_ag, pumping_disag, pumping_unit,
                                     river_gage,
                                     projections, pumping_scenario))
  write_csv(input_settings, paste0(model_dir, 'input_settings.csv'))
  
  
  # filter and load in inputs
  gwl_fp <- paste0('data/wells/clean/daily/',well_sel,'.csv')
  if(period_correction == 'mean_center') gwl_fp <- paste0('data/wells/clean/daily_mean_center/',well_sel,'.csv')
  gwl <- read_csv(gwl_fp) %>%
    select(date, gwl, well) %>%
    mutate(model_name = model_name) %>%
    filter(date >= start_date & date <= end_date)
  write_csv(gwl, paste0(input_dir, 'gwl.csv'))
  
  precip <- read_csv('data/climate/gridmet/precip.csv') %>%
    filter(well == well_sel & radius == climate_radius) %>%
    select(date, precip, well) %>%
    mutate(model_name = model_name) %>%
    filter(date >= start_date & date <= end_date)
  write_csv(precip, paste0(input_dir, 'precip.csv')) 
  
  if(et_source == 'eto'){
    et <- read_csv('data/climate/gridmet/eto.csv') %>%
      filter(well == well_sel & radius == climate_radius) %>%
      select(date, et = eto, well) %>%
      mutate(model_name = model_name) %>%
      filter(date >= start_date & date <= end_date)
  } else {
    et <- read_csv('data/climate/gridmet/eta_kc.csv') %>%
      filter(well == well_sel & radius == climate_radius) %>%
      select(date, et = eta, well) %>%
      mutate(model_name = model_name) %>%
      filter(date >= start_date & date <= end_date)
  }
  write_csv(et, paste0(input_dir, 'et.csv')) 
  
  pump <- read_csv(paste0('data/pumping/wimas/daily_',pumping_disag,'_lumped.csv')) %>%
    filter(well == well_sel & radius == pumping_radius) %>%
    mutate(model_name = model_name) %>%
    filter(date >= start_date & date <= end_date)
  if(pumping_unit == 'mm'){
    pump$pump <- pump$mm
  } else {
    pump$pump <- pump$amt}
  pump <- select(pump, date, pump, well, model_name)
 
  write_csv(pump, paste0(input_dir, 'pump.csv')) 
  
  if(pumping_ag == 'ind'){
    pump_ind <- read_csv(paste0('data/pumping/wimas/daily_',pumping_disag,'_ind.csv')) %>%
      filter(well == well_sel & dist <= pumping_radius*1000)
    pump_ts <- pivot_wider(pump_ind, id_cols = date, names_from = pdiv_id, values_from = amt) %>%
      mutate(across(!date, ~ifelse(is.na(.x),0,.x))) %>%
      arrange(date)
    pump_dist <- select(pump_ind, pdiv_id, dist) %>%
      filter(!duplicated(.))
    write_csv(pump_ts, paste0(input_dir, 'pump_ts.csv')) 
    write_csv(pump_dist, paste0(input_dir, 'pump_dist.csv'))
    rm(pump_ind)
  }
  
  if(!is.na(river_gage)){
    stage <- read_csv(paste0('data/river/gages/clean/stage_adj/',river_gage,'.csv')) %>%
      select(date, stage) %>%
      filter(date >= start_date & date <= end_date)
    write_csv(stage, paste0(input_dir, 'stage.csv'))
  }
  
  if(return_flows == T){
    # r=climate_radius
    # conv_factor <- 1233.48/(pi*((1000*r)^2))*1000
    pump_mm <- pump %>%
      mutate(mm = pump)#convert acre-feet to mm
    precip_returns <- precip %>%
      mutate(precip = precip+pump_mm$mm)
    write_csv(precip_returns, paste0(input_dir, 'precip.csv')) 
  }
  
  # define calibration/validation sets
  #resample observation series so that each evaluation fold has a similar number of
  #observations to calibrate on
  resample_freq <- '30 days'
  date_resample <- data.frame(date_resample = seq.Date(start_date, end_date, by = resample_freq))
  gwl_resample <- left_join(date_resample, gwl, by = join_by(closest(date_resample <= date))) %>%
    select(date, gwl = gwl) %>%
    filter(date != lag(date, default = start_date))
  if(warmup == T){
    gwl_resample <- filter(gwl_resample, date >= ymd('1984-01-01'))
  }
  
  if(eval_method == 'none'){
    eval_dates <- data.frame(
      start_date = gwl$date[1],
      end_date = gwl$date[length(gwl$date)]
    )
    write_csv(eval_dates, paste0(model_dir, 'eval_settings.csv'))
  }
  
  if(eval_method == 'sliding_window'){
    n_splits <- 5
    
    total_n <- nrow(gwl_resample)
    fold_n <- round(0.7*total_n)
    fold_train_n <- round(0.6*total_n)
    fold_test_n <- round(0.1*total_n)
    
    split_points <- round(seq(from = fold_train_n, to = total_n-fold_test_n, length.out = n_splits))
    eval_dates <- data.frame(
      split_date = gwl_resample$date[split_points],
      start_date = gwl_resample$date[split_points - fold_train_n + 1],
      end_date = gwl_resample$date[split_points + fold_test_n]
    )
    #add in final calibration period that includes everything
    eval_dates[n_splits+1,] <- c(gwl_resample$date[length(gwl_resample$date)], gwl_resample$date[1], gwl_resample$date[length(gwl_resample$date)])
    
    write_csv(eval_dates, paste0(model_dir, 'eval_settings.csv'))
    
    ggplot(gwl, aes(x = date, y = gwl)) + geom_point() +
      geom_vline(xintercept = eval_dates$split_date, color = 'red')
  }
  
  if(eval_method == 'blocked_cv'){
    n_blocks <- 5
    
    split_points <- round(seq(from = 1, to = nrow(gwl_resample), length.out = n_blocks+1))
    eval_dates <- data.frame(
      holdout_start = gwl_resample$date[split_points[1:(n_blocks)]],
      holdout_end = gwl_resample$date[split_points[2:(n_blocks+1)]]
    )
    eval_dates$holdout_start[1] <- gwl_resample$date[1]
    eval_dates$holdout_end[n_blocks] <- gwl$date[nrow(gwl)]
    #add in final calibration period that includes everything
    eval_dates[n_blocks+1,] <- c(gwl_resample$date[length(gwl_resample$date)],gwl_resample$date[length(gwl_resample$date)])
    
    write_csv(eval_dates, paste0(model_dir, 'eval_settings.csv'))
    
    ggplot(gwl, aes(x = date, y = gwl)) + geom_point() +
      geom_vline(xintercept = eval_dates$holdout_start, color = 'red')
  }
  
  if(eval_method == 'growing_window'){
    n_evals <- 5 
    
    split_points <- round(seq(from = 1, to = nrow(gwl_resample), length.out = n_evals+2))
    eval_dates <- data.frame(
      split_date = gwl_resample$date[split_points[2:(n_evals+1)]],
      end_date = gwl_resample$date[split_points[3:(n_evals+2)]]
    )
    #add in final calibration period that includes everything
    eval_dates[n_evals+1,] <- c(gwl_resample$date[length(gwl_resample$date)],gwl_resample$date[length(gwl_resample$date)])
    
    write_csv(eval_dates, paste0(model_dir, 'eval_settings.csv'))
    
    ggplot(gwl, aes(x = date, y = gwl)) + geom_point() +
      geom_vline(xintercept = eval_dates$split_date, color = 'red')
  }
  
  # set up projection time series
  if(projections){
    proj_dirs <- list.dirs('data/climate/maca', recursive = F)
    
    for(i in 1:length(proj_dirs)){
      proj_dir <- proj_dirs[i]
      climate_scenario <- word(proj_dir, -1, sep = '/')
      
      input_proj_dir <- paste0(input_dir,'projections/',climate_scenario,'/')
      if(!dir.exists(input_proj_dir)) dir.create(input_proj_dir, recursive = T)
      hist_input_proj_dir <- paste0(input_proj_dir,'hist/')
      if(!dir.exists(hist_input_proj_dir)) dir.create(hist_input_proj_dir, recursive = T)
      
      proj_precip <- read_csv(paste0(proj_dir,'/precip.csv')) %>%
        filter(well == well_sel & radius == climate_radius) %>%
        select(date, precip, well) %>%
        mutate(model_name = model_name)
      
      hist_proj_precip <- filter(proj_precip, date <= end_date)
      write_csv(hist_proj_precip, paste0(hist_input_proj_dir, 'precip.csv'))
      
      proj_precip <- rbind(precip, filter(proj_precip, date > end_date))
      write_csv(proj_precip, paste0(input_proj_dir, 'precip.csv')) 
      
      if(et_source == 'eto'){
        proj_et <- read_csv(paste0(proj_dir,'/eto.csv')) %>%
          filter(well == well_sel & radius == climate_radius) %>%
          select(date, et = eto, well) %>%
          mutate(model_name = model_name)
      } else{
        proj_et <- read_csv(paste0(proj_dir,'/eta_kc.csv')) %>%
          filter(well == well_sel & radius == climate_radius) %>%
          select(date, et = eta, well) %>%
          mutate(model_name = model_name)
      }
      
      hist_proj_et <- filter(proj_et, date <= end_date)
      write_csv(hist_proj_et, paste0(hist_input_proj_dir, 'et.csv'))
      
      proj_et <- rbind(et, filter(proj_et, date > end_date))
      write_csv(proj_et, paste0(input_proj_dir, 'et.csv')) 
      
      proj_pump <- read_csv(paste0('data/pumping/projections/',climate_scenario,
                                   '/daily_',pumping_disag,'_',pumping_scenario,'.csv')) %>%
        filter(well == well_sel & radius == pumping_radius)
      if(pumping_unit == 'mm'){
        proj_pump$pump <- proj_pump$mm
      } else {
        proj_pump$pump <- proj_pump$amt}
      proj_pump <- proj_pump %>%
        select(date, pump, well) %>%
        mutate(model_name = model_name)
      
      hist_proj_pump <- filter(proj_pump, date <= end_date)
      write_csv(hist_proj_pump, paste0(hist_input_proj_dir, 'pump.csv'))
      
      proj_pump <- rbind(pump, filter(proj_pump, date > end_date))
      write_csv(proj_pump, paste0(input_proj_dir, 'pump.csv'))
    }
  }
  print(paste0('well ',w,'/',length(wells),' done!'))
}
