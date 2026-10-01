# select well and load data -----------------------------------------------
library(tidyverse)
source('scripts/functions/utilities.R')
source('scripts/functions/theme.R')
source('scripts/functions/rch_models.R')

wells_sel <- rep(c('dg01'),2)
model_names <- c('flex', 'flex_river')

dat <- tibble()
for(i in 1:length(wells_sel)){
  well_sel <- wells_sel[i]
  model_name <- model_names[i]
  
  model_dir <- paste0('data/models/',well_sel,'/',model_name,'/')
  input_dir <- paste0(model_dir,'in/')
  output_dir <- paste0(model_dir,'out/')
  
  precip <- read_csv(paste0(input_dir,'precip.csv'))
  et <- read_csv(paste0(input_dir,'et.csv'))
  
  param_files <- list.files(paste0(output_dir,'params/'), full.names = T)
  params <- read_csv(param_files[length(param_files)]) %>%
    rename(param = 1)
  
  if('recharge_srmax' %in% params$param){
    gam = params$optimal[params$param == 'recharge_gamma']
    ks = params$optimal[params$param == 'recharge_ks']
    srmax = params$optimal[params$param == 'recharge_srmax']
  }
  if('recharge_scap' %in% params$param){
    gam = 10^(params$optimal[params$param == 'recharge_beta'])
    ks = 10^(params$optimal[params$param == 'recharge_ksat'])
    srmax = 10^(params$optimal[params$param == 'recharge_scap'])
  }
  if('recharge_gamma' %in% params$param){
    model_output <- smodel(precip$date, precip$precip, et$et, gam, ks, srmax)
    if('recharge_alpha' %in% params$param){
      alpha = params$optimal[params$param == 'recharge_alpha']
      model_output <- smodel(precip$date, precip$precip, et$et, gam, ks, srmax, alpha, bal_correct = T)
    }
    model_output <- model_output %>%
      mutate(well = well_sel,
             model = model_name,
             bal = p-e-r-q,
             ds = lead(s)-s,
             def = ds-bal,
             cumdef = cumsum(def))
  }
  if('recharge_gammar' %in% params$param){
    srmax = params$optimal[params$param == 'recharge_srmax']
    sdmax = params$optimal[params$param == 'recharge_sdmax']
    ksr = params$optimal[params$param == 'recharge_ksr']
    ksd = params$optimal[params$param == 'recharge_ksd']
    betar = params$optimal[params$param == 'recharge_betar']
    betad = params$optimal[params$param == 'recharge_betad']
    gammar = params$optimal[params$param == 'recharge_gammar']
    gammad = params$optimal[params$param == 'recharge_gammad']
    
    model_output <- smodel2(precip$date, precip$precip, et$et,
                            srmax, sdmax, ksr, ksd, betar, betad, gammar, gammad) %>%
      mutate(well = well_sel,
             model = model_name,
             stot = s+sd,
             ds = lead(stot)-stot,
             bal = p-s_e-gw_e-gw_r-q,
             def = d_stot-bal,
             cumdef = cumsum(def[!is.na(def)]))
  }
  
  dat <- rbind(dat, model_output)
}
dat$well <- factor(dat$well, levels = wells_sel)

#cumulative water deficit
ggplot(dat, aes(x = date, y = cumdef, color = model)) +
  geom_line() +
  facet_wrap(vars(well))

#annual water deficit
annual_rch <- group_by(dat, well, model, year = year(date)) %>%
  summarise(across(c(r,p,e,s,q,def), ~sum(.x, na.rm = T))) %>%
  mutate(bal_error = def/p,
         rch_ratio = r/p)
ggplot(annual_rch, aes(x = p, y = bal_error, color = model)) +
  geom_point() +
  facet_wrap(vars(well)) +
  geom_hline(yintercept = c(-0.1,0.1))


monthly_rch <- group_by(dat, well, model, year = year(date), month = month(date)) %>%
  summarise(across(c(r,p,e,s,q,def), ~sum(.x, na.rm = T))) %>%
  mutate(bal_error = def/p)
asdf <- monthly_rch %>%
  group_by(well, model, month) %>%
  summarise(across(c(r,p,e,s,q,def), ~mean(.x, na.rm = T))) %>%
  mutate(bal_error = def/p)
ggplot(asdf, aes(x = month, y = def, color = model)) +
  geom_line() +
  geom_point()



pump <- read_csv('data/pumping/wimas/annual_lumped.csv') %>%
  filter(well %in% wells_sel, year >= 1981, use == 'IRR', radius == 2)
ggplot(pump, aes(x = year, y = amt, color = factor(radius))) +
  geom_line()

asdf <- left_join(annual_rch, select(pump, c(well, year, amt, mm)))
ggplot(asdf, aes(x = def, y = amt)) +
  geom_point() +
  facet_wrap(vars(model))
lm(def~amt, data = asdf)
