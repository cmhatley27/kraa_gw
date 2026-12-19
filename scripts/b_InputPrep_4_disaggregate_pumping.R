library(tidyverse)

#define the irrigation season over which pumping amounts will be evenly spread
irr_season <- yday(c('2000-05-01', '2000-09-30'))
irr_season_length <- irr_season[2] - irr_season[1]

# disaggregate pumping from lumped pumping amounts evenly ---------------------
# irr_files <- c('data/pumping/wimas/annual_lumped.csv')
# 'data/pumping/dssat/annual.csv',
irr_scenarios <- c('annual_bau', 'annual_exp')
climate_scenarios <- rep(list.dirs('data/pumping/projections', recursive = F), each = length(irr_scenarios))
irr_files <- paste0(climate_scenarios, '/', irr_scenarios, '.csv')

for(i in 1:length(irr_files)){
  irr_file <- irr_files[i]
  irr_dir <- paste0(word(irr_files[1],1,-2, sep = '/'),'/')
  
  irr_annual <- read_csv(irr_file) %>%
    filter(year >= 1981) %>%
    {if('use' %in% colnames(.)) filter(., use == 'IRR') else . } %>%
    filter(radius %in% c(1,2,4)) #only do a subset of radii since the files get really big with all of them
  
  irr_start_date <- ymd(paste0(min(unique(irr_annual$year)),'-01-01'))
  irr_end_date <- ymd(paste0(max(unique(irr_annual$year)),'-12-31'))
  date_seq <- seq.Date(irr_start_date, irr_end_date, by = 'day')
  
  irr_daily <- tibble(date = date_seq,
                      year = year(date_seq)) %>%
    left_join(irr_annual, relationship = 'many-to-many') %>%
    mutate(across(c(amt, mm),  ~ifelse(yday(date) >= irr_season[1] & yday(date) <= irr_season[2],
                        .x/irr_season_length,
                        0))) %>%
    select(well, radius, date, amt, mm) %>%
    arrange(well, radius, date)
  
  write_csv(irr_daily, str_replace(irr_file, 'annual_', 'daily_even_'))
}



# disaggregate based on monthly climate balance ---------------------------
irr_files <- c('data/pumping/wimas/annual_lumped.csv')
# 'data/pumping/dssat/annual.csv',
# irr_files <- paste0(list.dirs('data/pumping/projections', recursive = F), '/annual_lm.csv')


climate_radius <- 2 #water balances don't really change with radius so this isn't super important

climate_files <- list.files('data/climate/gridmet/', full.names = T)

precip <- read_csv(climate_files[str_detect(climate_files, 'precip.csv')])
et <- read_csv(climate_files[str_detect(climate_files, 'eta_kc.csv')])

for(i in 1:length(irr_files)){
  irr_file <- irr_files[i]
  irr_dir <- paste0(word(irr_files[1],1,-2, sep = '/'),'/')
  
  irr_annual <- read_csv(irr_file) %>%
    filter(year >= 1981) %>%
    filter(use == 'IRR')
  
  monthly_irr <- left_join(precip, et) %>%
    filter(radius == climate_radius,
           year(date) >= 1981) %>%
    mutate(bal = precip-eta) %>%
    group_by(well, year = year(date), month = month(date)) %>%
    summarise(bal = sum(bal)) %>%
    left_join(irr_annual) %>%
    group_by(well, year, radius) %>%
    mutate(inv_bal = -1*bal,
           inv_bal_norm = inv_bal/abs(sum(inv_bal[month %in% 5:9])),
           inv_bal_norm_shift = inv_bal_norm - min(inv_bal_norm[month %in% 5:9]),
           shares = inv_bal_norm_shift/sum(inv_bal_norm_shift[month %in% 5:9]),
           mm = mm*shares,
           amt = amt*shares) %>%
    mutate(across(c(mm, amt), ~ifelse(month %in% 5:9, .x, 0))) %>%
    select(well, year, month, radius, bal, mm, amt)
  
  irr_start_date <- ymd(paste0(min(unique(irr_annual$year)),'-01-01'))
  irr_end_date <- ymd(paste0(max(unique(irr_annual$year)),'-12-31'))
  date_seq <- seq.Date(irr_start_date, irr_end_date, by = 'day')
  
  irr_daily <- tibble(date = date_seq,
                      year = year(date_seq),
                      month = month(date_seq)) %>%
    left_join(monthly_irr, relationship = 'many-to-many') %>%
    group_by(well, radius, year, month) %>%
    mutate(across(c(amt, mm), ~.x/length(.x))) %>%
    select(well, radius, date, amt, mm) %>%
    arrange(well, radius, date)
  
  write_csv(irr_daily, str_replace(irr_file, 'annual_', 'daily_dist_'))
}



# more targeted disaggregation --------------------------------------------

irr_files <- c('data/pumping/wimas/annual_lumped.csv')
# 'data/pumping/dssat/annual.csv',
# irr_files <- paste0(list.dirs('data/pumping/projections', recursive = F), '/annual_lm.csv')


climate_radius <- 2 #water balances don't really change with radius so this isn't super important

climate_files <- list.files('data/climate/gridmet/', full.names = T)

precip <- read_csv(climate_files[str_detect(climate_files, 'precip.csv')])
et <- read_csv(climate_files[str_detect(climate_files, 'eta_kc.csv')])

for(i in 1:length(irr_files)){
  irr_file <- irr_files[i]
  irr_dir <- paste0(word(irr_files[1],1,-2, sep = '/'),'/')
  
  irr_annual <- read_csv(irr_file) %>%
    filter(year >= 1981) %>%
    filter(use == 'IRR')
  
  daily_irr <- left_join(precip, et) %>%
    filter(radius == climate_radius,
           year(date) >= 1981) %>%
    select(!radius) %>%
    mutate(year = year(date),
           month = month(date),
           bal = precip-eta) %>%
    left_join(irr_annual) %>%
    group_by(well, year, radius) %>%
    mutate(inv_bal = -1*bal,
           inv_bal_norm = inv_bal/abs(sum(inv_bal[month %in% 5:9 & inv_bal > 0])),
           inv_bal_norm_shift = inv_bal_norm - min(inv_bal_norm[month %in% 5:9 & inv_bal > 0]),
           shares = inv_bal_norm_shift/sum(inv_bal_norm_shift[month %in% 5:9 & inv_bal > 0]),
           mm = mm*inv_bal_norm,
           amt = amt*inv_bal_norm) %>%
    mutate(across(c(mm, amt), ~ifelse(month %in% 5:9, .x, 0))) %>%
    select(well, date, year, month, radius, bal, mm, amt)
  
  irr_start_date <- ymd(paste0(min(unique(irr_annual$year)),'-01-01'))
  irr_end_date <- ymd(paste0(max(unique(irr_annual$year)),'-12-31'))
  date_seq <- seq.Date(irr_start_date, irr_end_date, by = 'day')
  
  irr_daily <- tibble(date = date_seq,
                      year = year(date_seq),
                      month = month(date_seq)) %>%
    left_join(monthly_irr, relationship = 'many-to-many') %>%
    group_by(well, radius, year, month) %>%
    mutate(across(c(amt, mm), ~.x/length(.x))) %>%
    select(well, radius, date, amt, mm) %>%
    arrange(well, radius, date)
  
  write_csv(irr_daily, str_replace(irr_file, 'annual_', 'daily_dist_'))
}

ggplot(filter(daily_irr, well == 'dg01', radius == 4, year %in% 2016:2020),
       aes(x = date, y = mm)) +
  geom_line()


irr_annual <- read_csv(irr_file) %>%
  filter(year >= 1981) %>%
  filter(use == 'IRR') %>%
  filter(radius == 4)

test <- left_join(precip, et) %>%
  filter(radius == climate_radius,
         year(date) >= 1981) %>%
  select(!radius) %>%
  mutate(year = year(date)) %>%
  filter(well == 'dg01', year(date) == 2018, month(date) %in% 5:9) %>%
  mutate(bal = precip-eta,
         cum_bal = cumsum(bal)) %>%
  left_join(irr_annual)

# disaggregate individual wells -------------------------------------------
irr_files <- c('data/pumping/wimas/annual_ind.csv')

for(i in 1:length(irr_files)){
  irr_file <- irr_files[i]
  irr_dir <- paste0(word(irr_files[1],1,-2, sep = '/'),'/')
  
  irr_annual <- read_csv(irr_file) %>%
    filter(year >= 1981) %>%
    filter(use == 'IRR')
  
  irr_start_date <- ymd(paste0(min(unique(irr_annual$year)),'-01-01'))
  irr_end_date <- ymd(paste0(max(unique(irr_annual$year)),'-12-31'))
  date_seq <- seq.Date(irr_start_date, irr_end_date, by = 'day')
  
  irr_daily <- tibble(date = date_seq,
                      year = year(date_seq)) %>%
    left_join(irr_annual, relationship = 'many-to-many') %>%
    mutate(across(c(amt),  ~ifelse(yday(date) >= irr_season[1] & yday(date) <= irr_season[2],
                                   .x/irr_season_length,
                                   0))) %>%
    select(well, pdiv_id, dist, use, date, amt) %>%
    arrange(well, dist, date)
  
  write_csv(irr_daily, str_replace(irr_file, 'annual_', 'daily_even_'))
}
