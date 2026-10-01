library(tidyverse)

#define the irrigation season over which pumping amounts will be evenly spread
irr_season <- yday(c('2000-05-01', '2000-09-30'))
irr_season_length <- irr_season[2] - irr_season[1]

# disaggregate pumping from lumped pumping amounts -------------------------
irr_files <- c('data/pumping/wimas/annual_lumped.csv')
# 'data/pumping/dssat/annual.csv',
# paste0(list.dirs('data/pumping/projections', recursive = F), '/annual_lm.csv'))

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
    mutate(across(c(amt,mm),  ~ifelse(yday(date) >= irr_season[1] & yday(date) <= irr_season[2],
                        .x/irr_season_length,
                        0))) %>%
    select(well, radius, use, date, amt, mm) %>%
    arrange(well, radius, date)
  
  write_csv(irr_daily, str_replace(irr_file, 'annual_', 'daily_even_'))
}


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
