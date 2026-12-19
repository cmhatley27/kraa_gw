gage_info <- read_csv('data/river/gages/gage_info.csv') 
well_info <- read_csv('data/wells/well_info.csv') %>%
  mutate(river_datum = approx(x = gage_info$river_mile, y = gage_info$datum, xout = river_mile)$y)
# write_csv(well_info, 'data/wells/well_info.csv')

well_sel <- c('rl02', 'wb01', 'sn01', 'dg01')
ggplot(gage_info, aes(x = river_mile, y = datum)) +
  geom_point() +
  geom_line() +
  geom_point(data = filter(well_info, well %in% well_sel),
             aes(x = river_mile, y = elev-est_dtw, color = well)) +
  geom_point(data = filter(well_info, well %in% well_sel),
             aes(x = river_mile, y = river_datum, color = well)) +
  geom_point(x = 52.4, y = 799.98+13.279)

