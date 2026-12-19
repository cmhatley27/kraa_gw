# data --------------------------------------------------------------------
library(tidyverse)
library(terra)
library(tidyterra)
library(sf)
library(ggspatial)
source('scripts/functions/utilities.R')
source('scripts/functions/theme.R')

lc_files <- list.files('C:/School/headwaters/data/rasters/nlcd/', full.names = T)
lc <- rast(lc_files[str_detect(lc_files, '.tif')])

# lc <- rast('data/land_use/ksrb_lulc_NLCD_Land_Cover_2019.tif')
kraa <- st_read('data/shapefiles/kraa/kaw_valley_dtf.shp') %>%
  st_transform(crs(lc)) %>%
  mutate(zone = 1:nrow(.))
lc <- crop(lc, kraa) %>%
  mask(., kraa)
names(lc) <- word(names(lc), 4, sep = '_')
names(lc)

wells <- read_csv('data/wells/well_info.csv') %>%
  st_as_sf(coords = c('lon', 'lat'), crs = 4269) %>%
  st_transform(crs(lc))

wimas <- read_csv('data/pumping/wimas/wimas_clean.csv') %>%
  filter(use == 'IRR', source == 'G') %>%
  st_as_sf(coords = c('lon', 'lat'), crs = 4269) %>%
  st_transform(crs(lc)) %>%
  filter(year >= 1981) %>%
  st_intersection(., kraa)



# global irrigated area change --------------------------------------------
props <- freq(lc) %>%
  mutate(prop = count/sum(count))
crop_acres <- as.numeric(st_area(kraa)[1]/4047*sum(props$prop[props$value %in% c('Cultivated Crops')]))

acres_irr <- wimas %>%
  group_by(year) %>%
  summarise(acres_irr = sum(acres_irr, na.rm = T))
acres_trend <- lm(acres_irr~year, data = filter(acres_irr, year >= 2010))

acres_trend <- data.frame(
  year = 2026:2099,
  acres_irr = predict.lm(acres_trend, newdata = data.frame(year = 2026:2099))
)

bau_trend <- data.frame(
  year = 2026:2099,
  acres_irr = tail(acres_irr$acres_irr,1)
)


ggplot(acres_irr, aes(x = year, y = acres_irr)) +
  geom_line() +
  geom_line(data = acres_trend, lty = 'dashed') +
  geom_line(data = bau_trend, lty = 'dashed') +
  geom_hline(yintercept = crop_acres)




# individual well cropland area -----------------------------------------
wells$zone <- 1:nrow(wells)

radii <- seq(0.5, 8, by = 0.5)

ag_area <- data.frame()
for(r in 1:length(radii)){
  radius <- radii[r]
  units(radius) <- 'km'
  buffers <- st_buffer(wells, radius) %>%
    st_intersection(kraa[1,])
  
  buffer_areas <- data.frame(
    well = buffers$well,
    total_area = as.numeric(st_area(buffers))/4047)
  
  props <- freq(lc, zones = vect(buffers), usenames = T) %>%
    left_join(select(wells, well, zone)) %>%
    left_join(buffer_areas) %>%
    rename(year = layer) %>%
    group_by(well, year) %>%
    mutate(prop = count/sum(count),
           area = prop*total_area)
    
  ag_area_r <- props %>%
    group_by(well, year) %>%
    summarise(ag_area = sum(area[value == 81 | value == 82])) %>%
    mutate(radius = as.numeric(radius))
  ag_area <- rbind(ag_area, ag_area_r)
}
write_csv(ag_area, 'data/wells/ag_area.csv')


