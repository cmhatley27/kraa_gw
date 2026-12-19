library(terra)
library(sf)
library(tidyterra)

sf_use_s2(T)
usgs <- rast('data/usgs_recharge/RC_0013.tif')
kraa <- read_sf('data/shapefiles/kraa/kaw_valley_dtf.shp') %>%
  st_transform(crs(usgs)) %>%
  st_make_valid(.)
wells <- read_csv('data/wells/well_info.csv') %>%
  st_as_sf(coords = c('lon', 'lat'), crs = 4269) %>%
  st_transform(crs(usgs))

buffer_dist <- 4
units(buffer_dist) <- 'km'
well_buffers <- st_buffer(wells, buffer_dist) %>%
  st_intersection(., kraa[1,])

usgs_clip <- crop(usgs, vect(kraa)) %>%
  mask(vect(kraa))

ggplot() +
  geom_spatraster(data = usgs_clip) +
  geom_sf(data = well_buffers)

rch <- data.frame(
  well = wells$well,
  rch = zonal(usgs_clip, z = vect(well_buffers), mean, na.rm = T)[,1]*1000
  )
