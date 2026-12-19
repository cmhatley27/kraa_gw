library(tidyverse)

wells_sel <- c('rl02', 'wb01', 'sn01', 'sn02', 'dg01')


# climate and pumping -----------------------------------------------------
sigs <- read_csv('data/climate/climate_sigs.csv') %>%
  filter(well %in% wells_sel,
         gcm == 'hist',
         year >= 1981) %>%
  select(well, year, ann_p, ann_et, ann_bal)
pumping <- read_csv('data/pumping/wimas/annual_lumped.csv') %>%
  filter(well %in% wells_sel,
         year >= 1981,
         radius == 4,
         use == 'IRR') %>%
  select(well, year, amt, acres_irr)

plot_dat <- left_join(sigs, pumping) %>%
  pivot_longer(!c(well, year), names_to = 'var', values_to = 'val') %>%
  mutate(well = factor(well, levels = wells_sel),
         var = factor(var, levels = c('ann_p', 'ann_et', 'ann_bal', 'amt', 'acres'), labels = c('Precip', 'ET', 'Balance', 'Irrigation', 'Irr. Acreage')))

ggplot(plot_dat, aes(x = well, y = val, fill = well)) +
  geom_boxplot() +
  scale_fill_discrete(guide = NULL) +
  xlab(NULL) +
  ylab(NULL) +
  facet_wrap(vars(var), scales = 'free_y', nrow = 1)
ggsave('figures/maps/well_characteristics.png',
       height = 2, width = 8.5, units = 'in')


# land cover --------------------------------------------------------------
library(terra)
library(sf)

lc <- rast('data/land_use/ksrb_lulc_NLCD_Land_Cover_2019.tif')
kraa <- st_read('data/shapefiles/kraa/kaw_valley_dtf.shp') %>%
  st_transform(crs(lc))
lc <- crop(lc, kraa)

wells <- read_csv('data/wells/well_info.csv') %>%
  st_as_sf(coords = c('lon', 'lat'), crs = 4269) %>%
  st_transform(crs(lc))

radius <- 2
units(radius) <- 'km'

well_buffers <- vect(st_buffer(wells, radius))

props <- freq(lc, zones = well_buffers) %>%
  mutate(well = well_buffers$well[zone]) %>%
  group_by(well) %>%
  mutate(prop = count/sum(count))

lc_cats <- list(
  water = c('Open Water'), #open water only
  ag = c('Cultivated Crops', 'Pasture/Hay'), #cultivated crop + pasture/hay
  forest = c('Deciduous Forest', 'Mixed Forest', 'Evergreen Forest'), #deciduous, evergreen, and mixed forest
  grass = c('Grassland/Herbaceous'), #grassland only
  barren = c('Barren Land (Rock/Sand/Clay)'), #barren only
  wetland = c('Woody Wetlands', 'Emergent Herbaceous Wetlands'), #wetlands
  developed = c('Developed, Open Space', 'Developed, Low Intensity', 'Developed, Medium Intensity', 'Developed High Intensity') #developed open space + low-high intensity developed
)

props_summary <- props %>%
  group_by(well) %>%
  summarise(
    ag = sum(prop[value %in% lc_cats[['ag']]]),
    developed = sum(prop[value %in% lc_cats[['developed']]]),
    grass = sum(prop[value %in% lc_cats[['grass']]]),
    forest = sum(prop[value %in% lc_cats[['forest']]]),
    wetland = sum(prop[value %in% lc_cats[['wetland']]]),
    water = sum(prop[value %in% lc_cats[['water']]])
  ) %>%
  pivot_longer(!well, names_to = 'cat', values_to = 'prop')

plot_dat <- filter(props_summary, well %in% wells_sel) %>%
  mutate(well = factor(well, levels = wells_sel))

ggplot(plot_dat, aes(x = well, y = prop, fill = cat)) +
  geom_col() +
  xlab(NULL) +
  ylab('Proportion')
ggsave('figures/maps/well_lc.png',
       height = 2, width = 4, units = 'in')
