# libraries ---------------------------------------------------------------
library(tidyverse)
library(sf)
library(terra)
source('./scripts/functions/utilities.R')

# clean WIMAS -------------------------------------------------------------
#load kraa shapefile
kraa <- st_read('data/shapefiles/kraa/kaw_valley_dtf.shp') %>%
  st_transform(., 4269)
st_bbox(kraa)+c(-0.1,-0.1,0.1,0.1) #get bounding box with a small buffer
# bounding box (with buffer): N=39.35730, E=-94.49292, S=38.82929, W=-96.90161

# go to https://geohydro.kgs.ku.edu/geohydro/wimas/query_setup.cfm and enter
# bounding box coordinates

# Click 'Water Use Trends' at the top right, then in the left box enter a date 
# range and click 'Submit/Download Trend Request'.

# Finally, click 'Download Water Use History by Water Right' in the box that
# pops up to get a .txt file containing water use data. It can take several
# minutes for the .txt to generate.

wimas_raw <- read_csv('./data/pumping/wimas/wimas_raw.txt')

# wimas_use has a lot of unnecessary columns and some weird duplicate rows, 
# so we need to remove those to clean it up
wimas_clean <- wimas_raw %>%
  # select only relevant columns
  select(pdiv_id, source, year = wua_year, use = umw_code, amt = af_used,
         crop_code, acres_irr, lat = latitude, lon = longitude) %>%
  # remove duplicate rows by grouping by each unique combiniation of pdiv,
  # year, source (groundwater or surface), and sector (IRR, MUN, etc.) and summarizing
  # the water use, crop code, and acres irrigated data
  group_by(pdiv_id, year, source, use, lat, lon) %>%
  summarise(amt = sum(amt, na.rm = T),
            crop_code = crop_code[!is.na(crop_code)][1],
            acres_irr = median(acres_irr, na.rm = T)) %>%
  mutate(mm = (amt/acres_irr)*304.8) %>%
  mutate(mm = ifelse(is.infinite(mm), NA, mm)) %>%
  arrange(pdiv_id, year, use)

write_csv(wimas_clean, 'data/pumping/wimas/wimas_clean.csv')


# Aggregate pumping in different radii around each well -------------------
kraa <- st_read('data/shapefiles/kraa/kaw_valley_dtf.shp')

wimas <- read_csv('data/pumping/wimas/wimas_clean.csv') %>%
  st_as_sf(., coords = c('lon', 'lat'), crs = 4269)  %>%
  st_transform(crs(kraa)) %>%
  st_intersection(., kraa)

well_info <- read_csv('data/wells/well_info.csv') %>%
  st_as_sf(., coords = c('lon', 'lat'), crs = 4269) %>%
  st_transform(crs(kraa))

radii <- seq(0.5, 8, by = 0.5)

lumped_totals <- tibble()
ind_totals <- tibble()
for(w in 1:nrow(well_info)){
  well_sel <- well_info$well[w]
  wimas_dist <- wimas %>%
    mutate(dist = st_distance(., well_info[well_info$well == well_sel,])[,1],
           pdiv_id = as.character(pdiv_id))
  
  max_radius <- radii[length(radii)]
  units(max_radius) <- 'km'
  
  wimas_ind <- filter(wimas_dist, dist <= max_radius) %>%
    st_drop_geometry() %>%
    filter(use %in% c('IRR','MUN','IND')) %>%
    mutate(well = well_sel,
           dist = as.numeric(dist)) %>%
    select(well, pdiv_id, dist, use, year, amt)
  ind_totals <- rbind(ind_totals, wimas_ind)
  
  for(r in 1:length(radii)){
    radius <- radii[r]
    units(radius) <- 'km'
    buffer <- st_buffer(well_info[w,], radius) %>%
      st_intersection(kraa)
    buffer_area <- as.numeric(st_area(buffer)[1])/4047
    
    wimas_fil <- filter(wimas_dist, dist <= radius)
    
    # crop_codes <- filter(wimas_dist, dist <= radius) %>%
    #   st_drop_geometry() %>%
    #   filter(year >= 1990,
    #          use == 'IRR') %>%
    #   group_by(year, crop_code) %>%
    #   summarise(count = n(),
    #             acres_irr = sum(acres_irr, na.rm = T))
    # ggplot(crop_codes, aes(x = year, y = acres_irr, color = factor(crop_code))) +
    #   geom_point() +
    #   geom_smooth(se = F) +
    #   facet_wrap(vars(factor(crop_code)))
    wimas_sum <- wimas_fil %>%
      filter(use %in% c('IRR','MUN','IND')) %>%
      group_by(year, use) %>%
      summarise(
                buffer_area = buffer_area,
                acres_irr = sum(acres_irr, na.rm = T),
                prop_irr = acres_irr/buffer_area,
                amt = sum(amt),
                mm_pdiv = amt/acres_irr*304.8,
                mm = amt/buffer_area*304.8
               ) %>%
      mutate(radius = as.numeric(radius),
             well = well_sel) %>%
      select(well, radius, use, year, amt, acres_irr, prop_irr, mm_pdiv, mm) %>%
      st_drop_geometry(.)
    lumped_totals <- rbind(lumped_totals, wimas_sum)

    print(paste0('batch ',(w-1)*length(radii) + r,'/',nrow(well_info)*length(radii),' done!!!'))
  }
}
write_csv(lumped_totals, './data/pumping/wimas/annual_lumped.csv')
write_csv(ind_totals, './data/pumping/wimas/annual_ind.csv')

pumping <- read_csv('./data/pumping/wimas/annual_lumped.csv')

ggplot(filter(pumping, year >= 1985, use == 'IRR', radius == 4), aes(x = well, y = prop_irr)) +
  geom_boxplot() 

ggplot(filter(pumping, year >= 1985, use == 'IRR', radius == 4), aes(x = well, y = amt)) +
  geom_boxplot()

ggplot(filter(pumping, year >= 1985, use == 'IRR', radius == 4), aes(x = well, y = mm)) +
  geom_boxplot() 

ggplot(filter(pumping, year >= 1985, use == 'IRR', well %in% c('rl02', 'wb01', 'sn01', 'sn02', 'dg01')), 
       aes(x = factor(radius), y = mm)) +
  geom_boxplot() +
  facet_wrap(vars(well))

ggplot(filter(pumping, year >= 1985, use == 'IRR', radius == 4, well %in% c('rl02', 'wb01', 'sn01', 'dg01')), 
       aes(x = amt, y = mm)) +
  geom_point() +
  facet_wrap(vars(well), scales = 'free')
