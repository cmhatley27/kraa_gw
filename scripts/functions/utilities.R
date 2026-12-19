#quickly save the most recent ggplot to a temp directory
qsave <- function(height = 5, width = 6){
  return(ggsave('./figures/temp.png', height = height, width = width, units = 'in'))
}

#negate %in%
`%nin%` <- negate(`%in%`)

# extract spatial means of a raster in radii around points
radial_means <- function(x, y, r, val_name){
  dat_radial_mean_all <- tibble()
  for(radius in 1:length(r)){
    well_radius <- r[radius]
    units(well_radius) <- 'km'
    well_circles <- st_buffer(y, well_radius) %>%
      select(well, geometry)
    
    dat_radial_mean <- terra::zonal(x, vect(well_circles), fun = 'mean', weights = T) %>%
      cbind(., well = y$well) %>%
      pivot_longer(!well, names_to = 'date', values_to = val_name) %>%
      mutate(radius = as.numeric(well_radius),
             date = ymd(word(date, 2, sep = '_')))
    
    dat_radial_mean_all <- rbind(dat_radial_mean_all, dat_radial_mean)
    
    print(paste0('radius ',radius,'/',length(r),' done!!!'))
  }
  return(dat_radial_mean_all)
}

#data retrieval doesn't return rows for datetimes with missing values. This function
#adds in these missing rows as NA observations.
fillinator <- function(x, date_col = 'dateTime', step = '1 hour'){
  x_fill <- tibble(
    dateTime = seq.POSIXt(x[[date_col]][1], x[[date_col]][length(x[[date_col]])], by = step)
  ) %>%
    left_join(., x)
  return(x_fill)
}

gcm_names <- c(
  'bcc-csm1-1',
  'CanESM2',
  'GFDL-ESM2G', 
  'GFDL-ESM2M', 
  'HadGEM2-CC365', 
  'HadGEM2-ES365', 
  'inmcm4', 
  'IPSL-CM5B-LR', 
  'CCSM4',
  'NorESM1-M', 
  'bcc-csm1-1-m', 
  'BNU-ESM', 
  'MIROC5', 
  'MIROC-ESM', 
  'MIROC-ESM-CHEM', 
  'MRI-CGCM3', 
  'IPSL-CM5A-LR', 
  'IPSL-CM5A-MR', 
  'CNRM-CM5', 
  'CSIRO-Mk3-6-0' 
)
gcm_lookup <- function(x){
  gcm_names <- c(
    'CCSM4' = 'ccsm4', #NCAR - medium sensitivity
    'CNRM-CM5' = 'cnrm', #france - medium sensitivity
    'CanESM2' = 'canesm', #canada - high sensitivity
    'bcc-csm1-1' = 'bcc', #china - low sensitivity
    'GFDL-ESM2M' = 'gfdl', #NOAA - low sensitiity
    'inmcm4' = 'inmcm', #russia - low sensitivity
    'HadGEM2-ES365', #UK - high sensitivity
  )
  return(names(gcm_names)[gcm_names == x])
}

#KGE
kge <- function(x,y, modified = T){
  r = cor(x,y,use = 'pairwise.complete')
  ux = mean(x, na.rm = T)
  uy = mean(y, na.rm = T)
  sx = sqrt(var(x, na.rm = T))
  sy = sqrt(var(y, na.rm = T))
  
  b = uy/ux
  g = sy/sx
  if(modified == T){g = (sy/uy)/(sx/ux)}
  
  t1 = (r-1)^2
  t2 = (b-1)^2
  t3 = (g-1)^2
  kge = 1-sqrt(t1+t2+t3)
  return(kge)
}

#R2
r2 <- function(pred, obs){
  ssr <- sum((obs-pred)^2, na.rm = T)
  obs_mean <- mean(obs, na.rm = T)
  ssreg <- sum((pred-obs_mean)^2, na.rm = T)
  sst <- sum((obs - obs_mean)^2, na.rm = T)
  
  r2 <- 1 - (ssr/sst)
  # r2 <- ssreg/sst
  return(r2)
}

#RMSE
rmse <- function(pred, obs){
  se <- (pred-obs)^2
  rmse <- sqrt(mean(se, na.rm = T))
  return(rmse)
}

#get default gg colors
gg_color_hue <- function(n) {
  hues = seq(15, 375, length = n + 1)
  hcl(h = hues, l = 65, c = 100)[1:n]
}

theme_CMH <- function(...){
  theme_bw(base_size = 8,
           base_line_size = 0.25) +
    theme(
      legend.text = element_text(size = rel(0.9)),
      axis.text = element_text(size = rel(0.9)),
      plot.title=element_text(face="bold", size=rel(1)),
      panel.grid=element_blank(),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      plot.margin=unit(c(1,1,1,1), "mm"),
      panel.background = element_rect(fill = fill_alpha('white',0)),
      plot.background = element_rect(fill = fill_alpha('white',0), color = alpha('white',0)),
      legend.background = element_rect(fill = fill_alpha('white',0), color = alpha('white',0)),
      strip.background=element_blank()
    )
}
theme_set(theme_CMH())