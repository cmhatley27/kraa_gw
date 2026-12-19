wells_sel <- c('rl02','wb01','sn01','sn02','dg01')
# wells_sel <- 'dg01'
model_name <- c('flex_irr_lump4_bau', 'flex_irr_lump4_exp')
files <- expand.grid(wells_sel, model_name)

# gcm_order <- c('bcc', 'gfdl', 'ccsm4', 'canesm', 'cnrm')

sim_files <- list.files(paste0('data/models/',files[,1],'/',files[,2],'/out/projections/'), full.names = T)

dat <- read_csv(sim_files)

dat_annual <- dat %>%
  group_by(well, scenario, model_name, year = year(date)) %>%
  summarise(modeled_irr = sum(rmodel_irr))

in_files <- list.files(paste0('data/models/',files[,1],'/',files[,2],'/in/projections/'), full.names = T, recursive = T)
pump_files <- in_files[str_detect(in_files, 'pump.csv') & str_detect(in_files, 'hist', negate = T)]
scenarios <- word(pump_files, -2, sep = '/')
model_names <- word(pump_files, -5, sep = '/')
pump_in <- read_csv(pump_files) %>%
  mutate(scenario = rep(scenarios, each = nrow(.)/length(scenarios)),
         model_name = rep(model_names, each = nrow(.)/length(model_names)))

pump_in_annual <- pump_in %>%
  group_by(well, scenario, model_name, year = year(date)) %>%
  summarise(obs_irr = sum(pump)) %>%
  filter(year >= 1984)

comp <- left_join(dat_annual, pump_in_annual)

ggplot(filter(comp, year > 2025, str_detect(scenario, 'rcp45')), aes(x = obs_irr, y = modeled_irr, color = year)) +
  geom_point() +
  geom_abline(slope = 1) +
  facet_wrap(vars(well, model_name), scales = 'free')

perf <- comp %>%
  group_by(well, scenario) %>%
  summarise(slope = summary(lm(modeled_irr~obs_irr))[['coefficients']][2,1],
            perf = summary(lm(modeled_irr~obs_irr))$r.squared)
perf %>%
  group_by(well) %>%
  summarise(slope = mean(slope))
  
ggplot(perf, aes(x = well, y = slope)) +
  geom_boxplot()
