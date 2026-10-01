sum <- read_csv('data/models/summary.csv') %>%
  filter(!str_detect(model_name, 'ind') & !str_detect(noise_ac, '^30 days') & r2_test >= 0.3) %>%
  arrange(well, desc(r2_test))

driver_r2_comp <- sum %>%
  pivot_longer(contains('r2_d'), names_to = 'driver', values_to = 'r2') %>%
  mutate(driver = word(driver,1,sep='_')) %>%
  select(well, model_name, r2_test, driver, r2)

ggplot(driver_r2_comp, aes(x = driver, fill = model_name, y = r2)) +
  geom_col(position = 'dodge2', color = 'black') +
  facet_wrap(vars(well))
