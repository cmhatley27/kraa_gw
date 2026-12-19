#index well WWC5 IDs:
#RL02: 515527
#WB01: 515529
#SN01: 515528
#SN02: 522406
#DG01: 511959

wells_sel <- c('rl02' = 515527, 'wb01' = 515529, 'sn01' = 515528, 'sn02' = 522406, 'dg01' = 511959)

logs <- read_delim('C:/School/kraa_nitrate/geoff/CatLogs14Apr2026.txt') %>%
  filter(WellID %in% wells_sel) %>%
  mutate(well = names(wells_sel)[match(WellID, wells_sel)],
         depth = TopElev-BotElev) %>%
  select(well, X, Y, top = TopElev, bot = BotElev, depth, clay = P01, silt = P02, sand = P03, gravel = P04) %>%
  group_by(well) %>%
  mutate(pos = factor(rank(desc(top))))

logs_summary <- logs %>%
  group_by(well) %>%
  mutate(pos = factor(rank(desc(top)))) %>%
  pivot_longer(c(clay, silt, sand, gravel), names_to = 'sed', values_to = 'prop') %>%
  group_by(well, top, bot, depth, pos) %>%
  summarise(sed = sed[which.max(prop)]) %>%
  mutate(well = factor(well, levels = names(wells_sel)))

ggplot(logs_summary, aes(x = well, y = depth, color = pos, fill = sed)) +
  geom_col(linewidth = 0.1) +
  scale_color_manual(values = rep('black', length(unique(logs$pos))), guide = NULL) +
  scale_fill_discrete(limits = c('clay', 'silt', 'sand', 'gravel')) 
ggsave('figures/maps/well_sed.png',
       height = 2, width = 4, units = 'in')

