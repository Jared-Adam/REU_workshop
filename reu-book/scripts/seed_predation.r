# 12/1/2026

# packages #####
library(tidyverse)
library(here) # do not need for live coding 
library(janitor)
# data ####

# how i bring in data 
teaching_seed.dir <- here('Data', '2026-10-28_TeachingDF.csv') # do not need for live coding 
raw_df = as_tibble(read.csv(teaching_seed.dir))

clean_seed.dir <- here('Data', '2026-8-10_SeedPredation-JA.csv')
clean_df <- as_tibble(read.csv(clean_seed.dir))


# cleaning the raw ####

raw_df %>%
  mutate(date_in = str_replace_all(date_in, "/26", "/2026"),
    date_out = str_replace_all(date_out, "/26", "/2026")) %>% 
  mutate(new_er_date = excel_numeric_to_date(as.numeric(date_in))) %>% #show you what the date should be 
  mutate(new_date = as.Date(46232, origin = "1899-12-30")) %>% #show you what the date should be 
  mutate(date_in = case_when(date_in == "46232" ~ "7/29/2026",
    .default = date_in),
    date_in = as.Date(date_in, "%m/%d/%Y"),
    date_out = as.Date(date_out, "%m/%d/%Y")) %>% 
  select(1:13) %>% 
  mutate(band = case_when(row_number() == 7 ~ 3,
    row_number() == 30 ~ 10, 
    .default = band)) %>% 
  #fill(band, .direction = "down")
  mutate(site = 3)

# same end result, with elvation after 
raw_df %>% 
    mutate(date_in = str_replace_all(date_in, "/26", "/2026"),
    date_out = str_replace_all(date_out, "/26", "/2026")) %>% 
  mutate(date_in = case_when(date_in == "46232" ~ "7/29/2026",
    .default = date_in),
    date_in = as.Date(date_in, "%m/%d/%Y"),
    date_out = as.Date(date_out, "%m/%d/%Y")) %>% 
  select(1:13) %>% 
  relocate(date_out, date_in, Quadrat_ID, Q) %>% 
  mutate(band = case_when(Quadrat_ID == 667 ~ 3,
    Quadrat_ID == 637 ~ 10, 
    .default = band)) %>% 
  mutate(site = case_when(Quadrat_ID == 457 & band == 2 ~ 3,
    .default = site)) %>% # default to site value 
  mutate(site = case_when(Quadrat_ID == 457 & band == 2 ~ 3,
    .default = 3)) %>%  # default to the value 3  
  select(-1,-2) %>% 
  mutate(el = case_when(band == '1' ~ '5400',
                        band == '2' ~'6150',
                        band == '3' ~ '6320',
                        band == '4' ~ '6760', 
                        band == '5' ~ '7200',
                        band == '6' ~ '7900', 
                        band == '7' ~ '8200',
                        band == '8' ~ '8370',
                        band == '9' ~ '8800',
                        band == '10' ~ '9150')) %>% 
  relocate(band, el) %>% 
  mutate(el = as.numeric(el)) %>% 
  mutate(el = el*0.3) 

# clean adding elevation ####

clean_elev <- clean_df %>% mutate(el = case_when(band == '1' ~ '5400',
                        band == '2' ~'6150',
                        band == '3' ~ '6320',
                        band == '4' ~ '6760', 
                        band == '5' ~ '7200',
                        band == '6' ~ '7900', 
                        band == '7' ~ '8200',
                        band == '8' ~ '8370',
                        band == '9' ~ '8800',
                        band == '10' ~ '9150')) %>% 
  relocate(band, el) %>% 
  mutate(el = as.numeric(el)) %>% 
  mutate(el = el*0.3) 



 # seed predation dish plot ####
predation_clean <- clean_elev %>% 
  mutate(dish_without_pred = present_d_ct - chewed_d_ct,
    stick_without_pred = present_st_ct - chewed_st_ct) %>% 
  mutate(predation_dish = 10-dish_without_pred,
    predation_stick = 10-stick_without_pred) %>%
  relocate(dish_without_pred, predation_dish, stick_without_pred, predation_stick)



  ggplot(predation_clean, aes(x = el, y = predation_dish))+
  geom_point(size = 6)+
    geom_smooth(method = 'gam',
       formula = y ~s(x, k=4))+
  theme_bw() +
  xlab("Elevation (m)")+
  ylab("Seed predation on dish (10 max)")+
  labs(title = "Mica Creek Seed Predation - Petri Dish")+
  theme(axis.title = element_text(size=24),
        panel.grid = element_blank(),
        plot.title = element_text(size=24),
        axis.text = element_text(size = 24),
        legend.text = element_text(size = 18),
        axis.ticks.length = unit(.25, 'cm'),
        legend.title = element_text(size = 20),
        strip.text.x = element_text(size = 20))+
  scale_x_continuous(breaks = seq(1620, 2800, by = 160))+
  scale_y_continuous(limits = c(0, 10), breaks = seq(0, 10, by = 2))

# clean_df sumamrise plot ####

predation_clean %>% 
  group_by(band) %>% 
  summarise(mean_dish = mean(predation_dish),
    mean_stick = mean(predation_stick), 
    sd_dish = sd(predation_dish), # spread around the mean
    sd_stick = sd(predation_stick),
    el = first(el)) %>% 
  ggplot(aes(x = el, y = mean_dish))+
  geom_point(size = 6, aes(color = as.factor(band)))+
  geom_errorbar(aes(ymin = mean_dish - sd_dish, ymax = mean_dish+sd_dish))+
  theme(axis.title = element_text(size=24),
        panel.grid = element_blank(),
        plot.title = element_text(size=24),
        axis.text = element_text(size = 24),
        legend.text = element_text(size = 18),
        axis.ticks.length = unit(.25, 'cm'),
        legend.title = element_text(size = 20),
        strip.text.x = element_text(size = 20))+
  labs(color = "Band", 
    x = "Elevation", 
    y = "Mean dish predation (x/10)")+
  ylim(NA,10)
  
  
  # pivot_longer(!c(band,el),
  #   names_to = "summary",
  #   values_to = "Value") 



# seeds present dish plot ####
predation_clean %>% 
  ggplot(aes(x = el, y = present_d_ct))+
  geom_smooth(method = 'gam',
       formula = y ~s(x, k=4))+
  theme_bw() +
  xlab("Elevation (m)")+
  ylab("Seeds present on dish (10 max)")+
  labs(title = "Mica Creek Seed Predation - Petri Dish")+
  theme(axis.title = element_text(size=24),
        panel.grid = element_blank(),
        plot.title = element_text(size=24),
        axis.text = element_text(size = 24),
        legend.text = element_text(size = 18),
        axis.ticks.length = unit(.25, 'cm'),
        legend.title = element_text(size = 20),
        strip.text.x = element_text(size = 20))+
  scale_x_continuous(breaks = seq(1620, 2800, by = 160))+
  ylim(0,10)
