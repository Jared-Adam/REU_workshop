# packages 

library(tidyverse)
library(janitor)
library(here)

# naming
clean_df <- X2026
raw_df <- X2026_teaching 

# elevation 

clean_elevation <- clean_df %>% 
  mutate(elevation = case_when(band == '1' ~ '5400',
    band == '2' ~ '6150',
    band == '3' ~ '6320', 
    band == '4' ~ '6720', 
    band == '5' ~ '7200', 
    band == '6' ~ '7900', 
    band == '7' ~ '8200', 
    band == '8' ~ '8370', 
    band == '9' ~ '8800', 
    band == '10' ~ '9150')) %>% 
  relocate(date_out, date_in, elevation) %>% 
  mutate(elevation = as.numeric(elevation)) %>% 
  mutate(elevation = elevation*0.3)

seed_dish_predation <- clean_elevation %>% 
  mutate(dish_without_pred = present_d_ct - chewed_d_ct) %>% 
  relocate(dish_without_pred) %>% 
  mutate(dish_with_pred = 10 - dish_without_pred) %>% 
  relocate(dish_with_pred)


?ggplot

ggplot(seed_dish_predation, aes(x = elevation, y = dish_with_pred))+
  geom_point(size=6)+
  geom_smooth(method = "lm")


# summary 
seed_dish_predation %>%
  group_by(band) %>% 
  summarize(mean_dish = mean(dish_with_pred),
    sd_dish = sd(dish_with_pred),
    elevation = first(elevation))
# plot this for sharing 

