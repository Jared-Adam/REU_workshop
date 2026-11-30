# packages ####
install.packages("tidyverse")
install.packages("palmerpenguins")
library(tidyverse)
library(palmerpenguins)
starwars

# help ####
?tidyverse
?dplyr
?select
?filter

# data ####
penguins
penguins_raw

as.data.frame(penguins)


colnames(penguins)

# select ####

penguins %>% 
  select(species, bill_length_mm, year)

penguins %>% 
  select(-sex)

penguins %>% 
  select(starts_with('b'))

# rename #### 
penguins %>% 
  select(species, bill_length_mm, year) %>% 
  rename(Species = species,
    "Year" = year)

# arrange ####
penguins %>% 
  select(species, bill_length_mm, year) %>% 
  arrange(bill_length_mm)

penguins %>% 
  select(species, bill_length_mm, year) %>% 
  arrange(desc(bill_length_mm))

# filter ####
penguins %>% 
  select(species, bill_length_mm, year) %>% 
  filter(year == 2007,
    bill_length_mm > mean(bill_length_mm)) 

penguins %>% 
  select(species, bill_length_mm, year) %>% 
  print(n = 20)

penguins %>% 
  select(species, bill_length_mm, year) %>% 
  filter(is.na(bill_length_mm))

penguins %>% 
  select(species, bill_length_mm, year) %>% 
  filter(year == 2007,
    bill_length_mm > mean(na.omit(bill_length_mm)))

penguins %>% 
  na.omit() %>% 
  select(species, bill_length_mm, year) %>% 
  filter(year == 2007,
    bill_length_mm > mean(bill_length_mm)) 

# mutate ####

?mutate

penguins %>%
  select(species, bill_depth_mm, year) %>% 
  mutate(new_column = case_when(species == "Adelie" ~ "x", .default = "y")) %>% 
  group_by(species) %>% 
  slice_head(n = 5)

