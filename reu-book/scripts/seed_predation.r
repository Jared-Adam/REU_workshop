# packages #####
library(tidyverse)
library(here)
library(janitor)
# data ####

teaching_seed.dir <- here('Data', '2026-10-28_TeachingDF.csv')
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
