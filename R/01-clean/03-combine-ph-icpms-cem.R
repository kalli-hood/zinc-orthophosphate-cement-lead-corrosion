# This file merges datasets

# library -----------------------------------------------------------------

library(readxl)
library(tidyverse)
library(cwrshelpr)
library(janitor)


# data --------------------------------------------------------------------


cement_all <- read_csv("data/clean/cement_all_clean.csv") |>
  rename(replicate = pl)
ph_temp_all <- read_csv("data/clean/ph_temp_data-all.csv")


# weekly temp -------------------------------------------------------------


ph_temp_weekly <- ph_temp_all %>%
  mutate(week = floor_date(date, unit = "week")) %>%
  group_by(exp, code, inhibitor, week) %>%
  summarise(
    temp_out = mean(temp_out, na.rm = TRUE),
    ph_out   = mean(ph_out, na.rm = TRUE),
    .groups  = "drop"
  )

# merge icpms & ph, temp data ---------------------------------------------

# data_cement_reactor <- left_join(cement_all, ph_temp_all,
#                                  by = c("code", "date", "inhibitor", 
#                                         "exp")) |>
#   drop_na(conc_ppb)

data_cement_reactor <- cement_all %>%
  filter(element == "Ca") %>%
  mutate(week = floor_date(date, unit = "week")) %>%
  left_join(
    ph_temp_weekly,
    by = c("exp", "code", "inhibitor", "week")
  ) %>%
  drop_na(conc_ppb)


# save --------------------------------------------------------------------

write_csv(data_cement_reactor, "data/clean/all_cem_reactor_dat.csv")


