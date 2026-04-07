## This is a setup file, intended to be called from one of the 
## scripts making figures

# libraries ---------------------------------------------------------------

library(dplyr)
library(tidyr)
library(ggplot2)
library(purrr)
library(mgcv)
library(gratia)
library(stringr)
library(data.table)
library(wesanderson)
library(PNWColors)
library(lubridate)

palette <- wesanderson::wes_palette("Zissou1", 8, "continuous")
pal2 <- palette[c(1,8)]
pal2r <- palette[c(8,1)]
pal22 <- palette[c(6,2)]
alpha <- .3


# functions ---------------------------------------------------------------

# --- Helper: classify derivatives into sig = 1/0 ---
compute_sig <- function(df) {
  df %>%
    mutate(
      lower = .estimate - 1.96 * .se,
      upper = .estimate + 1.96 * .se,
      sig   = ifelse(lower > 0, 1,
                     ifelse(upper < 0, -1, 0))
    )
}

compute_sig_deriv <- function(df) {
  df %>%
    mutate(
      sig   = ifelse(.lower_ci > 0, 1,
                     ifelse(.upper_ci < 0, -1, 0))
    )
}
# --- Helper: add run IDs to break lines when sig flips ---
add_sig_runs <- function(df) {
  df %>%
    arrange(series, days_rel) %>%
    group_by(series) %>%
    mutate(sig_run = rleid(sig)) %>%
    ungroup()
}




# import ------------------------------------------------------------------

source("R/model/exp2-gam-pb.R")
#model_in_pb <- readRDS("data-clean/model-in/model-in-pb-NEW.RDS")
#m_pb <- readRDS("outputs/models/m_pb.RDS")

m_pb = m_pb2

# setup -------------------------------------------------------------------

#pal <- wes_palette("Zissou1", type = "discrete")


# # get switch dates 
switch_date <- model_in_pb %>%
  group_by(series) %>%
  summarize(date_switch_numeric = min(date_switch_numeric)) %>%
  ungroup()

# s1 <- unique(switch_date$date_switch_numeric)[1]
# s2 <- unique(switch_date$date_switch_numeric)[2]
# s3 <- unique(switch_date$date_switch_numeric)[3]



# min_datenum <- model_in_pb %>%
#   group_by(series) %>%
#   summarise(min(days)) %>%
#   ungroup()


# create a new DF to generate predictions

newdat <- model_in_pb |>
  group_by(main, test_material, type, series) |>
  nest() |>
  ungroup() |>
  left_join(switch_date, by = "series") |>
  # build grid of input values
  mutate(
    date_numeric = map(data, ~ with(.x, seq(min(date_numeric),  max(date_numeric))))
   # days = map(data, ~ with(.x, seq(min(days),  max(days))))
  ) |>
  unnest(date_numeric) |>
  select(-data) |>
  arrange(date_numeric) |>
  mutate(
    date_num = date_numeric + min_datenum,
    date = as.Date(date_num),
    days = date_num - date_switch_numeric,
    inhibitor = factor(ifelse(days <= 0, "1:1ZnOP", "1:10ZnOP")),
    inhibitor = relevel(inhibitor, ref = "1:10ZnOP"),
    post_days = ifelse(days > 0, days, 0),
    type = factor(type, levels = c("Cast Iron 1", "PVC 2", "Cast Iron 3", "PVC 4", "Cast Iron 5", "PVC 6")),
    yday = lubridate::yday(date)) |>
  fitted_values(m_pb$gam, data = _, ci = 0.95) |>     # predict from model using input grid
  mutate(across(c(.fitted, .lower_ci, .upper_ci), exp),
         year = factor(year(date)),
         grp = interaction(series, year)
         )   # back-transform predictions



# get smooths -------------------------------------------------------------

 global_smooth <- smooth_estimates(m_pb$gam, select = "s(days)") %>%
#global_smooth <- smooth_estimates(m_pb$gam, select = "s(days)") %>%
  compute_sig() %>%
   arrange(days) %>%
 # arrange(days) %>%
  mutate(sig_run = rleid(sig),
         sig = factor(sig, levels = c("-1", "0", "1"),
                      labels = c("<0", "0", ">0")),
       # days = (date_numeric + min_datenum) - s2,
       # date = date_numeric + min_datenum,
       # date = as.Date(date),
         smooth = "Global")

seasonal_smooth <- smooth_estimates(m_pb$gam, select = "s(yday)") %>%
  compute_sig() %>%
  arrange(yday) %>%
  mutate(sig_run = rleid(sig),
         sig = factor(sig, levels = c("-1", "0", "1"),
                      labels = c("<0", "0", ">0")),
         smooth = "Seasonal")

#


# first derivatives -------------------------------------------------------

deriv1 <- derivatives(m_pb$gam, select = "s(days)", n = 90) %>%
  compute_sig_deriv() %>%
  arrange(days) %>%
  # arrange(days) %>%
  mutate(sig_run = rleid(sig),
         sig = factor(sig, levels = c("-1", "0", "1"),
                      labels = c("<0", "0", ">0")),
         # days = (date_numeric + min_datenum) - s2,
         # date = date_numeric + min_datenum,
         # date = as.Date(date),
         deriv = "Global")

deriv2 <- derivatives(m_pb$gam, select = "s(yday)") %>%
  compute_sig_deriv() %>%
  arrange(yday) %>%
  # arrange(days) %>%
  mutate(sig_run = rleid(sig),
         sig = factor(sig, levels = c("-1", "0", "1"),
                      labels = c("<0", "0", ">0")),
         # days = (date_numeric + min_datenum) - s2,
         # date = date_numeric + min_datenum,
         # date = as.Date(date),
         deriv = "Seasonal")

# Time series (v1) --------------------------------------------------------
## by days
ts_pb <-
  ggplot() +
    annotate("rect",
             xmax = as.Date(0), xmin = -Inf, ymin = 0.1, ymax = Inf,
             fill = "grey70", alpha = 0.3) +
  geom_ribbon(data = newdat, 
              aes(x = days, ymin = .lower_ci, ymax = .upper_ci,
                  group = grp, fill = test_material),
              alpha = 0.2) +
  geom_line(data = newdat, 
            aes(x = days, y = .fitted,
                group = grp, col = test_material)) +
  geom_vline(xintercept = 0, linetype = 3) +
  facet_wrap( ~ type,
              ncol = 2,
              labeller = labeller(type = as_labeller(
                c("Cast Iron 1" = "Rack 1 (Cast Iron)",
                  "PVC 2" = "Rack 2 (PVC)",
                  "Cast Iron 3" = "Rack 3 (Cast Iron)",
                  "PVC 4" = "Rack 4 (PVC)",
                  "Cast Iron 5" = "Rack 5 (Cast Iron)",
                  "PVC 6" = "Rack 6 (PVC)")
              ))) +
  scale_y_log10(breaks = c(0.1, 1, 10, 100, 1000),
                labels = c("0.1", "1", "10", "100", "1000")) +
  # scale_x_continuous(breaks = c(-60, -30, 0, 30, 60)) +
  # scale_colour_manual(labels = c("Pb", "Cu-Pb"), values = c("navy", "brown")) +
  scale_color_manual(#labels = c("Pb", "Cu-Pb"), 
                     values = pal2r) +
  scale_fill_manual(#labels = c("Pb", "Cu-Pb"), 
                    values = pal2r) +
  labs(col = "", fill = "", 
       y = "Pb (µg/L)", x = "Days (relative to switch)") +
  theme_bw() +
  theme(legend.position = "top")



# Global Smooth -----------------------------------------------------------

gs_pb <-
  ggplot(global_smooth,
       # aes(x = date, y = .estimate)) +
       aes(x = days, y = .estimate)) +
   geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2, fill="grey20") +
  geom_line() +
  geom_line(aes(col = factor(sig), group = sig_run)) +
  facet_wrap(~ smooth, strip.position = "right") +
  # scale_x_date(date_breaks = "4 months",
  #              date_labels = "%b-%Y") +
  scale_colour_manual(values = c(pal2[1], "black", pal2[2])) +
  #scale_colour_manual(values = c("black", pal2[2])) +
  labs(x="", 
       y="Partial effect", col = "") +
  theme_bw(base_size = 12) +
  theme(legend.position = "bottom", legend.text = element_text(size = 10),
        strip.text = element_text(size = 8),
        axis.text = element_text(size = 10))

# Seasonal smooth -----------------------------------------------------------
ss_pb <- 
    ggplot(seasonal_smooth,
       aes(x = yday, y = .estimate)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2, fill="grey20") +
  geom_line() +
  geom_line(aes(col = factor(sig), group = sig_run)) +
  scale_colour_manual(values = c(pal2[1], "black", pal2[2])) +
 # scale_colour_manual(values = c("black", pal2[2])) +
  facet_wrap(~ smooth, strip.position = "right") +
  scale_x_date(date_labels = "%b", 
               date_breaks = "2 months") +
  # scale_x_continuous(breaks = c(90, 182, 274),
  #                    labels = c("April", "July", "October")) +
  labs(x="", y="Partial effect", col = "") +
  theme_bw(base_size = 12) +
  theme(legend.position = "bottom", legend.text = element_text(size = 10),
        strip.text = element_text(size = 8),
        axis.text = element_text(size = 10))
  


# Global Deriv -----------------------------------------------------------

gd_pb <-
  ggplot(deriv1,
         aes(x = days, y = .derivative)) +
  geom_ribbon(aes(ymin = .lower_ci, ymax = .upper_ci), alpha = 0.2, fill="grey20") +
  geom_line() +
  geom_line(aes(col = factor(sig), group = sig_run)) +
  facet_wrap(~ deriv, strip.position = "right") +
  # scale_x_date(date_breaks = "4 months",
  #              date_labels = "%b-%Y") +
  scale_colour_manual(values = c(pal2[1], "black", pal2[2])) +
  #scale_colour_manual(values = c("black", pal2[2])) +
  labs(x="", 
       y="", col = "d[Pb]/dt") +
  theme_bw(base_size = 12) +
  theme(legend.position = "none", legend.text = element_text(size = 10),
        strip.text = element_text(size = 8),
        axis.text = element_text(size = 10))

sd_pb <- 
  ggplot(deriv2,
       aes(x = yday, y = .derivative)) +
  geom_ribbon(aes(ymin = .lower_ci, ymax = .upper_ci), alpha = 0.2, fill="grey20") +
  geom_line() +
  geom_line(aes(col = factor(sig), group = sig_run)) +
  facet_wrap(~ deriv, strip.position = "right") +
  # scale_x_date(date_breaks = "4 months",
  #              date_labels = "%b-%Y") +
  scale_colour_manual(values = c(pal2[1], "black", pal2[2])) +
  #scale_colour_manual(values = c("black", pal2[2])) +
  labs(x="", 
       y="", col = "d[Pb]/dt") +
  theme_bw(base_size = 12) +
  theme(legend.position = "bottom", legend.text = element_text(size = 10),
        strip.text = element_text(size = 8),
        axis.text = element_text(size = 10))
