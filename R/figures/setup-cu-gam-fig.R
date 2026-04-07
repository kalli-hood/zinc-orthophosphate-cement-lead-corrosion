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
pal4 <- palette[c(8,7,1,2)]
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

source("R/model/exp2-gam-cu.R")
#model_in_pb <- readRDS("data-clean/model-in/model-in-pb-NEW.RDS")
#m_pb <- readRDS("outputs/models/m_pb.RDS")


# # get switch dates 
switch_date <- model_in_cu %>%
  group_by(series) %>%
  summarize(date_switch_numeric = min(date_switch_numeric)) %>%
  ungroup()


# create a new DF to generate predictions

newdat <- model_in_cu |>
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
  fitted_values(m_cu2$gam, data = _, ci = 0.95) |>     # predict from model using input grid
  mutate(across(c(.fitted, .lower_ci, .upper_ci), exp),
         year = factor(year(date)),
         grp = interaction(series, year)) #%>%   # back-transform predictions



# get smooths -------------------------------------------------------------

 #global_smooth <- smooth_estimates(m_cu$gam, select = "s(date_numeric)") %>%
global_smooth_cu <- smooth_estimates(m_cu2$gam, select = "s(days):test_materialCu-Pb") %>%
  compute_sig() %>%
  arrange(days) %>%
  mutate(sig_run = rleid(sig),
         sig = factor(sig, levels = c("-1", "0", "1"),
                      labels = c("<0", "0", ">0")),
         smooth = "Global - Cu-Pb")

global_smooth_cu <- smooth_estimates(m_cu2$gam, select = "s(days):test_materialPb") %>%
  compute_sig() %>%
  arrange(days) %>%
  mutate(sig_run = rleid(sig),
         sig = factor(sig, levels = c("-1", "0", "1"),
                      labels = c("<0", "0", ">0")),
         smooth = "Global - Pb")

global_smooth <- rbind(global_smooth_cu, global_smooth_cu)

seasonal_smooth <- smooth_estimates(m_cu2$gam, select = "s(yday)") %>%
  compute_sig() %>%
  arrange(yday) %>%
  mutate(sig_run = rleid(sig),
         sig = factor(sig, levels = c("-1", "0", "1"),
                      labels = c("<0", "0", ">0")),
         smooth = "Seasonal")


# derivatives -------------------------------------------------------------


deriv1 <- derivatives(m_cu2$gam, select = "s(days):test_materialCu-Pb", n = 90) %>%
  compute_sig_deriv() %>%
  arrange(days) %>%
  # arrange(days) %>%
  mutate(sig_run = rleid(sig),
         sig = factor(sig, levels = c("-1", "0", "1"),
                      labels = c("<0", "0", ">0")),
         # days = (date_numeric + min_datenum) - s2,
         # date = date_numeric + min_datenum,
         # date = as.Date(date),
         deriv = "Global:Cu-Pb")

deriv2 <- derivatives(m_cu2$gam, select = "s(days):test_materialPb", n = 90) %>%
  compute_sig_deriv() %>%
  arrange(days) %>%
  # arrange(days) %>%
  mutate(sig_run = rleid(sig),
         sig = factor(sig, levels = c("-1", "0", "1"),
                      labels = c("<0", "0", ">0")),
         # days = (date_numeric + min_datenum) - s2,
         # date = date_numeric + min_datenum,
         # date = as.Date(date),
         deriv = "Global:Pb")

deriv <- rbind(deriv1, deriv2)

deriv3 <- derivatives(m_cu2$gam, select = "s(yday)") %>%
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


### PLOTS

# Time series (v1) --------------------------------------------------------
## by days
 
newdat2 <- newdat %>%
  mutate(rep = case_when(
    type %in% c("Cast Iron 1", "PVC 2") ~ "B",
    type %in% c("Cast Iron 3", "PVC 4") ~ "A",
    type %in% c("Cast Iron 5", "PVC 6") ~ "C"
  )) %>%
   group_by(days, test_material, rep, year) %>%
   summarise(
     fit = median(.fitted, na.rm = TRUE),
     low = min(.lower_ci, na.rm = TRUE),
     hi = max(.upper_ci, na.rm = TRUE)
   ) %>%
   ungroup() %>%
   filter(
   #  type %in% c("CI 3", "PVC2"),
     days > -750,
     days < 90
    ) %>%
   mutate(
    # grp = interaction(test_material, type, year),
      grp2 = interaction(test_material, rep, year)
   )
 
ts_cu <- 
  ggplot() +
    annotate("rect",
             xmax = as.Date(0), xmin = -Inf, ymin = 1, ymax = Inf,
             fill = "grey70", alpha = 0.3) +
    geom_ribbon(data = newdat2,
                #aes(x = days, ymin = .lower_ci, ymax = .upper_ci,
                aes(x = days, ymin = low, ymax = hi,
                    group = grp2,
                    fill = test_material),
                alpha = 0.2) +
      geom_line(data = newdat2,
                aes(x = days, y = fit,
                    group = grp2, 
                    col = test_material)) +
    geom_vline(xintercept = 0, linetype = 3) +
     facet_wrap(~rep, ncol = 1, 
                strip.position = "right") +
    scale_y_log10() +
    scale_color_manual(values = pal2r) +
    scale_fill_manual(values = pal2r) +
    labs(col = "", fill = "",
         y = "Cu (µg/L)", x = "Days (relative to switch)") +
    theme_bw() +
    theme(legend.position = "top")
   #geom_vline(xintercept = 0, linetype = 3)


# Global Smooth -----------------------------------------------------------

gs_cu <-
  ggplot(global_smooth,
       aes(x = days, y = .estimate)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2, fill="grey20") +
  geom_line(aes(group = smooth)) +
  geom_line(aes(col = factor(sig), group = sig_run)) +
  facet_wrap(~ smooth, ncol = 1, strip.position = "right") +
  scale_colour_manual(values = c(pal2[1], "black", pal2[2])) +
 # scale_colour_manual(values = c("black", pal2[2])) +
  labs(x="", 
       y="Partial effect", col = "") +
  theme_bw(base_size = 12) +
  theme(legend.position = "bottom", legend.text = element_text(size = 10),
        strip.text = element_text(size = 8),
        axis.text = element_text(size = 10))

# Seasonal smooth -----------------------------------------------------------
ss_cu <- 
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



# Derivs ------------------------------------------------------------------


gd_cu <-
  ggplot(deriv,
         aes(x = days, y = .derivative)) +
  geom_ribbon(aes(ymin = .lower_ci, ymax = .upper_ci), alpha = 0.2, fill="grey20") +
  geom_line() +
  geom_line(aes(col = factor(sig), group = sig_run)) +
  facet_wrap(~ deriv, strip.position = "right", ncol = 1) +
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

sd_cu <- 
  ggplot(deriv3,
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


# summary plot ------------------------------------------------------------

summary <- model_in_cu %>%
  filter(days > -100, days < 100) %>%
  mutate(
    window = case_when(
      days < -50 ~"A: 50-100 Pre Switch",
      days > -50 & days <= 0 ~ "B: 0-50 Pre Switch",
      days > 0 & days < 50 ~ "C: 1-50 Post Switch",
      days > 50 ~ "D: 50-100 Post Switch"
    ),
    grp = as.ordered(paste(test_material, main, sep = " : "))
  ) 


p1 <- summary %>%
  ggplot() +
  geom_boxplot(aes(x = factor(inhibitor), y = value, 
                   fill = grp, col = grp),
               alpha = 0.4) +
  scale_y_log10() +
  coord_flip() +
  scale_colour_manual(values = pal4, guide = guide_legend(nrow = 1)) +
  scale_fill_manual(values = pal4, guide = guide_legend(nrow = 1)) +
  labs(x = "", y = "Cu (µg/L)",
       col = NULL, fill = NULL) +
  theme_bw() +
  theme(legend.position = "bottom",
        axis.text = element_text(size = 12, face = "bold"),
        axis.title.x = element_text(size = 12, face = "bold"),
        legend.text = element_text(size = 10, face = "bold"))

