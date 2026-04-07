
## pH investigation

# libraries ------------------------------------------------------------------

library(ggplot2)
library(tidyverse)
library(janitor)
library(mgcv)
library(gratia)


# setup -------------------------------------------------------------------

options(contrasts = c("contr.sum", "contr.poly"))


# import ------------------------------------------------------------------

ph_data <-read_csv("data/clean/ph_temp_data-all.csv") |>
  filter(exp == "Exp2")

design <- read_csv("data/clean/metadata.csv") %>%
  select(pl_num, cct_switch) %>%
  unique() %>%
  rename(replicate = pl_num)

ph_data <- ph_data %>%
  left_join(design, by = "replicate")

# prepare model in --------------------------------------------------------
model_in_e2 <- ph_data  %>%
  mutate(
    date = as.Date(date),
    time_wk = as.numeric(difftime(date, min(date), units = "weeks")),
    yday = yday(date),
    date_numeric = as.numeric(date),
    date_num = date_numeric - min(date_numeric),
    switch_numeric = as.numeric(as.Date(cct_switch)),
    days = date_numeric - switch_numeric,
    code = factor(code),
    switch = ifelse(days > 0, 1, 0),
    inhibitor = factor(inhibitor, levels = c("1:10ZnOP", "ZnOP")),
    # inhib_lvl = as.numeric(ifelse(inhibitor == "ZnOP", -1, 1))
    inhib_lvl = as.numeric(inhibitor),
    group = as.factor(case_when(
      replicate %in% c(1,2) ~ "A",
      replicate %in% c(3,4) ~ "B",
      replicate %in% c(5,6) ~ "C"
    ))
  )

## check inhibitor levels -- ZnOP should be -1, H3PO4 1
contrasts(model_in_e2$inhibitor)


# # from reactors -----------------------------------------------------------
# 
ph_cem <- ph_data %>%
#  filter(test_material == "Cement") %>%
 # select(date, pl_num, cct_switch, series, source, p_h) %>%
 # pivot_wider(id_cols = c(date:cct_switch), names_from = "source", values_from = p_h) %>%
 # clean_names() %>%
  ## water in buckets is lagged one week from reservoir samples due to change over.
 # arrange(date, pl_num) %>%
  mutate(
    lag_res = lag(res, n = 1),
    delta_pH = bucket - lag_res,
    date_numeric = as.numeric(as.Date(date)),
    switch_numeric = as.numeric(as.Date(cct_switch)),
    days = date_numeric - switch_numeric,
    date_num = date_numeric - min(date_numeric),
    pl_num = as.factor(pl_num),
    switch = ifelse(days > 0, 1, 0),
    post_days = ifelse(days >= 0, days, 0),
    inhibitor = ifelse(switch == 1, "1:10ZnOP", "1:1ZnOP"),
    group = as.factor(case_when(
      pl_num %in% c(1,2) ~ "A",
      pl_num %in% c(3,4) ~ "B",
      pl_num %in% c(5,6) ~ "C"
    ))
  )
#    # series = as.factor(series),
#    # source = as.factor(source)

# visualize ---------------------------------------------------------------

model_in_e2 %>%
  group_by(date_numeric, date_num, switch, inhibitor, group) %>%
  summarize(
    min = min(ph_out),
    max = max(ph_out),
    mean = mean(ph_out)
  ) %>%
  ggplot(aes(x = date_num, col = factor(inhibitor))) +
  geom_point(aes(y = mean)) +
  geom_linerange(aes(ymin = min, ymax = max)) +
 facet_wrap(~group, ncol = 1, strip.position = "right") +
  labs(y = "pH",
       col = "") +
  theme_bw()

# model -------------------------------------------------------------------



m_ph2 <- mgcv::gamm(
  log(ph_out) ~ 
    inhibitor + 
    s(date_numeric) +
    s(date_numeric, inhibitor, k=6, bs = "fs", m = 1) +
   s(replicate, bs = "re"),
  data = model_in_e2,
  method = "REML", 
  select = TRUE
)

summary(m_ph$gam)
draw(m_ph$gam)
appraise(m_ph$gam)
gam.check(m_ph$gam)
acf(resid(m_ph$gam))

# get estimates -----------------------------------------------------------

p_est <- broom::tidy(m_ph2$gam, parametric = TRUE, conf.int = TRUE) %>%
  mutate(across(c(estimate, conf.low, conf.high), ~exp(2*.x)))

sm_est <- broom::tidy(m_ph2$gam)


# write -------------------------------------------------------------------


save(m_ph2, file = "outputs/models/gam_ph_exp2.rds")
write_csv(p_est, "outputs/model_summaries/gam-ph-exp2_parametric-coefficients.csv")
write_csv(sm_est, "outputs/model_summaries/gam-ph-exp2_smooths.csv")


# predict -----------------------------------------------------------------

library(paletteer)
library(wesanderson)

palette <- wesanderson::wes_palette("Zissou1", 6, "continuous")

newdat <- ph_cem %>%
  group_by(pl_num, switch_numeric) %>%
  nest() %>%
  ungroup() %>%
  mutate(
    date_numeric = map(data, ~ with(.x, seq(min(date_numeric),  max(date_numeric))))
  ) %>%
  unnest(date_numeric) %>%
  select(-data) %>%
  mutate(
    days = date_numeric - switch_numeric,
    date_num = date_numeric - min(date_numeric),
    switch = ifelse(days > 0, 1, 0),
    inhibitor = ifelse(switch == 1, "1:10ZnOP", "1:1ZnOP")
  ) %>%
  fitted_values(m_ph$gam, data = ., ci = 0.05)

summary_pred <- newdat %>%
  mutate(group = as.factor(case_when(
    pl_num %in% c(1,2) ~ "A",
    pl_num %in% c(3,4) ~ "B",
    pl_num %in% c(5,6) ~ "C"
  ))) %>%
  group_by(date_numeric, date_num, inhibitor, switch, group) %>%
  summarize(
    min = min(.lower_ci),
    max = max(.upper_ci),
    median = mean(.fitted)
  ) %>%
  ungroup()

# p1 + 
#   geom_ribbon(data = summary_pred,
#               aes(min = min, ymax = max, group = factor(inhibitor),
#               fill = factor(inhibitor), col = NULL), alpha = 0.2) +
#   geom_line(data = summary_pred,
#             aes(y = median, group = factor(inhibitor))) +
#   labs(fill = NULL) +
#   scale_colour_manual(values = c(palette[4], palette[1])) +
#   scale_fill_manual(values = c(palette[4], palette[1]))

plotdat <- ph_cem %>%
  group_by(date_numeric, date_num, switch, inhibitor, group) %>%
  summarize(
    min = min(bucket),
    max = max(bucket),
    mean = mean(bucket)
  )


summary_pred %>%
  ggplot(aes(x = date_num, group = group)) +
  geom_ribbon(aes(min = min, ymax = max,
                  fill = factor(inhibitor)), alpha = 0.2) +
  geom_line(aes(y = median, col = factor(inhibitor))) +
  geom_point(data = plotdat, 
             aes(x = date_num, y = mean, 
                 col = factor(inhibitor))) +
  geom_linerange(data = plotdat, 
                 aes(ymin = min, ymax = max,
                     col = factor(inhibitor))) +
  facet_wrap(~group, ncol = 1, strip.position = "right") +
  scale_colour_manual(values = c(palette[4], palette[1])) +
  scale_fill_manual(values = c(palette[4], palette[1])) +
  labs(y = "pH", x = "Days",
       col = "", fill = "") +
  theme_bw() +
  theme(text = element_text(face = "bold", size = 12),
        legend.position = "top")
  # geom_line(data = newdat,
  #           aes(y = .fitted, group = pl_num))


ph_cem %>%
  group_by(date_numeric, date_num, switch, inhibitor, group) %>%
  summarize(
    min = min(bucket),
    max = max(bucket),
    mean = mean(bucket)
  ) %>%
  ggplot(aes(x = date_num, col = factor(inhibitor))) +
  geom_point(aes(y = mean)) +
  geom_linerange(aes(ymin = min, ymax = max)) +
  facet_wrap(~group, ncol = 1, strip.position = "right") +
  labs(y = "pH", 
       col = "") +
  theme_bw()

# ggplot(data = ph_cem, 
#        aes(x = days, col = pl_num)) +
#   geom_point(aes(y = bucket), alpha = 0.5) +
#   geom_line(data = newdat,
#             aes(y = .fitted)) +
#   scale_colour_manual(values = palette) +
#   labs(y = "pH", x = "Days (relative to inhibitor switch") +
#   theme_bw() +
#   theme(legend.position = "none")

