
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
  mutate(
   # lag_res = lag(res, n = 1),
   # delta_pH = bucket - lag_res,
    date_numeric = as.numeric(as.Date(date)),
    switch_numeric = as.numeric(as.Date(cct_switch)),
    days = date_numeric - switch_numeric,
    date_num = date_numeric - min(date_numeric),
    replicate = as.factor(replicate),
    switch = ifelse(days > 0, 1, 0),
    post_days = ifelse(days >= 0, days, 0),
    inhibitor = ifelse(switch == 1, "1:10ZnOP", "ZnOP"),
    group = as.factor(case_when(
      replicate %in% c(1,2) ~ "A",
      replicate %in% c(3,4) ~ "B",
      replicate %in% c(5,6) ~ "C"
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

summary(m_ph2$gam)
draw(m_ph2$gam)
appraise(m_ph2$gam)
gam.check(m_ph2$gam)
acf(resid(m_ph2$gam))

# get estimates -----------------------------------------------------------

p_est <- broom::tidy(m_ph2$gam, parametric = TRUE, conf.int = TRUE) %>%
  mutate(across(c(estimate, conf.low, conf.high), ~exp(2*.x)))

sm_est <- broom::tidy(m_ph2$gam)


# write -------------------------------------------------------------------


save(m_ph2, file = "outputs/models/gam_ph_exp2.rds")
write_csv(p_est, "outputs/model_summaries/gam-ph-exp2_parametric-coefficients.csv")
write_csv(sm_est, "outputs/model_summaries/gam-ph-exp2_smooths.csv")


