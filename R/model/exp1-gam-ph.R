
# descrip -----------------------------------------------------------------

# this file models reactor pH from experiment 1

# libraries ---------------------------------------------------------------

library(tidyverse)
library(lme4)
library(nlme)
library(mgcv)
library(gratia)

options(contrasts = c("contr.sum", "contr.poly"))


# import ------------------------------------------------------------------
dat <- read_csv("data/clean/ph_temp_data-all.csv") |>
  filter(exp == "Exp1")


# prepare model in --------------------------------------------------------
model_in_e1 <- dat %>%
  mutate(
    date = as.Date(date),
    time_wk = as.numeric(difftime(date, min(date), units = "weeks")),
    yday = yday(date),
    date_numeric = as.numeric(date),
    date_num = date_numeric - min(date_numeric),
    code = factor(code),
   inhibitor = factor(inhibitor, levels = c("H3PO4", "ZnOP")),
  # inhib_lvl = as.numeric(ifelse(inhibitor == "ZnOP", -1, 1))
  inhib_lvl = as.numeric(inhibitor)
  )

## check inhibitor levels -- ZnOP should be -1, H3PO4 1
contrasts(model_in_e1$inhibitor)

# quick plot --------------------------------------------------------------

model_in_e1 %>%
  group_by(date, inhibitor) %>%
  summarize(mean_ca = mean(ph_out)) %>%
  ungroup() %>%
  ggplot(aes(date, mean_ca, colour = inhibitor)) +
  geom_line(alpha = 0.6) +
  geom_point(size = 2) +
  scale_y_log10() +
  labs(
    y = "Calcium (ppb)",
    x = "Date",
    colour = "Inhibitor"
  ) +
  theme_bw()

# GAM: pH -----------------------------------------------------------------

m_ph1 <- gam(
  log(ph_out) ~ inhibitor + 
    s(date_num) +
    s(date_num, inhibitor, bs = "fs", m = 1),
  data = model_in_e1,
  method = "REML"
)

summary(m_ph1)
draw(m_ph1)


# get estimates -----------------------------------------------------------

p_est <- broom::tidy(m_ph1, parametric = TRUE, conf.int = TRUE) %>%
  mutate(across(c(estimate, conf.low, conf.high), ~exp(2*.x)))

sm_est <- broom::tidy(m_ph1, conf.int = TRUE)

# write -------------------------------------------------------------------


save(m_ph1, file = "outputs/models/gam_ph_exp1.rds")
write_csv(p_est, "outputs/model_summaries/gam-ph-exp1_parametric-coefficients.csv")
write_csv(sm_est, "outputs/model_summaries/gam-ph-exp1_smooths.csv")

