
# descrip -----------------------------------------------------------------

# this file models calcium release from experiment 1

# libraries ---------------------------------------------------------------

library(tidyverse)
library(lme4)
library(nlme)
library(mgcv)
library(gratia)

options(contrasts = c("contr.sum", "contr.poly"))


# import ------------------------------------------------------------------
dat <- read.csv("data/clean/all_cem_reactor_dat.csv") |>
  mutate(
    date = as.Date(date),
    conc_ppb = as.numeric(conc_ppb),
    across(c(code, element), ~ as.factor(.x))
    )


# prepare model in --------------------------------------------------------
model_in_e1 <- dat %>%
  filter(exp == "Exp1",
         element == "Ca") %>%
  mutate(
    log_Ca = log(conc_ppb),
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

# model_in_e1 %>%
#   group_by(date, inhibitor) %>%
#   summarize(mean_ca = mean(conc_ppb)) %>%
#   ungroup() %>%
#   ggplot(aes(date, mean_ca, colour = inhibitor)) +
#   geom_line(alpha = 0.6) +
#   geom_point(size = 2) +
#   scale_y_log10() +
#   labs(
#     y = "Calcium (ppb)",
#     x = "Date",
#     colour = "Inhibitor"
#   ) +
#   theme_bw()

# GAM ---------------------------------------------------------------------

m_ca1 <- gam(
  log_Ca ~ inhibitor +
    s(date_num) +
    s(date_num, inhibitor, bs = "fs", m = 1),
  data = model_in_e1,
  method = "REML"
)

summary(m_ca1)

draw(m_ca1)
appraise(m_ca1)


# get estimates -----------------------------------------------------------

p_estimates <- broom::tidy(m_ca1, parametric = TRUE, conf.int = TRUE) %>%
  mutate(across(c(estimate, conf.low, conf.high), ~exp(2*.x)))

sm_estimates <- broom::tidy(m_ca1, conf.int = TRUE)

# write files -------------------------------------------------------------

save(m_ca1, file = "outputs/models/gam_ca_exp1.rds")
write_csv(p_estimates, "outputs/model_summaries/gam-ca-exp1_parametric-coefficients.csv")
write_csv(sm_estimates, "outputs/model_summaries/gam-ca-exp1_smooths.csv")
