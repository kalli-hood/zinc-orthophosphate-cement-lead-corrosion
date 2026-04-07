## Total Lead model

# set up ------------------------------------------------------------------

library(ggplot2)
library(tidyverse)
library(mgcv)
library(gratia)

source("R/model/model-functions.R")


options(contrasts = c("contr.sum", "contr.poly"))
# import ------------------------------------------------------------------

pl <- read_csv("data/clean/pl_exp2_clean-ALLTIME.csv")


pl <- pl %>%
  mutate(switch = ifelse(date < cct_switch, "Before", "After"),
         type = factor(paste(main,pl))) %>%
  rename(value = conc_ppb)


model_in_cu <- make_model_input_galv(pl, "Cu", "Total") |>
  filter(value < 1000)


min_datenum <- min(model_in_cu$date_numeric)

model_in_cu <- model_in_cu %>%
  mutate(
    date_numeric = date_numeric - min_datenum
  ) 

# exploratory plot --------------------------------------------------------

# model_in_cu %>%
#   ggplot(aes(x = days, y = log_value, col = test_material)) +
#   geom_point()
# 

# Model 2: Days -----------------------------------------------------------

m_cu2 <- gamm(
  log_value ~
    main + test_material + inhibitor +
    s(yday, bs = "cc") +
   # s(days, m = 1) +
    s(days, by = test_material) +
    s(series, bs = "re"),
   # s(days, series, bs = "fs", m = 1),
  data = model_in_cu,
  correlation = corCAR1(form = ~ days | series),
  select = TRUE,
  method = "REML"
)

summary(m_cu2$gam)
draw(m_cu2$gam)
gam.check(m_cu2$gam)

p_est <- broom::tidy(m_cu2$gam, parametric = TRUE, conf.int = TRUE) %>%
  mutate(across(c(estimate, conf.low, conf.high), ~ exp(2*.x)))
sm_est <- broom::tidy(m_cu2$gam)


## write files -------------------------------------------------------------

save(m_cu2, file = "outputs/models/gam_cu_exp2.rds")
write_csv(p_est, "outputs/model_summaries/gam-cu-exp2_parametric-coefficients.csv")
write_csv(sm_est, "outputs/model_summaries/gam-cu-exp2_smooths.csv")
