## Total Lead model

# set up ------------------------------------------------------------------

library(ggplot2)
library(tidyverse)
library(mgcv)
library(gratia)

source("R/model/model-functions.R")

options(contrasts = c("contr.sum", "contr.poly"))
# import ------------------------------------------------------------------


## NEW IMPORT
pl <- read_csv("data/clean/pl_exp2_clean-ALLTIME.csv")

pl <- pl %>%
  mutate(switch = ifelse(date < cct_switch, "Before", "After"),
         type = factor(paste(main,pl))) %>%
  rename(value = conc_ppb)

model_in_pb <- make_model_input_galv(pl, "Pb", "Total") |>
  filter(
    value < 1000,
    # date > "2024-03-01"
  )

min_datenum <- min(model_in_pb$date_numeric)

model_in_pb <-  model_in_pb %>%
  mutate(
    date_numeric = date_numeric - min_datenum
  )

# exploratory plot --------------------------------------------------------

# model_in_pb %>%
#   ggplot(aes(x = date, y = log_value, group = series)) +
#   geom_point()

# Model ---------------------------------------------

m_pb2 <- gamm(
  log_value ~
    main + test_material + inhibitor +
    s(days, m =1) +
    s(series, bs = "re") +
    s(yday, bs = "cc"),
  data = model_in_pb,
  correlation = corCAR1(form = ~ days | series),
  method = "REML"
)

summary(m_pb2$gam)
draw(m_pb2$gam)
gam.check(m_pb2$gam)

appraise(m_pb2$gam)
acf(resid(m_pb2$gam))


# get coefs ---------------------------------------------------------------

p_est <- broom::tidy(m_pb2$gam, parametric = TRUE, conf.int = TRUE) %>%
  mutate(across(c(estimate, conf.low, conf.high), ~ exp(2*.x)))
sm_est <- broom::tidy(m_pb2$gam)


# write files -------------------------------------------------------------

save(m_pb2, file = "outputs/models/gam_pb_exp2.rds")
write_csv(p_est, "outputs/model_summaries/gam-pb-exp2_parametric-coefficients.csv")
write_csv(sm_est, "outputs/model_summaries/gam-pb-exp2_smooths.csv")

