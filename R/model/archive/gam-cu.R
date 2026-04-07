## Total Lead model

# set up ------------------------------------------------------------------

library(ggplot2)
library(tidyverse)
library(mgcv)
library(gratia)

source("R/model/model-functions.R")


options(contrasts = c("contr.sum", "contr.poly"))
# import ------------------------------------------------------------------

pl <- read_csv("data-clean/icpms_pipe_loop2.csv")

# model_in_cu <- make_model_input_galv(pl, "Cu", "Total") |>
#   mutate(across(c(main, test_material), ~ as.factor(.x)),
#          date_yday = lubridate::yday(date)) |>
#   filter(value > 0.4,
#          value < 1000,
#          date > "2024-03-01")
# 
# model_in_cu2 <- model_in_cu %>%
#   filter(test_material == 1)


model_in_cu <- make_model_input_galv(pl, "Cu", "Total") |>
  filter(
    value < 1000,
    date > "2024-03-01") #|>
# mutate(
#   series = as.factor(series)
# )

min_datenum <- min(model_in_cu$date_numeric)

model_in_cu <- model_in_cu %>%
  mutate(
    date_numeric = date_numeric - min_datenum
  )

model_in_cu2 <- model_in_cu %>%
  filter(test_material == "Cu-Pb")

# exploratory plot --------------------------------------------------------

# model_in_cu %>%
#   ggplot(aes(x = date, y = log_value, group = series)) +
#   geom_point()





# Model 1-------------------------------------------------------------------

m1 <- gamm(
  log_value ~
    main + test_material + inhibitor +
    s(yday, bs = "cc", k = 8) +
    s(date_numeric, bs = "tp") +     # global long-term trend
    s(date_numeric, series, bs = "fs", k= 6, m = 1) +
    s(post_days, bs = "tp", k = 6),
  # s(type, bs = "re") +
 #  s(series, bs = "re"),
  data = model_in_cu,
  correlation = corCAR1(form = ~ date_numeric | series),
  method = "REML"
)

summary(m1$gam)
draw(m1$gam)

#AIC(m2b, m2c)
gam.check(m1$gam)

broom::tidy(m1$gam, parametric = TRUE, conf.int = TRUE) %>%
  mutate(across(c(estimate, conf.low, conf.high), ~ exp(.x)))


acf(resid(m1$gam))


# Model 2: Days -----------------------------------------------------------

m2 <- gamm(
  log_value ~
    main + test_material + inhibitor +
    s(yday, bs = "cc", k = 10) +
    s(days, k = 12) +
    s(days, series, bs = "fs", m = 1),
  data = model_in_cu,
  correlation = corCAR1(form = ~ days | series),
  method = "REML"
)

summary(m2$gam)
draw(m2$gam)



# # Model -- based on Ben's -------------------------------------------------
# 
# m_cu <- mgcv::gamm(
#   log_value ~
#      main + test_material +
#     s(days, k = 15) +
#     s(date_yday, k = 18, bs = "cc") +
#     s(days, series, k =8, bs = "fs", m = 1) +
#     s(series, bs = "re"),
#   correlation = corCAR1(form = ~ days | series),
#   data = model_in_cu, 
#   method = "REML", 
#   select = TRUE
# )
# 
# 
# summary(m_cu$gam)
# draw(m_cu$gam)
# appraise(m_cu$gam)
# gam.check(m_cu$gam)
# acf(resid(m_cu$gam))
# 
# 
# write_rds(m_cu, file = "models/gam-cu.RDS")
# write_rds(model_in_cu, file = "data-clean/model-in/model_in_cu.RDS")
