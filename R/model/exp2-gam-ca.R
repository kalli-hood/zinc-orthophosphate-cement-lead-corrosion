
# descrip -----------------------------------------------------------------

# This file models total calcium from the reactors in Experiment B with
## a generalized additive model. The preliminary/ exploratory models not 
## included in the final manuscript are commented out, but appended
## at the end of the file.

# libraries ---------------------------------------------------------------

library(tidyverse)
library(lme4)
library(nlme)
library(mgcv)
library(gratia)

 options(contrasts = c("contr.sum", "contr.poly"))

# import ------------------------------------------------------------------
dat <- read_csv("data/clean/all_cem_reactor_dat.csv") |>
  filter(exp == "Exp2") %>%
  mutate(
    conc_ppb = as.numeric(conc_ppb),
    log_Ca = log(conc_ppb),
    influent_conc_ppb = as.numeric(influent_conc_ppb),
    code = factor(code),
    conc_ppb = ifelse(conc_ppb < influent_conc_ppb, influent_conc_ppb, conc_ppb),
  yday = yday(date)
    ) %>%
  filter(yday > 105)

metadata <- read.csv("data/clean/metadata.csv") |>
  select(pl_num, cct_switch) |>
  distinct() |>
  rename(replicate = pl_num) |>
  mutate(cct_switch = as.Date(cct_switch))

# Data prep ------------------------------------------------------

## use baseline parametric test to evaluate switch
model_in <- dat %>%
  left_join(metadata, by = "replicate") %>%
  mutate(
    rep = case_when(
      replicate %in% c(1,2) ~ "A",
      replicate %in% c(3,4) ~ "B",
      replicate %in% c(5,6) ~ "C"
    ),
    date_num = as.numeric(date),
    switch_num = as.numeric(cct_switch),
    post_switch = ifelse(date_num < switch_num, 0, 1)
  ) %>%
  select(date, date_num, switch_num, cct_switch, post_switch, inhibitor,
         code, rep, conc_ppb, ph_out, temp_out)

# Prep for LMER & GAMM
model_in2 <- model_in %>%
  select(date, date_num, switch_num, code, rep, inhibitor, conc_ppb) %>%
  mutate(week = isoweek(date),
         week = week - min(week),
         days = date_num - switch_num,
         date_num = date_num - min(date_num),
         yday = yday(date),
         code = factor(code),
         rep = factor(rep),
         inhibitor = factor(inhibitor, levels = c("1:10ZnOP", "ZnOP")),
         # inhib_lvl = as.numeric(ifelse(inhibitor == "ZnOP", -1, 1))
         inhib_lvl = as.numeric(inhibitor)
  )

# Using orthogonal coding so ZnOP is the "low level" @ -1
contrasts(model_in2$inhibitor) 
contrasts(model_in2$rep)

# Model 3: GAMM -----------------------------------------------------------

m_ca2 <- gam(
  log(conc_ppb) ~ 
    inhibitor + 
    s(date_num) +
    s(date_num, inhibitor, bs = "fs", k=4, m=1) +
     s(code, bs = "re"), 
  data = model_in2
)

summary(m_ca2)
draw(m_ca2)


p_est <- broom::tidy(m_ca2, parametric = TRUE, conf.int = TRUE) %>%
  mutate(across(c(estimate, conf.low, conf.high), ~ exp(2*.x)))

sm_est <- broom::tidy(m_ca2)

### Diagnostics
 gam.check(m_ca2)

# write -------------------------------------------------------------------
 
 
save(m_ca2, file = "outputs/models/gam_ca_exp2.rds")
write_csv(p_est, "outputs/model_summaries/gam-ca-exp2_parametric-coefficients.csv")
write_csv(sm_est, "outputs/model_summaries/gam-ca-exp2_smooths.csv")
 
 

# Sensitivity Analysis ----------------------------------------------------

### Sensitivity:
# 
# m3_rep <- gam(
#   log(conc_ppb) ~ inhibitor +
#     s(date_num, k=6) +
#     s(date_num, inhibitor, bs="fs", k=6, m=1) +
#     s(rep, bs="re") +
#     s(code, bs="re"),
#   data = model_in2
# )
# summary(m3_rep)


# Model 1: Paired Rank Sum ------------------------------------------------
# 
# model_in1 <- model_in %>%
#   group_by(code, rep, post_switch) %>%
#   summarise(
#     mean = mean(conc_ppb, na.rm = TRUE)
#   ) %>%
#   ungroup() %>%
#   pivot_wider(names_from = post_switch, values_from = mean,
#               names_prefix = "switch") %>%
#   mutate(diff = switch1 - switch0)

# wilcox.test(
#   model_in1$switch0,
#   model_in1$switch1,
#   paired = TRUE,
#   exact = FALSE
# )
# 
# median(model_in1$diff)


# Model 2: Linear Mixed Effects Model -------------------------------------
##  This accounts for the correlation of the weekly repeated measurements
## within each replicate

# model_in2 <- model_in %>%
#   select(date, date_num, switch_num, code, rep, inhibitor, conc_ppb) %>%
#   mutate(week = isoweek(date),
#          week = week - min(week),
#          days = date_num - switch_num,
#          date_num = date_num - min(date_num),
#          yday = yday(date),
#          code = factor(code),
#          rep = factor(rep),
#          inhibitor = factor(inhibitor, levels = c("1:10ZnOP", "ZnOP")),
#          # inhib_lvl = as.numeric(ifelse(inhibitor == "ZnOP", -1, 1))
#          inhib_lvl = as.numeric(inhibitor)
#   )
# 
# contrasts(model_in2$inhibitor)
# contrasts(model_in2$rep)
# library(lme4)
# 
# 
# m2 <- lmer(
#   log(conc_ppb) ~ treatment + week + (1 | code),
#   data = model_in2)
# 
# summary(m2)

