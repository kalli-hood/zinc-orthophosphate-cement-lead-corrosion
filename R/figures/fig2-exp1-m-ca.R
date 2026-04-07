## This file creates figure 2:
### calcium release summary from Exp 1

# setup -------------------------------------------------------------------
## refine this later to only what we want/need
source("R/model/exp1-gam-ca.R")
source("R/figures/helpers.R")


# create plot data --------------------------------------------------------

p1_dat <- model_in_e1 %>%
  group_by(date, inhibitor, yday, date_num) %>%
  summarise(
    min = min(conc_ppb),
    max = max(conc_ppb),
    mean = mean(conc_ppb)
  ) %>%
  ungroup() 

pred_p1 <- model_in_e1 %>%
  group_by(date, date_num, inhibitor) %>%
  nest() |>
  mutate(
    date_num = map(data, ~ with(.x, seq(min(date_num),  max(date_num))))
  ) |>
  unnest(date_num) |>
  fitted_values(m_ca1, data = _, conf.int = TRUE) %>%
  mutate(across(c(.fitted, .lower_ci, .upper_ci), ~ exp(.x)))


# get smooth from m2 ------------------------------------------------------

smooths_inhibitor <- smooth_estimates(m_ca1, 
                                select = "s(date_num,inhibitor)") %>%
  group_by(inhibitor) %>%
  arrange(date_num) %>%
  compute_sig() %>%
  ungroup()

smooth_gbl <- smooth_estimates(m_ca1, select = "s(date_num)") %>%
  arrange(date_num) %>%
  compute_sig()


# plot --------------------------------------------------------------------

a <- pred_p1 %>%
  ggplot(aes(x = date)) +
  geom_ribbon(aes(ymin = .lower_ci/1e3, ymax = .upper_ci/1e3, 
                  fill = inhibitor), alpha = 0.3) +
  geom_line(aes(y = .fitted/1e3, col = inhibitor)) +
  geom_point(data = p1_dat, 
             aes(y = mean/1e3, col = inhibitor)) +
  geom_linerange(data = p1_dat, 
                 aes(ymin = min/1e3, max = max/1e3, col = inhibitor)) +
  scale_colour_manual(values = pal1) +
  scale_fill_manual(values = pal1) +
  labs(y = "", x = "",
       col = NULL, fill = NULL) +
  guides(alpha = "none")


# summary -----------------------------------------------------------------

b <- model_in_e1 %>%
  mutate(inhibitor = relevel(inhibitor, ref = "ZnOP")) %>%
  ggplot(aes(x = inhibitor, y = conc_ppb/1e3, fill = inhibitor)) +
  geom_boxplot() +
  scale_fill_manual(values = pal1r) +
  labs(y = "Ca (mg/L)", x = "",
       col = NULL, fill = NULL) +
  guides(fill = "none")

b
# merge -------------------------------------------------------------------

p1 <- ggarrange(b, a, widths = c(0.4, 0.6), labels = "AUTO", common.legend = TRUE)

ggsave("outputs/figures/fig2_exp1-Ca.png", width = 8, height = 3, dpi = 600)



