
# setup -------------------------------------------------------------------
## refine this later to only what we want/need
source("R/model/exp1-gam-ph.R")
source("R/figures/helpers.R")


# create plot data --------------------------------------------------------

p2_dat <- model_in_e1 %>%
  group_by(date, inhibitor, yday, date_num) %>%
  summarise(
    min = min(ph_out),
    max = max(ph_out),
    mean = mean(ph_out)
  ) %>%
  ungroup() 

pred_p2 <- model_in_e1 %>%
  group_by(date, date_num, inhibitor) %>%
  nest() |>
  mutate(
    date_num = map(data, ~ with(.x, seq(min(date_num),  max(date_num))))
  ) |>
  unnest(date_num) |>
  fitted_values(m_ph1, data = _, conf.int = TRUE) %>%
  mutate(across(c(.fitted, .lower_ci, .upper_ci), ~ exp(.x)))


# get smooth from m2 ------------------------------------------------------

smooths_inhibitor <- smooth_estimates(m_ph1, 
                                select = "s(date_num,inhibitor)") %>%
  group_by(inhibitor) %>%
  arrange(date_num) %>%
  compute_sig() %>%
  ungroup()

smooth_gbl <- smooth_estimates(m_ph1, select = "s(date_num)") %>%
  arrange(date_num) %>%
  compute_sig()


# plot --------------------------------------------------------------------

a <- pred_p2 %>%
  ggplot(aes(x = date)) +
  geom_ribbon(aes(ymin = .lower_ci, ymax = .upper_ci, 
                  fill = inhibitor), alpha = 0.3) +
  geom_line(aes(y = .fitted, col = inhibitor)) +
  geom_point(data = p2_dat, 
             aes(y = mean, col = inhibitor)) +
  geom_linerange(data = p2_dat, 
                 aes(ymin = min, max = max, col = inhibitor)) +
  scale_colour_manual(values = pal1) +
  scale_fill_manual(values = pal1) +
  labs(y = "pH", x = "",
       col = NULL, fill = NULL) +
  guides(alpha = "none") +
  theme(legend.position = "top")

a


# temp --------------------------------------------------------------------

b <- model_in_e1 %>%
  ggplot(aes(x= date, y = temp_out)) +
  geom_line() +
  geom_smooth(method = "gam", formula = y ~ s(x, k = 6),
              col = "black") +
  labs(y = "Temperature (deg. C)", x = "Date")
  
b
# summary -----------------------------------------------------------------

# b <- model_in_e1 %>%
#   mutate(inhibitor = relevel(inhibitor, ref = "ZnOP")) %>%
#   ggplot(aes(x = inhibitor, y = ph_out, fill = inhibitor)) +
#   geom_boxplot() +
#   scale_fill_manual(values = pal2r) +
#   labs(y = "pH", x = "",
#        col = NULL, fill = NULL) +
#   guides(fill = "none") +
#   theme_bw() +
#   theme(text = element_text(size = 12, face = "bold"))
# 
# b
# merge -------------------------------------------------------------------

library(ggpubr)

ggarrange(a, b, ncol = 1, heights = c(0.6, 0.4), labels = "AUTO")

ggsave("outputs/figures/fig3_exp1-pH-temp.png", width = 4, height = 6, dpi = 600)



