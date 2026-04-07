source("R/model/exp2-gam-ph.R")

# predict -----------------------------------------------------------------

library(paletteer)
library(wesanderson)

palette <- wesanderson::wes_palette("Zissou1", 6, "continuous")

newdat <- model_in_e2 %>%
  group_by(replicate, switch_numeric) %>%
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
    inhibitor = as.factor(ifelse(switch == 1, "1:10ZnOP", "ZnOP")),
  ) |>
  fitted_values(m_ph2$gam, data = _, ci = 0.95) |>
  mutate(across(c(.fitted, .lower_ci, .upper_ci), ~ exp(.x)))

summary_pred <- newdat %>%
  mutate(group = as.factor(case_when(
    replicate %in% c(1,2) ~ "A",
    replicate %in% c(3,4) ~ "B",
    replicate %in% c(5,6) ~ "C"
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
    min = min(ph_out),
    max = max(ph_out),
    mean = mean(ph_out)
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

