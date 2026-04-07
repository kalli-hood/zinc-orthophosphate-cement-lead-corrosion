## This file creates figure 2:
### calcium release summary from Exp 2

# setup -------------------------------------------------------------------
## refine this later to only what we want/need
source("R/model/exp2-gam-ca.R")
source("R/figures/helpers.R")


# Prep data for before/after comp -----------------------------------------

summary <- model_in2 %>%
  group_by(days) %>%
  summarise(
    mean_ca = mean(conc_ppb, na.rm = TRUE),
    se_ca   = sd(conc_ppb, na.rm = TRUE) / sqrt(n()),
    n       = n()
  )

compare <- model_in2 %>%
  mutate(
    period = factor(case_when(
      days <= 0 ~ "Pre",
      days > 0 ~ "Post",
      TRUE ~ NA_character_
    )),
    period = relevel(period, ref = "Pre")
  ) %>%
  filter(!is.na(period)) 
  
compare2 <- compare %>%  
  group_by(code, period) %>%
  summarise(
    p95 = quantile(conc_ppb, 0.95, na.rm = TRUE),
    p05 = quantile(conc_ppb, 0.05, na.rm = TRUE),
    med = median(conc_ppb, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  tidyr::pivot_wider(
    names_from = period,
    values_from = c(p95:med)
  ) %>%
  mutate(
    rep = case_when(
      code %in% c("1T", "2T") ~ "A",
      code %in% c("3T", "4T") ~ "B",
      code %in% c("5T", "6T") ~ "C"
    )
  )

# create plot data --------------------------------------------------------

plotdat <- model_in2 %>%
  select(date, date_num, week, inhibitor, code, rep, conc_ppb) %>%
  group_by(date_num, inhibitor, rep) %>%
  summarize(
    min = min(conc_ppb),
    max = max(conc_ppb),
    p05 = quantile(conc_ppb, 0.05, na.rm = TRUE),
    p95 = quantile(conc_ppb, 0.95, na.rm = TRUE),
    med = median(conc_ppb, na.rm = TRUE),
    mean = mean(conc_ppb, na.rm = TRUE)
  )

# make pred grid ----------------------------------------------------------

plotdat2 <- model_in2 |>
  group_by(code, rep, inhibitor) |>
  nest() |>
  ungroup() |>
  mutate(
    date_num = map(data, ~ with(.x, seq(min(date_num),  max(date_num))))
  ) |>
  unnest(date_num) %>%
  mutate(
    days = case_when(
      rep == "A" ~ date_num - 58,
      rep == "B" ~ date_num - 44,
      rep == "C" ~ date_num - 72
    ),
    inhibitor = factor(inhibitor, levels = c("1:10ZnOP", "ZnOP"))
  ) |>
  fitted_values(m_ca2, data = _, ci = 0.95) |>     # predict from model using input grid
  mutate(across(c(.fitted, .lower_ci, .upper_ci), exp)) %>%
  mutate(grp = interaction(code, inhibitor)) %>%
  group_by(inhibitor, rep, date_num) %>%
  mutate(mean_fit = mean(.fitted),
         low_ci = min(.lower_ci),
         max_ci = max(.upper_ci)) %>%
  ungroup()


# Plot 1: Before/After Comparison -------------------------------------------------

# a <- compare2 %>%
#   ggplot() +
#   geom_segment(aes(x = "1:1", xend = "1:10", 
#                    y = med_Pre/1000, yend = med_Post/1000),
#                alpha = 0.6, linetype = 2) +
#   geom_point(aes("1:1", med_Pre/1000), size = 5, col = "#3A9AB2", 
#              alpha = 0.5) +
#   geom_point(aes("1:10", med_Post/1000), size = 5, col = "#E3B710", alpha = 0.5) +
#   geom_text(aes("1:10", med_Post/1000, label = rep),
#             position = position_jitter(height = 0.2, width = 0.2)) +
#   scale_x_discrete(limits = c("1:1", "1:10")) +
#  # scale_y_continuous(limits = c(7.5,16.5), breaks = c(9, 12, 15)) +
#   labs(x = "Zn-PO4 Ratio", y = "Median Ca (mg/L)") +
#   theme_bw() +
#   theme(text =element_text(size = 12, face = "bold"))
# a

### test different version of plot A

a <- compare %>%
  ggplot(aes(x = code, y = conc_ppb/1e3, fill = inhibitor, col = inhibitor)) +
  geom_boxplot(alpha = 0.4) +
  scale_x_discrete(limits = c("6T", "5T", "4T", 
                              "3T", "2T", "1T"),
                   labels = c("C2", "C1", "B2", "B1", "A2", "A1")) +
  coord_flip() +
  labs(y = "Ca (mg/L)", x = NULL) +
  scale_fill_manual(values = pal2) +
  scale_colour_manual(values = pal2) +
  theme(
    panel.grid.major.y  = element_blank(),  # Remove major vertical grid lines
    legend.position = "none"
  )
a

# Plot 2: (A) - Mean obs + min/max range over t ---------------------------

b <- plotdat %>%
  ggplot() +
  geom_point(aes(x = date_num, y = mean/1000, col = inhibitor)) +
  geom_linerange(aes(x = date_num, ymin = min/1000, ymax = max/1000, col = inhibitor)) +
  labs(y = "Ca (mg/L)", x = "Days", col = NULL) +
  scale_colour_manual(values = pal2) +
  theme_bw() +
  theme(text = element_text(size = 12, face = "bold"))

b


# Plot 2: (Fin)  Add mean fitted values by treatment pair -----------------

b <- b +
  geom_ribbon(data = plotdat2,
              aes(x = date_num,
                  ymin = low_ci/1000, ymax = max_ci/1000,
                  group = grp, fill = inhibitor), alpha = 0.2) +
  geom_line(data = plotdat2,
            aes(x = date_num, y = mean_fit/1000, group = grp, col = inhibitor),
            linewidth = 1) +
  labs(y = "Ca (mg/L)", x = "Days", col = NULL, fill = NULL) +
  facet_wrap(~rep, ncol = 1,
             strip.position = "right") +
  scale_colour_manual(values = c(pal2[2], pal2[1])) +
  scale_fill_manual(values = c(pal2[2], pal2[1])) +
  theme_bw() +
  theme(text = element_text(size = 12, face = "bold"),
        legend.position = "top")
b

leg <- get_legend(b)

# combine plots -----------------------------------------------------------

library(ggpubr)

p1 <- ggarrange(a, b, widths = c(0.3, 0.6), legend.grob = leg,
          labels = "AUTO")

ggsave("outputs/figures/fig4_exp2-ca.png", height = 4, width = 7, dpi = 600)
