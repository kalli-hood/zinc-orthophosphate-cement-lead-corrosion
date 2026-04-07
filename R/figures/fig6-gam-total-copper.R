
library(ggpubr)
# make the pb gam summary figs

source("R/figures/setup-cu-gam-fig.R")

# plot --------------------------------------------------------------------

# time series
plotdat <-  model_in_cu %>%
  filter(days > -750, days <90) %>%
  mutate(rep = case_when(
    type %in% c("Cast Iron 1", "PVC 2") ~ "B",
    type %in% c("Cast Iron 3", "PVC 4") ~ "A",
    type %in% c("Cast Iron 5", "PVC 6") ~ "C"
  ),
    year = year(date)
  ) %>%
  group_by(days, test_material, rep, year) %>%
  summarize(
    mean_val = mean(value, na.rm= TRUE),
    min = min(value, na.rm = TRUE),
    max = max(value, na.rm = TRUE)
  ) %>%
  ungroup() 

 ts_cu2 <- 
   ts_cu +
  geom_point(data = plotdat,
            aes(x = days, y = mean_val, col = test_material),
            alpha = 0.4) +
   geom_linerange(data = plotdat, 
                  aes(x = days, ymin = min, ymax = max,
                      col = test_material), 
                  alpha = 0.4) +
  xlim(-100, 100) + # limit range of x-axis for continuity with other plots
  annotate("text", x = -25, y = 500, label = "1:1 ZnOP", size = 3) +
  annotate("text", x = 25, y = 500, label = "1:10 ZnOP", size = 3) +
   theme(text = element_text(face = "bold", size = 12))



# smooths -----------------------------------------------------------------
# global smooth 

gs_cu2 <- gs_cu +
  labs(x = "Days (relative to switch") +
  xlim(-505,100) +
  theme_bw() +
  theme(text = element_text(face = "bold", size = 12),
        legend.position = "top") 

# 
ss_cu2 <- ss_cu +
  theme(text = element_text(face = "bold", size = 12))






# derivatives -------------------------------------------------------------

gd_cu2 <- gd_cu +
  labs(x = "Days (relative to switch") +
  theme_bw() +
  theme(text = element_text(face = "bold", size = 12),
        legend.position = "top") 

sd_cu2 <- sd_cu +
  labs(x = "Day of Year") +
  theme_bw() +
  theme(text = element_text(face = "bold", size = 12),
        legend.position = "top") 

# plot together -----------------------------------------------------------

s <- ggarrange(gs_cu2, ss_cu2, ncol = 1, common.legend = TRUE, heights = c(0.62, 0.38),
               vjust = c(0,0))

p <- ggarrange(gd_cu2, sd_cu2, ncol = 1, heights = c(0.62, 0.38),
          common.legend = TRUE)

q <- ggarrange(ts_cu2, p1, ncol = 1, heights = c(0.65, 0.35), labels = c("A", "B"))


q1 <- ggarrange(q, NULL, p, widths = c(0.55, 0.05, 0.4), ncol =3, labels = c("", "", "C"))

ggsave("outputs/figures/fig6_cu-model.png", q1, height = 6, width = 8, dpi = 600)
