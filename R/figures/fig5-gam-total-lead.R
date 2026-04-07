
library(ggpubr)
# make the pb gam summary figs

#source("R/figures/setup-pb-gam-fig-MODEL2c-version.R")
source("R/figures/setup-pb-gam-fig.R")
#source("R/figures/product-dosing-timeline.R")

# plot --------------------------------------------------------------------

# time series

ts_pb2 <- 
  ts_pb +
  geom_point(data = model_in_pb, 
            aes(x = days, y = value, group = series, col = test_material),
           # linewidth = 0.5, 
            alpha = 0.4) +
  xlim(-120, 120) + # limit range of x-axis for continuity with other plots
  annotate("text", x = -80, y = 500, label = "1:1 ZnOP", size = 3) +
  annotate("text", x = 50, y = 500, label = "1:10 ZnOP", size = 3)+
  theme(text = element_text(face = "bold", size = 12))

# global smooth 

gs_pb2 <- gs_pb +
  labs(x = "Days (Relative to Switch)") +
  theme(text = element_text(face = "bold", size = 12))

# seasonal smooth

ss_pb2 <- ss_pb +
  theme(text = element_text(face = "bold", size = 12))

## derivatives
gd_pb2 <- gd_pb +
    labs(x = "Days (Relative to Switch)") +
    theme(text = element_text(face = "bold", size = 12))

sd_pb2 <- sd_pb +
  labs(x = "Day of Year") +
  theme(text = element_text(face = "bold", size = 12))


# plot together -----------------------------------------------------------

s <- ggarrange(gs_pb2, ss_pb2, ncol = 1, common.legend = TRUE)

p <- ggarrange(gd_pb2, sd_pb2, ncol = 1, common.legend = TRUE)

# q <- ggarrange(p, inhibitor, ncol = 1, heights = c(0.75, 0.25), labels = c("", "C"),
#                vjust=c(0,0))

pq <- ggarrange(ts_pb2, p, labels = c("A", "B"), widths = c(0.55, 0.45),
          align = "v")

pq 

ggsave("outputs/figures/fig5_gam-pb.png", pq, height = 6, width = 8, dpi = 600)
