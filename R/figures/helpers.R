## Figure helper functions

# libraries ---------------------------------------------------------------

library(dplyr)
library(tidyr)
library(ggplot2)
library(ggpubr)
library(purrr)
library(mgcv)
library(gratia)
library(stringr)
library(data.table)
library(wesanderson)
library(lubridate)

# palette and theme -------------------------------------------------------

theme_set(theme_bw() +
          theme(text = element_text(size = 12, face = "bold")))

palette <- wesanderson::wes_palette("Zissou1", 6, "continuous")
pal1 <- palette[c(6,1)]
pal1r <- palette[c(1,6)]
pal2 <- palette[c(1,4)]
alpha <- .3

# functions ---------------------------------------------------------------

compute_sig <- function(df) {
  df %>%
    mutate(
      lower = .estimate - 1.96 * .se,
      upper = .estimate + 1.96 * .se,
      sig   = ifelse(lower > 0, 1,
                     ifelse(upper < 0, -1, 0))
    )
}

