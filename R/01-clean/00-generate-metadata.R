# notes -------------------------------------------------------------------


# setup -------------------------------------------------------------------

library("dplyr")
library("tidyr")
library("readr")


# treatment schedule ------------------------------------------------------

# Switch dates:
## PL 1 & 2: 2025-06-19 
## PL 5 & 6: 2025-07-03
## PL 3 & 4: 2025-06-05 

# build metadata file -----------------------------------------------------

metadata <- crossing(
  pl_num = 1:6,
  test_material = as.factor(c("Pb", "Cu-Pb", "Reservoir", "Cement"))
  ) %>%
  mutate(
    series = as.factor(paste0(test_material, pl_num)),
    material = as.factor(case_when(
      pl_num %in% c(1,3,5) ~ "CI",
      pl_num %in% c(2,4,6) ~ "PVC"
    )),
    cct_switch = case_when(
      pl_num %in% c(1,2) ~ as.Date("2025-06-19"),
      pl_num %in% c(3,4) ~ as.Date("2025-06-05"),
      pl_num %in% c(5,6) ~ as.Date("2025-07-03")
    )
  )



# write to csv ------------------------------------------------------------

readr::write_csv(metadata, "data/clean/metadata.csv")
