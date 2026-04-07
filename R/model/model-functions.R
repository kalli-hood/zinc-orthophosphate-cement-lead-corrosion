# set up ------------------------------------------------------------------

## insert libraries and source here
library(tidyverse)


# import ------------------------------------------------------------------

make_model_input_galv <- function(data, param, fraction){
  
  data %>%
    filter(element == param,
           sample_type == fraction,
           l_cens == FALSE, ## only 4 obs of 1003 below MDLS. 
           dilution_x != 5 ## some mis-assigned data here
           ) %>%
    mutate(
      across(c("date", "cct_switch"), ~ as.Date(.x)),
      across(c("element", "test_material", "sample_type", "series",
               "main", "type", "switch", ), ~ as.factor(.x)),
      date_switch_numeric = as.numeric(cct_switch),
      date_numeric = as.numeric(date),
      days = date_numeric - date_switch_numeric,
      yday = yday(date),
     # pre_days  = pmin(days, 0),
      post_days = pmax(days, 0),
      log_value = log(value),
     # switch = relevel(factor(switch), ref = "Before"),
      inhibitor = factor(ifelse(switch == "Before", "1:1ZnOP", "1:10ZnOP")),
      inhibitor = relevel(inhibitor, ref = "1:10ZnOP"),
      main   = relevel(factor(main),   ref = "Cast Iron"),
      test_material = relevel(factor(test_material), ref = "Cu-Pb")
     # grp = interaction(main, test_material, drop = TRUE)
    ) %>%
    arrange(date) %>%
    select(date, date_numeric, yday, days, post_days, series, 
           main, test_material, type, inhibitor,
           value, log_value, date_switch_numeric)
    ## added after the fact
    # mutate(
    #   main = recode(main, "PVC" = -1, "Cast Iron"  =  1),
    #   test_material = recode(test_material, "Pb" = -1, "Cu-Pb"  =  1),
    #   switch = recode(switch, "Before" = -1, "After" = 1)
    # )
}

# param <- "Ca"
# fraction = "Total"

make_model_input_cement <- function(data, param, fraction){
  
  data %>%
    filter(element == param,
           sample_type == fraction) %>%
    mutate(
      across(c("date", "cct_switch"), ~ as.Date(.x)),
      across(c("element", "test_material", "sample_type", "series", "replicate",
               "main", "type", "switch", ), ~ as.factor(.x)),
      date_switch_numeric = as.numeric(cct_switch),
      date_numeric = as.numeric(date),
      days = date_numeric - date_switch_numeric,
      log_value = log(value),
      switch = relevel(factor(switch), ref = "Before"),
      main = recode(main, "PVC" = -1, "Cast Iron"  =  1),
      # main   = factor(main, 
      #                    labels = c(1, -1)),
      # test_material = relevel(factor(test_material), ref = "Pb"),
      grp = interaction(main, test_material, drop = TRUE)
    ) %>%
    arrange(date) |>
    select(date, date_numeric, replicate, series, main, cct_switch, date_switch_numeric, days, test_material, 
           value, log_value, l_cens)
  
}


