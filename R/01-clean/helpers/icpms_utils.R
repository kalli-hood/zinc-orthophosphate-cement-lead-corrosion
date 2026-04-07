# ---- icpms_utils.R -----------------------------------------------------------
suppressPackageStartupMessages({
  library(tidyverse)
  library(janitor)
  library(readxl)
})

NON_PL_REGEX <- stringr::regex("(pvc|jl|cc|bottle|pw)", ignore_case = TRUE)
PL_REGEX <- stringr::regex("(pl)", ignore_case = TRUE)


# ---------- Ingest ----------
read_icpms_files <- function(files) {
  files %>%
    set_names() %>%
    purrr::map_dfr(cwrshelpr::read_icp, .id = "source_file")
}

clean_mdls <- function(path) {
  read_xlsx(path) |>
    clean_names() |>
    mutate(
      element = str_remove_all(element, "[:digit:]"),
      detection_limit_ppb = suppressWarnings(as.numeric(detection_limit_ppb))
    )
}


# -- Filtering & flags ---------------------------------------------------------

filter_icpms_for_pl <- function(df) {
  df %>%
    mutate(sample_name = str_to_lower(sample_name)) %>%
    filter(
      str_detect(sample_name, "kh"),
      str_detect(sample_name, PL_REGEX),
      estimate_type == "Concentration average"
    ) %>%
    mutate(
      non_pl = str_detect(sample_name, NON_PL_REGEX),
      
      # tokens are underscore-delimited in your files
      has_pl  = str_detect(sample_name, "(?:^|_)pl(?:\\d+)?(?=(_|$))"),
      has_pb  = str_detect(sample_name, "(?:^|_)pb(?:\\d+)?(?=(_|$))"),
      has_cu= str_detect(sample_name, "(?:^|_)cu(?:\\d+)?(?=(_|$))"),
      has_cem = str_detect(sample_name, "(?:^|_)(?:cem(?:ent)?)(?=(_|$))"),
      has_res = str_detect(sample_name, "(?:^|_)res(?=(_|$))"),
      
      rerun   = str_detect(sample_name, "(?:^|_)rerun(?=(_|$))")
    ) %>%
    filter(!non_pl & (has_pl | has_pb | has_cu | has_cem | has_res)) %>%
    select(-non_pl, -has_pl, -has_pb, -has_cu, -has_cem, -has_res)
}

# ---------- Parse name tokens ----------
# Handles: url:kh_2025-04-01_pl6_pb_tot_10x, plus cem/res numbers.
parse_sample_fields <- function(df) {
  stopifnot("sample_name" %in% names(df))
  
  df %>%
    mutate(
      sample_name = str_to_lower(sample_name),
      sample_name = str_remove(sample_name, "^url:"),
      
      # tokens (underscore-delimited)
      replicate  = str_match(sample_name, "(?:^|_)pl[ _-]?(\\d+)(?=(_|$))")[, 2],
      test_material = case_when(
        str_detect(sample_name, "(?:^|_)pb(?=(_|$))") ~ "Pb",
        str_detect(sample_name, "(?:^|_)cu(?=(_|$))") ~ "Cu-Pb",
        str_detect(sample_name, "(?:^|_)(?:cem(?:ent)?)(?=(_|$))") ~ "Cement",
        str_detect(sample_name, "(?:^|_)(?:res(?:ervoir)?)(?=(_|$))") ~ "Reservoir"
        ),
    
     # cement_num    = str_match(sample_name, "(?:^|_)(?:cem(?:ent)?)[ _-]?(\\d+)(?=(_|$))")[, 2],
     # reservoir_num = str_match(sample_name, "(?:^|_)res[ _-]?(\\d+)(?=(_|$))")[, 2],
      is_blank = str_detect(sample_name, "(?:^|_)blank(?=(_|$))"),
      
      dilution_x = suppressWarnings(as.integer(str_match(sample_name, "(?:^|_)(\\d+)x(?=( |$))")[, 2])),
      
      sample_type = case_when(
        str_detect(sample_name, "(?:^|_)tot(?=(_|$))") ~ "Total",
        str_detect(sample_name, "(?:^|_)5x(?=(_|$))")  ~ "Filtered, <0.45um",
        TRUE ~ "Total"
      ),
      
      date = as.Date(str_extract(sample_name, "\\d{4}-\\d{2}-\\d{2}")),
      
      # # plumbing label for loop series
      # plumbing = case_when(
      #   is_blank ~ NA_character_,
      #   plumbing_raw == "pb" ~ "Pb",
      #   plumbing_raw == "cu" ~ "Cu-Pb",
      #   TRUE ~ NA_character_
      # ),
      
      series = case_when(
        is_blank ~ "Blank",
        !is.na(test_material) & !is.na(replicate) ~ paste0(test_material, replicate),
        TRUE ~ NA_character_
      ),
     series = as.factor(series),
      
      # cement  =  as.numeric(str_detect(sample_name, "(?:^|_)(?:cem(?:ent)?)(?=(_|$))")),
      # reservoir = as.numeric(str_detect(sample_name, "(?:^|_)res(?=(_|$))")),
      
      main = case_when(
        is_blank ~ "Blank",
        replicate %in% c("1","3","5") ~ "Cast Iron",
        replicate %in% c("2","4","6") ~ "PVC",
        TRUE ~ NA_character_
      ),
      type = case_when(
        is_blank ~ "Blank",
        replicate %in% c("1","3","5") ~ paste("CI", replicate),
        replicate == "2" ~ "PVC1",
        replicate == "4" ~ "PVC2",
        replicate == "6" ~ "PVC3",
        TRUE ~ NA_character_
      )
    )
}


# -- Parsing sample name -------------------------------------------------------
#' Parse fields from sample_name (robust to case and extra tokens)
#' Expects YYYY-MM-DD somewhere in the name and a pipe hint like pb1/cu2.
 



# -- Duplicate/rerun resolution -----------------------------------------------

.resolve_keys_default <- c(
  "date","element","sample_type",
  "plumbing","pl_num","series","material","type",
  "cement_num","reservoir_num"
)

resolve_reruns <- function(df, keys = .resolve_keys_default) {
  use_keys <- intersect(keys, names(df))
  if (length(use_keys) == 0) stop("No matching key columns found for rerun resolution.")
  
  df %>%
    arrange(desc(rerun)) %>%                 # prefer rerun = TRUE
    group_by(across(all_of(use_keys))) %>%
    slice_tail(n = 1) %>%                    # deterministic tie-break
    ungroup()
}

assert_no_dups <- function(df, keys = .resolve_keys_default) {
  use_keys <- intersect(keys, names(df))
  dups <- df %>% count(across(all_of(use_keys)), name = "n") %>% filter(n > 1)
  if (nrow(dups) > 0) {
    stop("Duplicate observations remain after rerun resolution.\n",
         paste(utils::capture.output(print(head(dups, 10))), collapse = "\n"))
  }
  invisible(df)
}


# censored values ---------------------------------------------------------

check_mdls <- function(df, ref){
  df %>%
    left_join(ref, by = "element") %>%
    mutate(
      l_cens = ifelse(value < detection_limit_ppb, TRUE, FALSE)
    )
}


# -- Final splits --------------------------------------------------------------

keep_pipe_loop_only <- function(df) {
  df %>%
    filter(test_material %in% c("Pb", "Cu-Pb"))
}

extract_cement_reservoir <- function(df) {
  df %>%
    filter(test_material %in% c("Cement", "Reservoir"))
}
