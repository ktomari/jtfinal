# data
load(here::here("sysdata.rda"))

# broadly useful tidyverse packages loaded here.
library(dplyr)
library(tidyr)
library(stringr)
library(forcats)

# Scenario Names
snm <- c("Eco Machine",
         "New Green Watershed",
         "Tunnel",
         "Bolster & Fortify",
         "Calling on Reserves",
         "30% Increased Tiered Outflow")

# Useful Data Objects ----
area_key <- c(
  AG = "Agriculture",
  ECO = "Ecosystem",
  FL = "Flood Risk",
  WSR = "Water Supply Reliability"
)

pal_area <- palette.colors(
  palette = "Tableau 10"
) %>%
  `[`(c(7, 4, 8, 2)) %>%
  setNames(c("AG", "ECO", "FL", "WSR"))

pal_strategy <- c(
  AG = "Purp",
  ECO = "Teal",
  FL = "Burg",
  WSR = "Peach"
)



source(here::here("data_wrangling.R"))

cb <- create_cb(dat$scenario_scores_by_action)

pal_code <- hcl.colors(
  n = length(cb$level),
  palette = "Emrld") %>%
  setNames(as.character(cb$level))

pal_code_tb <- tibble::tibble(
  level = as.factor(names(pal_code)),
  level_color = pal_code
)

# scenario_scores_by_area ----
sscores <- purrr::map(
  .x = snm,
  .f = ~scenario_scores_by_area(.x)
) %>%
  setNames(snm)

# # sce_unique ----
# sunique <- purrr::map(
#   .x = snm,
#   .f = ~sce_unique(.x)
# ) %>%
#   setNames(snm)

source(here::here("viz.R"))
