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

cb <- data.frame(
  level = c(
    "Core",
    "Intermediate",
    "Peripheral",
    "Remote or BB"
  ),
  score = c(
    1,
    0.75,
    0.5,
    0.25
  )
) %>%
  dplyr::arrange(score) %>%
  dplyr::mutate(level = forcats::fct(level))


source(here::here("data_wrangling.R"))
source(here::here("viz.R"))
