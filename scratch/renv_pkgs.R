# renv::activate()

for (pkg in c(
  # "visNetwork",
  # "dplyr",
  # "tidyr",
  # "tidygraph",
  # "rmarkdown",
  # "purrr",
  # "plotly",
  # "htmltools",
  # "forcats",
  # "ggplot2",
  # "httr",
  # "bslib",
  # "here",
  # "DT",
  # "kableExtra",
  # "readr"
)) {
  renv::install(pkg)
}
