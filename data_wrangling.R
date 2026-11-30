# Run once ----

## Convert All Broadly Beneficial

dat$scenario_scores_by_action2 <- dat$scenario_scores_by_action %>%
  dplyr::rowwise() %>%
  dplyr::mutate(all_positive = all(dplyr::across(
    .cols = tidyselect::all_of(snm),
    .fns = ~.x > 0))) %>%
  # dplyr::mutate(has_x = any(dplyr::across(
  #   .cols = tidyselect::all_of(snm),
  #   .fns = ~.x == 0))) %>%
  dplyr::mutate(has_remote = (TRUE %in% (dplyr::c_across(tidyselect::all_of(snm)) == 0.25))) %>%
  dplyr::mutate(is_broadly_beneficial = all_positive & has_remote) %>%
  dplyr::mutate(dplyr::across(
    .cols = tidyselect::all_of(snm),
    .fns = ~{
      if(is_broadly_beneficial & .x == 0.25){
      0
    } else {
        .x
    }
    }
  )) %>%
  dplyr::select(-has_remote, -all_positive) %>%
  dplyr::ungroup() 

## Scenarios by Strategy Area ----

overall_scenario_score_by_strategy_area <- function(scenario_scores_by_action){
  overall <- scenario_scores_by_action %>%
    dplyr::mutate(strategy_area = stringr::str_extract(strategy_id, 
                                                       stringr::regex("^[[:alpha:]]{2,3}"))) %>%
    dplyr::summarize(
      .by = strategy_area,
      dplyr::across(
        .cols = tidyselect::all_of(snm),
        .fns = ~sum(.x, na.rm = TRUE)
      )
    ) %>%
    tidyr::pivot_longer(
      cols = tidyselect::all_of(snm),
      names_to = "scenario",
      values_to = "score"
    ) %>%
    dplyr::mutate(area_color = purrr::map_chr(
      strategy_area,
      ~pal_area[which(names(pal_area) %in% .x)])) %>%
    dplyr::mutate(
      strategy_area = purrr::map_chr(
        strategy_area,
        ~area_key[names(area_key) == .x]
      )
    )
  
  order_sce <- overall %>%
    dplyr::summarize(sumscore = sum(score), .by = "scenario") %>%
    dplyr::arrange(sumscore) %>%
    dplyr::mutate(scenario_fct = forcats::as_factor(scenario)) %>%
    dplyr::select(scenario, scenario_fct)
  
  order_strat <- overall %>%
    dplyr::summarize(sumscore = sum(score), .by = "strategy_area") %>%
    dplyr::arrange(sumscore)%>%
    dplyr::mutate(order = row_number()) %>%
    dplyr::select(-sumscore)
  
  overall <- overall %>%
    dplyr::left_join(y = order_sce, by = "scenario") %>%
    dplyr::left_join(y = order_strat, by = "strategy_area") %>%
    dplyr::select(-scenario) %>%
    dplyr::rename(scenario = scenario_fct) %>%
    dplyr::arrange(dplyr::desc(scenario), dplyr::desc(order))
  
  overall
}



# Functions ----