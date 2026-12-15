# Run once ----

# Remove alternate names from nodes (eg. "State Lands Commission" is removed
# because the full title is "California State Lands Commission")
jt <- dat$jt_nodes %>%
  dplyr::filter(is_alt_name %in% c(NA, FALSE)) %>%
  # some entities have multiple org_types, so pick first one.
  dplyr::mutate(
    dplyr::across(.cols = tidyselect::starts_with("org_type"),
                  .fns = function(vec){
                    purrr::map_chr(.x = vec,
                                   .f = function(x){
                                     stringr::str_split_1(x, "\\;") %>%
                                       `[`(1)
                                   })
                  })
  ) %>%
  dplyr::select(-is_alt_name)

jt_edges <- dat$pozzi_edges %>%
  dplyr::mutate(from = purrr::map_chr(.x = ego,
                                      .f = function(x){
                                        jt$entity[jt$jtid == x]
                                      })) %>%
  dplyr::mutate(to = purrr::map_chr(.x = alter,
                                    .f = function(x){
                                      jt$entity[jt$jtid == x]
                                    })) %>%
  dplyr::rename(weight = count) %>%
  dplyr::select(from, to, weight)

## Convert All Broadly Beneficial

# dat$scenario_scores_by_action2 <- dat$scenario_scores_by_action %>%
#   dplyr::rowwise() %>%
#   dplyr::mutate(all_positive = all(dplyr::across(
#     .cols = tidyselect::all_of(snm),
#     .fns = ~.x > 0))) %>%
#   # dplyr::mutate(has_x = any(dplyr::across(
#   #   .cols = tidyselect::all_of(snm),
#   #   .fns = ~.x == 0))) %>%
#   dplyr::mutate(has_remote = (TRUE %in% (dplyr::c_across(tidyselect::all_of(snm)) == 0.25))) %>%
#   dplyr::mutate(is_broadly_beneficial = all_positive & has_remote) %>%
#   dplyr::mutate(dplyr::across(
#     .cols = tidyselect::all_of(snm),
#     .fns = ~{
#       if(is_broadly_beneficial & .x == 0.25){
#       0
#     } else {
#         .x
#     }
#     }
#   )) %>%
#   dplyr::select(-has_remote, -all_positive) %>%
#   dplyr::ungroup() 

# Functions ----

create_cb <- function(ssba){
  cb <- data.frame(
    level = c(
      "Fully Aligned",
      "Mostly Aligned",
      "Moderately Aligned",
      "Slightly Aligned",
      "Unaligned"
    ),
    score = ssba %>%
      dplyr::select(tidyselect::all_of(snm)) %>%
      unlist() %>%
      unique() %>% 
      sort(decreasing = TRUE)
  ) %>%
    dplyr::arrange(score) %>%
    dplyr::mutate(level = forcats::fct(level))
  
  cb
}

#' Modify SSBA Broadly Beneficial Value and Add New BB Column
#'
#' @param value double, between 0-1.
#'
#' @returns df
#' @export
adjust_broadly_bene <- function(value) {
  stopifnot(is.double(value))
  
  # get value of broadly beneficial, eg 0.1
  # ie. level E
  original_e <- dat$scenario_scores_by_action %>%
    dplyr::select(tidyselect::all_of(snm)) %>%
    unlist() %>%
    unique() %>% 
    `[`(. > 0) %>%
    min()
  
  ssba <- dat$scenario_scores_by_action %>%
      dplyr::rowwise() %>%
      dplyr::mutate(all_positive = all(dplyr::across(
        .cols = tidyselect::all_of(snm),
        .fns = ~.x > 0))) %>%
      dplyr::mutate(has_e = (TRUE %in% (dplyr::c_across(tidyselect::all_of(snm)) == original_e))) %>%
    # is beneficial across all scenarios
      # dplyr::mutate(is_beneficial_across = all_positive & has_e) %>%
      # dplyr::mutate(dplyr::across(
      #   .cols = tidyselect::all_of(snm),
      #   .fns = ~purrr::map_dbl(
      #     .x,
      #     function(val) {
      #     if(is_beneficial_across & val == original_e){
      #     0
      #   } else {
      #       val
      #   }
      #     }
      #   )
      # )) %>%
      # dplyr::select(has_e, all_positive) %>%
      dplyr::ungroup()
  
  if(original_e != value){
    ssba <- ssba %>%
      dplyr::mutate(dplyr::across(
        .cols = tidyselect::all_of(snm),
        .fns = ~purrr::map_dbl(
          .x,
          function(val){
            if(val == original_e){
              value
            } else {
              val
            }
          }
      )))
  }
  
  ssba
}

## Scenarios by Code Level ----
overall_scenario_score_by_code <- function(ssba) {

    cbx <- create_cb(ssba)
    
    overall_scenario_score_by_code <- ssba %>%
      # select only scenarios
      dplyr::select(tidyselect::all_of(snm)) %>%
      # convert numeric scores to factor levels (eg. "Core")
      dplyr::mutate(dplyr::across(
        .cols = tidyselect::all_of(snm),
        .fns = ~purrr::map_chr(
          .x,
          .f = function(val) {
            cbx$level[cbx$score == val] %>% as.character()
            
          }
        ) %>%
          forcats::as_factor()
      )) %>%
      # pivot such that two columns: scenario and level
      # eg. one row could read: Eco Machine, Intermediate
      tidyr::pivot_longer(
        cols = tidyselect::all_of(snm),
        names_to = "scenario",
        values_to = "level"
      ) %>%
      # Add scores
      dplyr::left_join(y = cbx, by = "level") %>%
      dplyr::group_by(scenario, level) %>%
      # Sum Scores
      dplyr::summarise(score = sum(score), .groups = "drop_last") %>%
      dplyr::filter(score > 0) %>%
      dplyr::ungroup() %>%
      dplyr::mutate(temp = sum(score), .by = "scenario") %>%
      dplyr::arrange(temp, scenario, level) %>%
      dplyr::select(-temp) %>%
      dplyr::mutate(scenario = forcats::as_factor(scenario)) %>%
      dplyr::mutate(color = purrr::map_chr(
        level,
        ~pal_code[which(names(pal_code) %in% .x)]))
  
  overall_scenario_score_by_code
}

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

scenario_scores_by_area <- function(
    sce
){
  if(is.character(sce)){
    sda <- dat$scenario_scores_by_action %>%
      dplyr::select(action, action_id, strategy_id, !!sce) %>%
      dplyr::rename(score := !!sym(sce))
  } else {
    sda <- sce
  }
  sda <- sda %>%
    dplyr::filter(score > 0) %>%
    dplyr::mutate(area = stringr::str_extract(strategy_id,
                                              "^[:alpha:]{2,3}")) %>%
    dplyr::mutate(area_color = purrr::map_chr(
      area,
      ~pal_area[which(names(pal_area) %in% .x)])) %>%
    dplyr::mutate(area = purrr::map_chr(
      area,
      ~area_key[names(area_key) == .x]
    )) %>%
    dplyr::left_join(y = cb,
                     by = "score") %>%
    dplyr::left_join(y = pal_code_tb,
                     by = "level") %>%
    dplyr::arrange(score) %>%
    dplyr::mutate(hovertext = stringr::str_remove(
      action,
      "^[:alpha:]{2,3}\\-[:digit:]{1,2}\\-[:digit:]{1,2}\\:?\\s"
    )
    )
  # dplyr::group_by(area, score) %>%
  # dplyr::mutate(score_color = hcl.colors(
  #   n = dplyr::n(),
  #   palette =
  # ))
  
  order_ <- sda %>%
    dplyr::summarise(score = sum(score), .by = "area") %>%
    dplyr::arrange(score) %>%
    dplyr::mutate(area_fct = forcats::as_factor(area)) %>%
    dplyr::select(area, area_fct)
  
  sda %>%
    dplyr::left_join(order_, by = "area") %>%
    dplyr::select(-area) %>%
    dplyr::rename(area = area_fct) %>%
    dplyr::mutate(action_id = forcats::as_factor(action_id))
}

sce_unique <- function(
    sce,
    color_by_area = TRUE,
    score_threshold = 0.5
){
  sda <- unique_actions[[sce]] %>%
    dplyr::filter(score >= score_threshold)
  
  if(nrow(sda) == 0){
    return(NULL)
  }
  
  sda <- sda %>%
    dplyr::select(-min_rank) %>%
    dplyr::left_join(y = cb, by = "score") %>%
    dplyr::left_join(y = dat$scenario_scores_by_action %>%
                       dplyr::select(strategy_id, action, action_id),
                     by = "action") %>%
    dplyr::mutate(area = stringr::str_extract(strategy_id, "[:alpha:]+"))
  
  areas <- sda$area %>% unique()
  
  if(color_by_area){
    pal <- sda %>%
      dplyr::select(area, strategy_id) %>%
      dplyr::distinct() %>%
      dplyr::group_by(area) %>%
      dplyr::mutate(
        color = purrr::map_chr(
          area,
          ~pal_area[which(names(pal_area) %in% .x)])) %>%
      dplyr::ungroup() %>%
      dplyr::select(-area)
  } else {
    pal <- sda %>%
      dplyr::select(area, strategy_id) %>%
      dplyr::distinct() %>%
      dplyr::group_by(area) %>%
      dplyr::mutate(
        color = hcl.colors(
          n = dplyr::n(),
          palette = pal_strategy[which(names(pal_strategy) %in% dplyr::cur_group())]
        )
      ) %>%
      dplyr::ungroup() %>%
      dplyr::select(-area)
  }
  
  sda <- sda %>%
    dplyr::left_join(y = pal, by = "strategy_id")
  
  sda
}

# Top Actions ----

#' Calculate top quartile actions
#'
#' @param ssba dataframe. Scenario Scores by Action
#'
#' @returns data.frame
#' @export
top_actions <- function(ssba) {
  top_actions <- ssba %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      n = sum(dplyr::c_across(tidyselect::all_of(snm)) > 0, na.rm = FALSE),
      score = sum(dplyr::c_across(tidyselect::all_of(snm)), na.rm = FALSE),
      sd = sd(dplyr::c_across(tidyselect::all_of(snm)), na.rm = FALSE)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::arrange(score, sd)
  
  # Calculate last quartile threshold
  cutoff <- top_actions$score %>%
    quantile(probs = seq(0, 1, 0.2)) %>%
    `[`(5)
  
  # Filter out other quartiles
  top_actions <- top_actions %>%
    dplyr::filter(score >= cutoff)
  
  top_actions <- top_actions %>%
    # calculate min rank
    dplyr::mutate(min_rank = dplyr::min_rank(dplyr::desc(score))) %>%
    dplyr::arrange(min_rank) %>%
    dplyr::select(action, action_id, strategy_id, n, score, sd, min_rank)
}

minimize_ssba_scores <- function(ssba, threshold){
  ssba %>%
    dplyr::mutate(dplyr::across(
      .cols = tidyselect::all_of(snm),
      .fns = ~ifelse(.x < threshold, 0, .x)
    ))
} 
  
## Actors ----

# scenario organization roles ----
org_roles <- purrr::map(
  .x = snm,
  .f = function(scenario_){
    scores <- dat$scenario_scores_by_action %>%
      dplyr::select(strategy_id, action_id, !!scenario_) %>%
      dplyr::rename(score := !!sym(scenario_)) %>%
      dplyr::filter(score > 0) %>%
      summarize(score = sum(score), .by = "strategy_id")
    
    leads <- dat$da_strategies_orgs %>%
      dplyr::select(strategy_id, strategy_role_type, jtid) %>%
      dplyr::filter(strategy_role_type == "lead" &
                      strategy_id %in% scores$strategy_id) %>%
      dplyr::left_join(scores, by = "strategy_id") %>%
      dplyr::summarise(score = sum(score), .by = "jtid") %>%
      dplyr::arrange(score) %>%
      dplyr::mutate(strategy_role_type = "lead")
    
    partners <- dat$da_strategies_orgs %>%
      dplyr::select(strategy_id, strategy_role_type, jtid) %>%
      dplyr::filter(strategy_role_type == "partners" &
                      strategy_id %in% scores$strategy_id) %>%
      dplyr::left_join(scores, by = "strategy_id") %>%
      dplyr::summarise(score = sum(score), .by = "jtid") %>%
      dplyr::arrange(score) %>%
      dplyr::mutate(strategy_role_type = "partners")
    
    leads %>%
      dplyr::bind_rows(partners) %>%
      dplyr::mutate(scenario = scenario_)
  }
) %>%
  dplyr::bind_rows() %>%
  dplyr::left_join(
    y = jt %>%
      dplyr::select(-source),
    by = "jtid"
  ) %>%
  dplyr::select(scenario, entity, score, strategy_role_type, dplyr::everything())
