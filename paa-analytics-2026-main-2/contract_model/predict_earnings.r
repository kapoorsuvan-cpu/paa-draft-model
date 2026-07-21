source("build_dataset.r")

# Get and clean player name from user input
get_player_name <- function() {
  
  player_name <- readline(prompt = "Enter player name: ")
  
  clean_name(player_name)
}

build_position_file <- function(target_position, df) {
  if (target_position %in% c("RB", "WR", "TE")) {
    filtered_df <- df %>% 
      filter(position == target_position) %>% 
      select(-c(starts_with("defensive"), starts_with("interceptions"), starts_with("kick"), year, 
                starts_with("punt"), starts_with("passing"), 
                position, # age, 
                team, state_province)) %>%  
      mutate(blue_chip = ifelse(blue_chip == "Yes", 1, 0)) 
    
  } else if (target_position %in% c("IDL", "EDGE", "ILB", "CB", "SAF")) {
    filtered_df <- df %>% 
      filter(position == target_position) %>% 
      select(-c(starts_with("passing"), starts_with("rushing"), starts_with("receiving"), starts_with("fumbles"),
                starts_with("kick"), starts_with("punt"), 
                position, # age, 
                team, state_province)) %>% 
      mutate(blue_chip = ifelse(blue_chip == "Yes", 1, 0)) 
    
  } else if (target_position == "QB") {
    filtered_df <- df %>% 
      filter(position == target_position) %>% 
      select(-c(starts_with("defensive"), starts_with("interceptions"), starts_with("kick"), year, 
                starts_with("punt"),
                position, # age, 
                team, state_province)) %>%  
      mutate(blue_chip = ifelse(blue_chip == "Yes", 1, 0)) 
  }
  else {
    
  }
}

get_recruiting_data <- function() {
  recruiting_data <- tibble()
  
  # pull 2015-2020 draft picks HS recruiting data
  for (i in 2020:2026) {
    yearly_data <- cfbd_recruiting_player(year = i, recruit_type = "HighSchool")
    recruiting_data <- bind_rows(recruiting_data, yearly_data)
  }
  
  # keep important columns
  recruiting_data <- recruiting_data %>%
    select(year, pfr_player_name = name, position, stars, ranking, rating, state_province, committed_to) %>%
    # clean names + add blue chip boolean
    mutate(pfr_player_name = clean_name(pfr_player_name)) %>%
    mutate(blue_chip = ifelse(stars >= 4, "Yes", "No"))
  
  return(recruiting_data)
}

get_college_stats <- function(player_name) {
  college_stats <- cfbd_stats_season_player(year = 2025) %>% 
    mutate(player = clean_name(player)) %>% 
    filter(player == player_name) %>% 
    mutate(position = case_when(
      position == "DB" ~ "CB",
      position %in% c("DE", "OLB") ~ "EDGE",
      position %in% c("NT", "DT", "DL") ~ "IDL",
      position == "S" ~ "SAF",
      TRUE ~ position
    ))
  
  # Stop if player isn't found
  if (nrow(college_stats) == 0) {
    stop("Player not found.")}
  
  recruiting_data <- get_recruiting_data() %>% 
    select(-year)
  
  df <- college_stats %>% 
    left_join(recruiting_data, by = c("player" = "pfr_player_name", "position"))
  
  position <- college_stats %>% 
    pull(position)
  
  returned_df <- build_position_file(
    target_position = position,
    df = df)
  
  list(player = returned_df, position = position)
  
}


predict_second_contract <- function(pos, new_data, output_dir = "model_outputs") {
  
  library(workflows)
  
  apy_model <-
    readRDS(file.path(output_dir, paste0(pos, "_model.rds")))$workflow
  
  contract_model <-
    readRDS(file.path(output_dir, paste0(pos, "_contract_model.rds")))$workflow
  
  # Predict on log scale and transform back to APY
  apy_pred <-
    predict(apy_model, new_data) %>%
    mutate(pred_second_contract_apy = expm1(.pred)) %>%
    select(pred_second_contract_apy)
  
  # Predict probability of earning a second contract
  contract_pred <-
    predict(contract_model, new_data, type = "prob") %>%
    rename(pred_contract_prob = .pred_1)
  
  bind_cols(
    new_data,
    contract_pred,
    apy_pred
  )
}

predict_player <- function(player_name = NULL) {
  
  if (is.null(player_name)) {
    player_name <- get_player_name()
  } else {
    player_name <- clean_name(player_name)
  }
  
  player <- get_college_stats(player_name)
  
  predictions <- predict_second_contract(
    pos = tolower(player$position),
    new_data = player$player
  )
  
  list(
    player_name = stringr::str_to_title(player$player$player),
    position = player$position,
    predictions = predictions
  )
}
