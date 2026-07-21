source("build_dataset.r")

verify_features <- function(features, dataset) {
  
  # verify character vector
  if (!is.character(features)) {
    stop("features must be a character vector.")
  }
  dataset_cols <- names(dataset)
  
  # find external feature names
  missing_features <- setdiff(features, dataset_cols)
  
  # return true if all features exist
  if (length(missing_features) == 0) {
    message("All features were found in the dataset.")
    return(TRUE)
  }
  
  # show missing featurs
  message("The following features were not found in the dataset:")
  print(missing_features)
  
  return(FALSE)
}

build_position_file <- function(target_pos) {
  if (target_pos %in% c("WR", "TE")) {
    filtered_df <- df %>% 
      filter(position == target_pos) %>% 
      distinct(pfr_player_name, .keep_all = TRUE) %>%
      select(-c(starts_with("defensive"), starts_with("interceptions"), starts_with("kick"), starts_with("rushing"),
                year.x, year.y, fumbles_fum, fumbles_rec,
                starts_with("punt"), starts_with("passing"), rookie_contract_apy, season, round, pick,
                position, age, college, team, gsis_id, state_province)) %>%  
      mutate(
        blue_chip = ifelse(blue_chip == "Yes", 1, 0),
        earned_second_contract = ifelse(second_contract_apy > 0, 1, 0)
      ) %>%
      select(pfr_player_name, everything())
    
  } else if (target_pos %in% c("IDL", "EDGE", "ILB", "CB", "SAF")) {
    filtered_df <- df %>% 
      filter(position == target_pos) %>% 
      distinct(pfr_player_name, .keep_all = TRUE) %>%
      select(-c(starts_with("passing"), starts_with("rushing"), starts_with("receiving"), starts_with("fumbles"),
                starts_with("kick"), starts_with("punt"), rookie_contract_apy, year.x, year.y, season, round, pick,
                position, age, college, team, gsis_id, state_province)) %>% 
      mutate(
        blue_chip = ifelse(blue_chip == "Yes", 1, 0),
        earned_second_contract = ifelse(second_contract_apy > 0, 1, 0)
      ) %>%
      select(pfr_player_name, everything())
    
  } else if (target_pos == "QB") {
    filtered_df <- df %>% 
      filter(position == target_pos) %>% 
      distinct(pfr_player_name, .keep_all = TRUE) %>%
      select(-c(starts_with("defensive"), starts_with("interceptions"), starts_with("kick"), fumbles_rec, fumbles_fum,
                starts_with("receiving"),
                year.x, year.y, 
                starts_with("punt"), rookie_contract_apy, season, round, pick,
                position, age, college, team, gsis_id, state_province)) %>%  
      mutate(
        blue_chip = ifelse(blue_chip == "Yes", 1, 0),
        earned_second_contract = ifelse(second_contract_apy > 0, 1, 0)
      ) %>%
      select(pfr_player_name, everything())
  } else if (target_pos == "RB") {
    filtered_df <- df %>% 
      filter(position == target_pos) %>% 
      distinct(pfr_player_name, .keep_all = TRUE) %>%
      select(-c(starts_with("defensive"), starts_with("interceptions"), starts_with("kick"),
                year.x, year.y, fumbles_fum, fumbles_rec,
                starts_with("punt"), starts_with("passing"), rookie_contract_apy, season, round, pick,
                position, age, college, team, gsis_id, state_province)) %>%  
      mutate(
        blue_chip = ifelse(blue_chip == "Yes", 1, 0),
        earned_second_contract = ifelse(second_contract_apy > 0, 1, 0)
      ) %>%
      select(pfr_player_name, everything())
    
  }
  
  verify_features(names(filtered_df), df)
  
  return(filtered_df)
}


# Run the build dataset from previous week and rename some of the positions
df <- build_dataset() %>% 
  mutate(position = case_when(
    position == "DB" ~ "CB",
    position %in% c("DE", "OLB") ~ "EDGE",
    position %in% c("NT", "DT", "DL") ~ "IDL",
    position == "S" ~ "SAF",
    TRUE ~ position
  ))

# Will run this for each position
positions <- c("QB")

for (p in positions) {
  pos_data <- build_position_file(p)
  file_path <- paste0("model_inputs/", tolower(p), "_inputs.rds")
  saveRDS(pos_data, file = file_path)
}
