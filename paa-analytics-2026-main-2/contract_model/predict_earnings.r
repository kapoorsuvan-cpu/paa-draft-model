library(tidyverse)
library(workflows)
library(parsnip)
library(recipes)
library(hardhat)
library(xgboost)

college_stats <- readRDS("data/college_stats_2025.rds")
recruiting_data <- readRDS("data/recruiting_2020_2026.rds")

clean_name <- function(name) {
  name %>%
    tolower() %>%
    stringi::stri_trans_general("Latin-ASCII") %>%
    str_replace_all("\\b(jr|sr|ii|iii|iv|v)\\b\\.?", "") %>%
    str_replace_all("[[:punct:]]", "") %>%
    str_squish()
}

build_position_file <- function(target_position, df) {
  if (target_position %in% c("RB", "WR", "TE")) {
    df %>%
      filter(position == target_position) %>%
      select(-c(starts_with("defensive"), starts_with("interceptions"),
                starts_with("kick"), year, starts_with("punt"),
                starts_with("passing"), position, team, state_province)) %>%
      mutate(blue_chip = ifelse(blue_chip == "Yes", 1, 0))
  } else if (target_position %in% c("IDL", "EDGE", "ILB", "CB", "SAF")) {
    df %>%
      filter(position == target_position) %>%
      select(-c(starts_with("passing"), starts_with("rushing"),
                starts_with("receiving"), starts_with("fumbles"),
                starts_with("kick"), starts_with("punt"), position,
                team, state_province)) %>%
      mutate(blue_chip = ifelse(blue_chip == "Yes", 1, 0))
  } else if (target_position == "QB") {
    df %>%
      filter(position == target_position) %>%
      select(-c(starts_with("defensive"), starts_with("interceptions"),
                starts_with("kick"), year, starts_with("punt"), position,
                team, state_province)) %>%
      mutate(blue_chip = ifelse(blue_chip == "Yes", 1, 0))
  } else {
    stop("Unsupported position: ", target_position)
  }
}

get_college_stats <- function(player_name) {
  player_stats <- college_stats %>%
    mutate(
      player = clean_name(player),
      position = case_when(
        position == "DB" ~ "CB",
        position %in% c("DE", "OLB") ~ "EDGE",
        position %in% c("NT", "DT", "DL") ~ "IDL",
        position == "S" ~ "SAF",
        TRUE ~ position
      )
    ) %>%
    filter(player == player_name)

  if (nrow(player_stats) == 0) stop("Player not found.")

  positions <- unique(player_stats$position)
  supported <- intersect(positions, c("QB", "RB", "WR", "TE", "IDL", "EDGE", "ILB", "CB", "SAF"))
  if (length(supported) != 1) stop("Player does not have one supported position.")

  position <- supported[[1]]
  joined <- player_stats %>%
    filter(position == !!position) %>%
    left_join(recruiting_data %>% select(-year),
              by = c("player" = "pfr_player_name", "position"))

  list(player = build_position_file(position, joined), position = position)
}

predict_second_contract <- function(pos, new_data, output_dir = "model_outputs") {
  apy_model <- readRDS(file.path(output_dir, paste0(pos, "_model.rds")))$workflow
  contract_model <- readRDS(file.path(output_dir, paste0(pos, "_contract_model.rds")))$workflow

  apy_pred <- predict(apy_model, new_data) %>%
    mutate(pred_second_contract_apy = expm1(.pred)) %>%
    select(pred_second_contract_apy)

  contract_pred <- predict(contract_model, new_data, type = "prob") %>%
    rename(pred_contract_prob = .pred_1)

  bind_cols(new_data, contract_pred, apy_pred)
}

predict_player <- function(player_name) {
  player <- get_college_stats(clean_name(player_name))
  predictions <- predict_second_contract(
    pos = tolower(player$position),
    new_data = player$player
  )

  list(
    player_name = stringr::str_to_title(player$player$player[[1]]),
    position = player$position,
    predictions = predictions
  )
}
