library(nflverse)
library(cfbfastR)
library(tidyverse)
library(nflreadr)

clean_name <- function(name) {
  
  name %>%
    
    # lowercase
    tolower() %>%
    
    # remove accents
    stringi::stri_trans_general("Latin-ASCII") %>%
    
    # remove suffixes
    str_replace_all("\\b(jr|sr|ii|iii|iv|v)\\b\\.?", "") %>%
    
    # remove punctuation
    str_replace_all("[[:punct:]]", "") %>%
    
    # remove extra spaces
    str_squish()
}

get_draft_picks <- function() {
  
  # Load draft picks and get the necessary years 2010-2020
  draft_picks <- load_draft_picks(seasons = 2010:2020) %>% 
    
    # filter to rounds 5-7
    filter(round >= 5 & round <= 7) %>% 
    
    # keep gsis_id so downstream joins use a real ID instead of matching on name
    select(gsis_id, pfr_player_name, position, season, round, pick, age, college, team) %>% 
    
    # call clean name
    mutate(pfr_player_name = clean_name(pfr_player_name))
  
  return(draft_picks)
}

get_contracts <- function() {
  
  contracts_df <- load_contracts() %>%
    select(player, position, gsis_id, inflated_apy, year_signed, years) %>%
    mutate(inflated_apy = as.numeric(inflated_apy), 
           year_signed = as.numeric(year_signed)) %>%
    filter(!is.na(gsis_id))
  
  return(contracts_df)
}

get_second_contract_data <- function(contract_data) {
  
  cleaned_tracks <- contract_data %>%
    # Remove any contracts under the minimum(mostly practice squad elevation contracts)
    filter(!(years == 1 & inflated_apy < 1200000)) %>%
    group_by(gsis_id, year_signed) %>%
    # Resolve duplicate entries in the same year by keeping the highest value deal
    # i.e If a player was traded in their final year of rookie deal and then signed an extension - Champ Bailey
    slice_max(order_by = inflated_apy, n = 1, with_ties = FALSE) %>%
    ungroup()
  
  # Chronologically rank each player's contracts
  ranked_contracts <- cleaned_tracks %>%
    group_by(gsis_id) %>%
    arrange(year_signed, .by_group = TRUE) %>%
    mutate(contract_number = row_number()) %>%
    ungroup()
  
  # Isolate rookie contract for cross-validation
  rookie_contracts <- ranked_contracts %>%
    filter(contract_number == 1) %>%
    select(gsis_id, rookie_contract_apy = inflated_apy, rookie_year = year_signed)
  
  # Isolate second contract, ensuring it was signed in a later year than the rookie deal
  second_contracts <- ranked_contracts %>%
    filter(contract_number == 2) %>%
    left_join(rookie_contracts %>% select(gsis_id, rookie_year), by = "gsis_id") %>%
    filter(year_signed > rookie_year) %>%
    select(gsis_id, second_contract_apy = inflated_apy)
  
  all_players <- contract_data %>%
    distinct(gsis_id, player, position)
  
  # Join rookie and second contract APY onto all players
  # players without a second contract default to $0
  # return gsis_id only (not player/position) since we now join on ID, not name
  second_contracts_df <- all_players %>%
    left_join(rookie_contracts %>% select(gsis_id, rookie_contract_apy), by = "gsis_id") %>%
    left_join(second_contracts, by = "gsis_id") %>%
    mutate(second_contract_apy = ifelse(is.na(second_contract_apy), 0, second_contract_apy)) %>%
    select(gsis_id, rookie_contract_apy, second_contract_apy)
  
  return(second_contracts_df)
}

get_college_stats <- function() {
  
  college_stats <- tibble()
  
  # pull college stats for seasons corresponding to players drafted 2015-2020
  for (i in 2005:2020) {
    
    yearly_data <- cfbd_stats_season_player(year = i)
    # append each year into one dataframe, keep all stats
    college_stats <- bind_rows(
      college_stats,
      yearly_data
    )
  }
  
  college_stats <- college_stats %>%
    mutate(player = clean_name(player))
  
  return(college_stats)
}

get_recruiting_data <- function() {
  recruiting_data <- tibble()
  
  # pull 2015-2020 draft picks HS recruiting data
  for (i in 2005:2015) {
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

build_dataset <- function(pos = NULL, require_second_contract = FALSE) {
  draft_picks <- get_draft_picks()
  contracts_raw <- get_contracts()
  second_contracts <- get_second_contract_data(contracts_raw)
  college_stats <- get_college_stats()
  recruiting <- get_recruiting_data()
  
  # join contracts on gsis_id (real ID) instead of cleaned name
  # fixes players who share a cleaned name (e.g. 3x Michael Bennett) colliding into one match
  combined <- draft_picks %>%
    left_join(second_contracts, by = "gsis_id") %>%
    mutate(second_contract_apy = replace_na(second_contract_apy, 0))
  
  # collapse college stats to one row per player+school before joining
  college_stats_collapsed <- college_stats %>%
    group_by(player, team) %>%
    summarise(across(where(is.numeric), \(x) sum(x, na.rm=TRUE)), .groups = "drop") %>%
    mutate(college_clean = clean_name(team)) %>%
    select(-team)
  
  combined <- combined %>% 
    mutate(college_clean = clean_name(college)) %>% 
    left_join(college_stats_collapsed, by = c("pfr_player_name" = "player", "college_clean")) %>% 
    select(-college_clean)
  
  # dedup recruiting to one row per player+school
  # some players show up more than once under the same name/school (re-classifications,
  # multiple recruiting cycle entries, etc), which fans out the join below if left as-is
  # keep the highest-rated entry as the single source of truth per player
  recruiting_clean <- recruiting %>%
    mutate(committed_to = clean_name(committed_to)) %>%
    select(-position) %>%
    group_by(pfr_player_name, committed_to) %>%
    slice_max(order_by = rating, n = 1, with_ties = FALSE) %>%
    ungroup()
  
  combined <- combined %>%
    mutate(college_clean = clean_name(college)) %>%
    left_join(
      recruiting_clean,
      by = c("pfr_player_name", "college_clean" = "committed_to")
    ) %>%
    select(-college_clean)
  
  # safety net for any exact-duplicate rows slipping through
  combined <- combined %>% distinct()
  
  if (!is.null(pos)) {
    combined <- combined %>% filter(position == toupper(pos))
  }
  
  if (require_second_contract) {
    combined <- combined %>% filter(second_contract_apy > 0)
  }
  
  return(combined)
}
