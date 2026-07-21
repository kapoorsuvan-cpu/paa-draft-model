library(cfbfastR)
library(tidyverse)

dir.create("data", showWarnings = FALSE)

college_stats <- cfbd_stats_season_player(year = 2025)
saveRDS(college_stats, "data/college_stats_2025.rds", compress = "xz")

recruiting_data <- map_dfr(2020:2026, function(recruiting_year) {
  cfbd_recruiting_player(year = recruiting_year, recruit_type = "HighSchool")
}) %>%
  select(year, pfr_player_name = name, position, stars, ranking, rating,
         state_province, committed_to) %>%
  mutate(
    pfr_player_name = pfr_player_name %>%
      tolower() %>%
      stringi::stri_trans_general("Latin-ASCII") %>%
      str_replace_all("\\b(jr|sr|ii|iii|iv|v)\\b\\.?", "") %>%
      str_replace_all("[[:punct:]]", "") %>%
      str_squish(),
    blue_chip = ifelse(stars >= 4, "Yes", "No")
  )

saveRDS(recruiting_data, "data/recruiting_2020_2026.rds", compress = "xz")
