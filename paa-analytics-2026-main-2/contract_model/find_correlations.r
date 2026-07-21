source("build_dataset.r")

# I needed a CFBD API Key to run the college stats from the CFBD package
Sys.setenv(CFBD_API_KEY = "FSTfNBvkTL0ujOHmQg/86ygKXl3Sq4IrIQ7/tGaKRI6j1IbVGFbb86U+mom1pSOC")

# Builds entire dataset
df <- build_dataset()

# RBs
rb <- build_dataset(pos = "RB") %>% 
  mutate(blue_chip = ifelse(blue_chip == "Yes", 1, 0)) %>% 
  select(-c(starts_with("defensive"), starts_with("interceptions"), starts_with("kicking"), year.x, year.y,
            starts_with("punting"), season, round, pick))

# QBs
qb <- build_dataset(pos = "QB") %>% 
  select(-c(starts_with("defensive"), starts_with("interceptions"), starts_with("kick"), year.x, year.y, 
            starts_with("punt"), rookie_contract_apy, season, round, pick)) %>%  
  mutate(blue_chip = ifelse(blue_chip == "Yes", 1, 0)) 

# ILB
ilb <- build_dataset(pos = "ILB") %>% 
  select(-c(starts_with("passing"), starts_with("rushing"), starts_with("receiving"), starts_with("fumbles"),
            starts_with("kick"), starts_with("punt"), rookie_contract_apy, year.x, year.y, season, round, pick)) %>% 
  mutate(blue_chip = ifelse(blue_chip == "Yes", 1, 0)) 
 
# Functions to get correlations with second_contract_apy
get_correlations <- function(df,
                             target,
                             p_cutoff = 0.99, # a p-cutoff of 0.05 is too low bc of low sample size, obviously don't want too high but even 0.1 and there aren't that many variables under that
                             method = "pearson") {
  
  numeric_vars <- df %>%
    select(where(is.numeric)) %>%
    names()
  
  vars <- setdiff(numeric_vars, target)
  
  results <- map_dfr(vars, function(var) {
    
    temp <- df %>%
      select(all_of(c(target, var))) %>%
      na.omit()
    
    # Skip if too few observations or no variance
    if (nrow(temp) < 3 ||
        sd(temp[[target]]) == 0 ||
        sd(temp[[var]]) == 0) {
      return(NULL)
    }
    
    test <- cor.test(
      temp[[target]],
      temp[[var]],
      method = method
    )
    
    tibble(
      variable = var,
      correlation = unname(test$estimate),
      p_value = test$p.value,
      n = nrow(temp)
    )
  })
  
  results %>%
    filter(p_value < p_cutoff) %>%
    arrange(desc(abs(correlation)))
}


# Run RB
rb_corr <- get_correlations(rb, target = "second_contract_apy")

# Run QB
qb_corr <- get_correlations(qb, target = "second_contract_apy")

# Run ILB
ilb_corr <- get_correlations(ilb, target = "second_contract_apy")






#################### WR #################### 

wr <- build_dataset(pos = "wr") %>% filter(!is.na(gsis_id)) %>% distinct(gsis_id, .keep_all = TRUE) %>% 
  select(-c(starts_with("passing"), starts_with("defensive"), starts_with("interceptions"),
            starts_with("kicking"), starts_with("punting"), starts_with("punt"), starts_with("fumbles"),
            rookie_contract_apy, year.x, year.y, season, round, pick)) %>%
  mutate(blue_chip = ifelse(blue_chip == "Yes", 1, 0))

wr_corr <- get_correlations(wr, target = "second_contract_apy")
wr_top5 <- wr_corr %>% head(5)


#################### TE #################### 
te <- build_dataset(pos = "TE")%>%
  filter(!is.na(gsis_id)) %>%
  distinct(gsis_id, .keep_all = TRUE) %>%
  select(-c(starts_with("passing"), starts_with("defensive"), starts_with("interceptions"),
            starts_with("kicking"), starts_with("punting"), starts_with("punt"),
            starts_with("kick_returns"), starts_with("punt_returns"), starts_with("fumbles"),
            rookie_contract_apy, year.x, year.y, season, round, pick)) %>%
  mutate(blue_chip = ifelse(blue_chip == "Yes", 1, 0))

te_corr <- get_correlations(te, target = "second_contract_apy")
te_top5 <- te_corr %>% head(5)


#cornerbacks
cb <- df %>%
 filter(position %in% c("CB", "DB")) %>%
 filter(!is.na(gsis_id)) %>%
 distinct(gsis_id, .keep_all = TRUE) %>%
 select(-c(starts_with("passing"), starts_with("rushing"), starts_with("defensive"),
           starts_with("kicking"), starts_with("punting"), starts_with("punt"),
           starts_with("kick_returns"), starts_with("punt_returns"), starts_with("fumbles"),
           rookie_contract_apy, year.x, year.y, season, round, pick)) %>%
 mutate(blue_chip = ifelse(blue_chip == "Yes", 1, 0))

cb_corr <- get_correlations(cb, target = "second_contract_apy")
cb_top5 <- cb_corr %>% head(5)




#safeties
safety <- df %>%
 filter(position == "S") %>%
 filter(!is.na(gsis_id)) %>%
 distinct(gsis_id, .keep_all = TRUE) %>%
 select(-c(starts_with("passing"), starts_with("rushing"), starts_with("receiving"),
           starts_with("kicking"), starts_with("punting"), starts_with("punt"),
           starts_with("kick_returns"), starts_with("punt_returns"), starts_with("fumbles"),
           rookie_contract_apy, year.x, year.y, season, round, pick)) %>%
 mutate(blue_chip = ifelse(blue_chip == "Yes", 1, 0))

s_corr <- get_correlations(safety, target = "second_contract_apy")
s_top5 <- s_corr %>% head(5)




#offensive tackles
ot <- df %>%
 filter(position %in% c("T", "OT")) %>%
 filter(!is.na(gsis_id)) %>%
 distinct(gsis_id, .keep_all = TRUE) %>%
 select(-c(starts_with("passing"), starts_with("rushing"), starts_with("receiving"),
           starts_with("defensive"), starts_with("interceptions"), starts_with("kicking"),
           starts_with("punting"), starts_with("punt"), starts_with("kick"),
           starts_with("fumbles"), rookie_contract_apy, year.x, year.y, season, round, pick)) %>%
 mutate(blue_chip = ifelse(blue_chip == "Yes", 1, 0))

ot_corr <- get_correlations(ot, target = "second_contract_apy")
ot_top5 <- ot_corr %>% head(5)




#offensive guards
guard <- df %>%
 filter(position %in% c("G", "OG")) %>%
 filter(!is.na(gsis_id)) %>%
 distinct(gsis_id, .keep_all = TRUE) %>%
 select(-c(starts_with("passing"), starts_with("rushing"), starts_with("receiving"),
           starts_with("defensive"), starts_with("interceptions"), starts_with("kicking"),
           starts_with("punting"), starts_with("punt"), starts_with("kick"),
           starts_with("fumbles"), rookie_contract_apy, year.x, year.y, season, round, pick)) %>%
 mutate(blue_chip = ifelse(blue_chip == "Yes", 1, 0))

g_corr <- get_correlations(guard, target = "second_contract_apy")
g_top5 <- g_corr %>% head(5)




#centers
center <- df %>%
 filter(position == "C") %>%
 filter(!is.na(gsis_id)) %>%
 distinct(gsis_id, .keep_all = TRUE) %>%
 select(-c(starts_with("passing"), starts_with("rushing"), starts_with("receiving"),
           starts_with("defensive"), starts_with("interceptions"), starts_with("kicking"),
           starts_with("punting"), starts_with("punt"), starts_with("kick"),
           starts_with("fumbles"), rookie_contract_apy, year.x, year.y, season, round, pick)) %>%
 mutate(blue_chip = ifelse(blue_chip == "Yes", 1, 0))

c_corr <- get_correlations(center, target = "second_contract_apy")
c_top5 <- c_corr %>% head(5)


# EDGE (DE / OLB)
edge <- df %>%
  filter(position %in% c("DE", "OLB")) %>%
  filter(!is.na(gsis_id)) %>%
  distinct(gsis_id, .keep_all = TRUE) %>%
  select(-c(starts_with("passing"), starts_with("rushing"), starts_with("receiving"),
            starts_with("kicking"), starts_with("punting"), starts_with("punt"),
            starts_with("kick_returns"), starts_with("punt_returns"),
            rookie_contract_apy, year.x, year.y, season, round, pick)) %>%
  mutate(blue_chip = ifelse(blue_chip == "Yes", 1, 0))

edge_corr <- get_correlations(edge, target = "second_contract_apy")
edge_top5 <- edge_corr %>% head(5)

# INTERIOR DL (NT / DT / DL)
idl <- df %>%
  filter(position %in% c("NT", "DT", "DL")) %>%
  filter(!is.na(gsis_id)) %>%
  distinct(gsis_id, .keep_all = TRUE) %>%
  select(-c(starts_with("passing"), starts_with("rushing"), starts_with("receiving"),
            starts_with("kicking"), starts_with("punting"), starts_with("punt"),
            starts_with("kick_returns"), starts_with("punt_returns"),
            rookie_contract_apy, year.x, year.y, season, round, pick)) %>%
  mutate(blue_chip = ifelse(blue_chip == "Yes", 1, 0))

idl_corr <- get_correlations(idl, target = "second_contract_apy")
idl_top5 <- idl_corr %>% head(5)

####################################################################################

# kickers
kicker <- df %>%
  filter(position == "K") %>%
  filter(!is.na(gsis_id)) %>%
  distinct(gsis_id, .keep_all = TRUE) %>%
  select(-c(starts_with("passing"), starts_with("rushing"), starts_with("receiving"),
            starts_with("defensive"), starts_with("interceptions"), rookie_contract_apy,
            year.x, year.y, season, round, pick)) %>%
  mutate(blue_chip = ifelse(blue_chip == "Yes", 1, 0))

k_corr <- get_correlations(kicker, target = "second_contract_apy")
k_top5 <- k_corr %>% head(5)

# punters
punter <- df %>%
  filter(position == "P") %>%
  filter(!is.na(gsis_id)) %>%
  distinct(gsis_id, .keep_all = TRUE) %>%
  select(-c(starts_with("passing"), starts_with("rushing"), starts_with("receiving"),
            starts_with("defensive"), starts_with("interceptions"), rookie_contract_apy,
            year.x, year.y, season, round, pick)) %>%
  mutate(blue_chip = ifelse(blue_chip == "Yes", 1, 0))

p_corr <- get_correlations(punter, target = "second_contract_apy")
p_top5 <- p_corr %>% head(5)
