library(tidyverse)
library(tidymodels)
library(finetune)
library(xgboost)
library(vip)

# Predict second contract APY
train_xgb_apy <- function(pos,
                             target_variable = "second_contract_apy_log",
                             params = list(
                               trees = 500,
                               tree_depth = 6,
                               learn_rate = 0.05,
                               min_n = 10,
                               loss_reduction = 0,
                               sample_size = 1,
                               mtry = NULL
                             ),
                             seed = 123,
                             output_dir = "model_outputs") {
  
  set.seed(seed)
  
  # Load data
  df <- readRDS(paste0("model_inputs/", pos, "_inputs.rds")) %>%
    mutate(second_contract_apy_log = log1p(second_contract_apy)) %>%
    select(-c(pfr_player_name, earned_second_contract, second_contract_apy)) %>%
    mutate(across(everything(), ~ replace_na(., 0)))
  
  if (pos %in% c("wr", "te")) {
    
    constraints <- c(
      receiving_rec = 1,
      receiving_yds = 1,
      receiving_td = 1,
      receiving_ypr = 1,
      receiving_long = 1,
      fumbles_lost = -1,
      stars = 1,
      ranking = 1,
      rating = 1,
      blue_chip = 1
    )
    
  } else if (pos == "rb") {
    constraints <- c(
    rushing_car = 1,
    rushing_yds = 1,
    rushing_td = 1,
    rushing_ypc = 1,
    rushing_long = 1,
    receiving_rec = 1,
    receiving_yds = 1,
    receiving_td = 1,
    receiving_ypr = 1,
    receiving_long = 1,
    fumbles_lost = -1,
    stars = 1,
    ranking = 1,
    ratings = 1,
    blue_chip = 1
    )
  } else if (pos == "qb") {
    constraints <- c(
    passing_completions = 1,
    passing_att = 1,
    passing_pct = 1,
    passing_yds = 1,
    passing_td = 1,
    passing_int = 1,
    passing_ypa = 1,
    rushing_car = 1,
    rushing_yds = 1,
    rushing_td = 1,
    rushing_ypc = 1,
    rushing_long = 1,
    fumbles_lost = -1,
    stars = 1,
    ranking = 1,
    rating = 1,
    blue_chip = 1
    )
  } else if (pos %in% c("idl", "edge", "ilb", "cb", "saf")) {
    constraints <- c(
      defensive_solo = 1,
      defensive_tot = 1,
      defensive_tfl = 1,
      defensive_sacks = 1,
      defensive_qb_hur = 1,
      interceptions_int = 1,
      interceptions_yds = 1,
      interceptions_avg = 1,
      interceptions_td = 1,
      defensive_pd = 1,
      defensive_td = 1,
      stars = 1,
      ranking = 1,
      rating = 1,
      blue_chip = 1
    )
  }
  
  
  # Train/test split
  split <- initial_split(df, prop = 0.8)
  train <- training(split)
  test  <- testing(split)
  
  predictors <- train %>%
    select(-all_of(target_variable)) %>%
    names()
  
  mono <- sapply(predictors, function(x) {
    if (x %in% names(constraints))
      constraints[[x]]
    else
      0
  })
  
  mono_string <- paste0("(", paste(mono, collapse = ","), ")")
  
  # Recipe
  rec <- recipe(as.formula(paste(target_variable, "~ .")), data = train) %>%
    step_zv(all_predictors()) %>%
    step_impute_median(all_numeric_predictors())
  
  # Model spec (manual params)
  xgb_spec <-
    boost_tree(
      trees = params$trees,
      tree_depth = params$tree_depth,
      learn_rate = params$learn_rate,
      min_n = params$min_n,
      loss_reduction = params$loss_reduction,
      sample_size = params$sample_size,
      mtry = params$mtry %||% floor(sqrt(ncol(train) - 1))
    ) %>%
    set_engine(
    "xgboost",
    monotone_constraints = mono_string
  ) %>%
    set_mode("regression")
  
  wf <- workflow() %>%
    add_recipe(rec) %>%
    add_model(xgb_spec)
  
  # Fit model
  fit <- fit(wf, data = train)
  
  # Predictions
  preds <- predict(fit, test) %>%
    bind_cols(test %>% select(all_of(target_variable)))
  
  metrics <- metric_set(rmse, mae, rsq)(
    preds,
    truth = !!sym(target_variable),
    estimate = .pred
  )
  
  # Extract booster correctly
  booster <- extract_fit_parsnip(fit)$fit
  
  importance <- xgb.importance(model = booster)
  
  # fallback guard
  if (nrow(importance) > 0) {
    importance_plot <- xgb.plot.importance(importance, top_n = 20)
  } else {
    importance_plot <- NULL
    warning("No feature importance (model may be underfitting or not splitting)")
  }
  
  # Save outputs
  if (!dir.exists(output_dir)) dir.create(output_dir)
  
  saveRDS(
    list(
      workflow = fit,
      train = train
    ),
    file = file.path(
      output_dir,
      paste0(pos, "_model.rds")
    )
  )
  
  
  # Return everything
  list(
    model = fit,
    metrics = metrics,
    importance = importance,
    test_predictions = preds,
    train = train,
    test = test
  )
}

# Parameter tuning
tune_xgb_apy <- function(pos) {
  
  # Parameter combinations to test
  param_grid <- expand.grid(
    trees = c(200, 500, 1000),
    tree_depth = c(3, 5, 8),
    learn_rate = c(0.01, 0.05, 0.1)
  )
  
  results <- tibble()
  
  for (i in 1:nrow(param_grid)) {
    
    cat("Running model", i, "of", nrow(param_grid), "\n")
    
    model <- train_xgb_apy(
      pos,
      params = list(
        trees = param_grid$trees[i],
        tree_depth = param_grid$tree_depth[i],
        learn_rate = param_grid$learn_rate[i],
        min_n = 10,
        loss_reduction = 0,
        sample_size = 1,
        mtry = NULL
      )
    )
    
    metrics <- model$metrics
    
    rmse_val <- metrics %>%
      filter(.metric == "rmse") %>%
      pull(.estimate)
    
    mae_val <- metrics %>%
      filter(.metric == "mae") %>%
      pull(.estimate)
    
    rsq_val <- metrics %>%
      filter(.metric == "rsq") %>%
      pull(.estimate)
    
    # Store performance for each parameter combination
    results <- bind_rows(
      results,
      tibble(
        trees = param_grid$trees[i],
        tree_depth = param_grid$tree_depth[i],
        learn_rate = param_grid$learn_rate[i],
        rmse = rmse_val,
        mae = mae_val,
        rsq = rsq_val
      )
    )
  }
  
  # Select parameter set with lowest RMSE
  best_params <- results %>%
    arrange(rmse) %>%
    slice(1)
  
  return(
    list(
      all_results = results,
      best_params = best_params
    )
  )
}

#------------------------------------------------------------------------

# Probability of second contract
train_xgb_contract <- function(pos,
                               target_variable = "earned_second_contract",
                               params = list(
                                 trees = 500,
                                 tree_depth = 6,
                                 learn_rate = 0.05,
                                 min_n = 2,
                                 loss_reduction = 0,
                                 sample_size = 1,
                                 mtry = NULL
                               ),
                               seed = 123,
                               output_dir = "model_outputs") {
  
  set.seed(seed)
  
  # Load data
  df <- readRDS(paste0("model_inputs/", pos, "_inputs.rds")) %>%
    select(-c(pfr_player_name, second_contract_apy)) %>% 
    mutate(across(everything(), ~ replace_na(., 0)))
  
  # Convert target to factor for classification
  df <- df %>%
    mutate(
      earned_second_contract = factor(
        earned_second_contract,
        levels = c(0, 1)
      )
    )
  
  if (pos %in% c("wr", "te")) {
    
    constraints <- c(
      receiving_rec = 1,
      receiving_yds = 1,
      receiving_td = 1,
      receiving_ypr = 1,
      receiving_long = 1,
      fumbles_lost = -1,
      stars = 1,
      ranking = 1,
      rating = 1,
      blue_chip = 1
    )
    
  } else if (pos == "rb") {
    constraints <- c(
      rushing_car = 1,
      rushing_yds = 1,
      rushing_td = 1,
      rushing_ypc = 1,
      rushing_long = 1,
      receiving_rec = 1,
      receiving_yds = 1,
      receiving_td = 1,
      receiving_ypr = 1,
      receiving_long = 1,
      fumbles_lost = -1,
      stars = 1,
      ranking = 1,
      ratings = 1,
      blue_chip = 1
    )
  } else if (pos == "qb") {
    constraints <- c(
      passing_completions = 1,
      passing_att = 1,
      passing_pct = 1,
      passing_yds = 1,
      passing_td = 1,
      passing_int = 1,
      passing_ypa = 1,
      rushing_car = 1,
      rushing_yds = 1,
      rushing_td = 1,
      rushing_ypc = 1,
      rushing_long = 1,
      fumbles_lost = -1,
      stars = 1,
      ranking = 1,
      rating = 1,
      blue_chip = 1
    )
  } else if (pos %in% c("idl", "edge", "ilb", "cb", "saf")) {
    constraints <- c(
      defensive_solo = 1,
      defensive_tot = 1,
      defensive_tfl = 1,
      defensive_sacks = 1,
      defensive_qb_hur = 1,
      interceptions_int = 1,
      interceptions_yds = 1,
      interceptions_avg = 1,
      interceptions_td = 1,
      defensive_pd = 1,
      defensive_td = 1,
      stars = 1,
      ranking = 1,
      rating = 1,
      blue_chip = 1
    )
  }
  
  # Train/test split
  split <- initial_split(
    df,
    prop = 0.8,
    strata = earned_second_contract
  )
  
  train <- training(split)
  test <- testing(split)
  
  predictors <- train %>%
    select(-all_of(target_variable)) %>%
    names()
  
  mono <- sapply(predictors, function(x) {
    if (x %in% names(constraints))
      constraints[[x]]
    else
      0
  })
  
  mono_string <- paste0("(", paste(mono, collapse = ","), ")")
  
  # Recipe
  rec <- recipe(
    as.formula(paste(target_variable, "~ .")),
    data = train
  ) %>%
    step_zv(all_predictors()) %>%
    step_impute_median(all_numeric_predictors())
  
  # Model specification
  xgb_spec <-
    boost_tree(
      trees = params$trees,
      tree_depth = params$tree_depth,
      learn_rate = params$learn_rate,
      min_n = params$min_n,
      loss_reduction = params$loss_reduction,
      sample_size = params$sample_size,
      mtry = params$mtry %||% floor(sqrt(ncol(train) - 1))
    ) %>%
    set_engine("xgboost",
               monotone_constraints = mono_string) %>%
    set_mode("classification")
  
  wf <- workflow() %>%
    add_recipe(rec) %>%
    add_model(xgb_spec)
  
  # Fit model
  fit <- fit(wf, data = train)
  
  # Predictions
  class_preds <- predict(fit, test)
  
  prob_preds <- predict(
    fit,
    test,
    type = "prob"
  )
  
  preds <- bind_cols(
    class_preds,
    prob_preds,
    test %>% select(all_of(target_variable))
  )
  
  # Classification metrics
  metrics <- bind_rows(
    accuracy(
      preds,
      truth = !!sym(target_variable),
      estimate = .pred_class
    ),
    roc_auc(
      preds,
      truth = !!sym(target_variable),
      .pred_1
    )
  )
  
  # Feature importance
  booster <- extract_fit_parsnip(fit)$fit
  
  importance <- xgb.importance(model = booster)
  
  # Save model
  if (!dir.exists(output_dir)) {
    dir.create(output_dir)
  }
  
  saveRDS(
    list(
      workflow = fit,
      train = train
    ),
    file = file.path(
      output_dir,
      paste0(pos, "_contract_model.rds")
    )
  )
  
  # Return outputs
  list(
    model = fit,
    metrics = metrics,
    importance = importance,
    test_predictions = preds,
    train = train,
    test = test
  )
}

# Combine both models' outputs into one rds per position
build_position_output <- function(pos, output_dir = "model_outputs") {
  
  apy_model      <- train_xgb_apy(pos, output_dir = output_dir)
  contract_model <- train_xgb_contract(pos, output_dir = output_dir)
  
  df <- readRDS(paste0("model_inputs/", pos, "_inputs.rds"))
  
  # APY projection (regression) -- score every player
  apy_preds <- predict(apy_model$model, df) %>%
    rename(pred_second_contract_apy = .pred)
  
  # Second-contract probability
  df_fac <- df %>%
    mutate(earned_second_contract = factor(earned_second_contract, levels = c(0, 1)))
  contract_preds <- predict(contract_model$model, df_fac, type = "prob") %>%
    select(pred_contract_prob = .pred_1)
  
  projections <- df %>%
    select(pfr_player_name) %>%
    bind_cols(contract_preds, apy_preds)
  
  out <- list(
    position            = pos,
    player_projections  = projections,
    apy_metrics         = apy_model$metrics,
    contract_metrics    = contract_model$metrics,
    apy_importance      = apy_model$importance,
    contract_importance = contract_model$importance
  )
  
  if (!dir.exists(output_dir)) dir.create(output_dir)
  saveRDS(out, file.path(output_dir, paste0(pos, "_outputs.rds")))
  
  out
}

# Run every position group -> model_outputs/pos_outputs.rds
positions <- c("cb", "edge", "idl", "ilb", "qb", "rb", "saf", "te", "wr")

all_outputs <- map(positions, function(p) {
  message("Building: ", p)
  tryCatch(
    build_position_output(p),
    error = function(e) {
      message("  skipped ", p, ": ", conditionMessage(e))
      NULL
    }
  )
})
names(all_outputs) <- positions


# SHAP ##############################################################
library(shapviz)

obj <- readRDS("model_outputs/rb_model.rds")

fit <- obj$workflow
train <- obj$train

booster <- extract_fit_parsnip(fit)$fit

X <- train %>%
  select(-second_contract_apy_log)

sv <- shapviz(
  booster,
  X_pred = as.matrix(X),
  X = X
)

sv_importance(sv, kind = "beeswarm")

sv_dependence(sv, "receiving_yds")
sv_dependence(sv, "stars")
sv_dependence(sv, "ranking")
sv_dependence(sv, "receiving_rec")

# PDP ##############################################################
library(pdp)

obj <- readRDS("model_outputs/wr_model.rds")

fit <- obj$workflow
train <- obj$train

booster <- extract_fit_parsnip(fit)$fit

X <- train %>%
  select(-second_contract_apy_log)

p <- partial(
  object = booster,
  pred.var = "receiving_yds",
  train = X,
  pred.fun = function(object, newdata) {
    predict(object, newdata = as.matrix(newdata))
  }
)

autoplot(p)


p <- partial(
  object = booster,
  pred.var = "ranking",
  train = X,
  pred.fun = function(object, newdata) {
    predict(object, newdata = as.matrix(newdata))
  }
)

autoplot(p)

p <- partial(
  object = booster,
  pred.var = "receiving_ypr",
  train = X,
  pred.fun = function(object, newdata) {
    predict(object, newdata = as.matrix(newdata))
  }
)

autoplot(p)

p <- partial(
  object = booster,
  pred.var = "rushing_car",
  train = X,
  pred.fun = function(object, newdata) {
    predict(object, newdata = as.matrix(newdata))
  }
)

autoplot(p)

p <- partial(
  object = booster,
  pred.var = "stars",
  train = X,
  pred.fun = function(object, newdata) {
    predict(object, newdata = as.matrix(newdata))
  }
)

autoplot(p)

p <- partial(
  object = booster,
  pred.var = "receiving_rec",
  train = X,
  pred.fun = function(object, newdata) {
    predict(object, newdata = as.matrix(newdata))
  }
)

autoplot(p)
