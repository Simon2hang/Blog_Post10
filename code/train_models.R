library(tidyverse)
library(tidymodels)
library(xgboost)

set.seed(6400)



dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "models",
  recursive = TRUE,
  showWarnings = FALSE
)



df <- read_csv(
  "data/processed/f1_ml_data.csv",
  show_col_types = FALSE
)



df <- df %>%
  
  mutate(
    
    scored_points =
      factor(
        scored_points,
        levels = c(1, 0),
        labels = c("Yes", "No")
      ),
    
    constructor_id =
      factor(constructor_id),
    
    circuit_id =
      factor(circuit_id)
    
  )


train <- df %>%
  filter(data_split == "train")


validation <- df %>%
  filter(data_split == "validation")


test <- df %>%
  filter(data_split == "test")


train_full <- df %>%
  filter(data_split %in% c("train", "validation"))


cat(
  "\nTrain:",
  nrow(train),
  "\n"
)

cat(
  "Validation:",
  nrow(validation),
  "\n"
)

cat(
  "Test:",
  nrow(test),
  "\n"
)



add_grid_group <- function(data) {
  
  data %>%
    
    mutate(
      
      grid_group =
        case_when(
          
          grid_position <= 5 ~
            "1-5",
          
          grid_position <= 10 ~
            "6-10",
          
          grid_position <= 15 ~
            "11-15",
          
          TRUE ~
            "16+"
          
        )
      
    )
  
}


benchmark_rates <- train_full %>%
  
  add_grid_group() %>%
  
  group_by(
    grid_group
  ) %>%
  
  summarise(
    
    benchmark_prob =
      mean(
        scored_points == "Yes"
      ),
    
    .groups = "drop"
    
  )


benchmark_test <- test %>%
  
  add_grid_group() %>%
  
  left_join(
    benchmark_rates,
    by = "grid_group"
  ) %>%
  
  mutate(
    
    .pred_Yes =
      benchmark_prob,
    
    .pred_class =
      factor(
        if_else(
          .pred_Yes >= 0.5,
          "Yes",
          "No"
        ),
        levels = c("Yes", "No")
      )
    
  )



model_recipe <- recipe(
  
  scored_points ~
    
    qualifying_position +
    grid_position +
    missing_qualifying +
    grid_top10 +
    grid_top5 +
    quali_grid_change +
    
    previous_finish +
    previous_points +
    recent_avg_finish +
    recent_avg_points +
    recent_points_rate +
    recent_dnf_rate +
    
    constructor_recent_points +
    constructor_recent_finish +
    
    constructor_id +
    circuit_id,
  
  data = train
  
) %>%
  
  step_unknown(
    all_nominal_predictors()
  ) %>%
  
  step_novel(
    all_nominal_predictors()
  ) %>%
  
  step_dummy(
    all_nominal_predictors()
  ) %>%
  
  step_zv(
    all_predictors()
  )



logistic_spec <- logistic_reg() %>%
  
  set_engine(
    "glm"
  ) %>%
  
  set_mode(
    "classification"
  )


logistic_wf <- workflow() %>%
  
  add_recipe(
    model_recipe
  ) %>%
  
  add_model(
    logistic_spec
  )



logistic_validation_fit <- fit(
  
  logistic_wf,
  
  data = train
  
)


logistic_validation_preds <-
  
  predict(
    logistic_validation_fit,
    validation,
    type = "prob"
  ) %>%
  
  bind_cols(
    
    predict(
      logistic_validation_fit,
      validation,
      type = "class"
    )
    
  ) %>%
  
  bind_cols(
    
    validation %>%
      select(
        scored_points
      )
    
  )


logistic_validation_auc <-
  
  roc_auc(
    
    logistic_validation_preds,
    
    truth = scored_points,
    
    .pred_Yes
    
  ) %>%
  
  pull(
    .estimate
  )


cat(
  "\nLogistic validation ROC-AUC:",
  round(
    logistic_validation_auc,
    4
  ),
  "\n"
)



xgb_grid <- tribble(
  
  ~trees, ~tree_depth, ~learn_rate, ~min_n,
  
  300,     2,           0.05,        10,
  300,     3,           0.05,        10,
  500,     3,           0.03,        10,
  500,     4,           0.03,        10,
  500,     5,           0.03,        20,
  700,     3,           0.02,        20
  
)



evaluate_xgb <- function(
    trees,
    tree_depth,
    learn_rate,
    min_n
) {
  
  xgb_spec <- boost_tree(
    
    trees =
      trees,
    
    tree_depth =
      tree_depth,
    
    learn_rate =
      learn_rate,
    
    min_n =
      min_n,
    
    loss_reduction =
      0
    
  ) %>%
    
    set_engine(
      "xgboost",
      verbosity = 0
    ) %>%
    
    set_mode(
      "classification"
    )
  
  
  wf <- workflow() %>%
    
    add_recipe(
      model_recipe
    ) %>%
    
    add_model(
      xgb_spec
    )
  
  
  fitted <- fit(
    
    wf,
    
    data = train
    
  )
  
  
  validation_pred <- predict(
    
    fitted,
    
    validation,
    
    type = "prob"
    
  ) %>%
    
    bind_cols(
      
      validation %>%
        select(
          scored_points
        )
      
    )
  
  
  auc_value <- roc_auc(
    
    validation_pred,
    
    truth = scored_points,
    
    .pred_Yes
    
  ) %>%
    
    pull(
      .estimate
    )
  
  
  tibble(
    
    trees =
      trees,
    
    tree_depth =
      tree_depth,
    
    learn_rate =
      learn_rate,
    
    min_n =
      min_n,
    
    validation_auc =
      auc_value
    
  )
  
}



xgb_tuning_results <- pmap_dfr(
  
  xgb_grid,
  
  evaluate_xgb
  
) %>%
  
  arrange(
    desc(
      validation_auc
    )
  )


cat(
  "\n========================================\n"
)

cat(
  "XGBOOST VALIDATION RESULTS\n"
)

cat(
  "========================================\n"
)


print(
  xgb_tuning_results
)


write_csv(
  
  xgb_tuning_results,
  
  "data/processed/xgb_tuning_results.csv"
  
)


best_params <- xgb_tuning_results %>%
  
  slice(1)


cat(
  "\nBest XGBoost parameters:\n"
)


print(
  best_params
)



final_recipe <- recipe(
  
  scored_points ~
    
    qualifying_position +
    grid_position +
    missing_qualifying +
    grid_top10 +
    grid_top5 +
    quali_grid_change +
    
    previous_finish +
    previous_points +
    recent_avg_finish +
    recent_avg_points +
    recent_points_rate +
    recent_dnf_rate +
    
    constructor_recent_points +
    constructor_recent_finish +
    
    constructor_id +
    circuit_id,
  
  data = train_full
  
) %>%
  
  step_unknown(
    all_nominal_predictors()
  ) %>%
  
  step_novel(
    all_nominal_predictors()
  ) %>%
  
  step_dummy(
    all_nominal_predictors()
  ) %>%
  
  step_zv(
    all_predictors()
  )


final_logistic_wf <- workflow() %>%
  
  add_recipe(
    final_recipe
  ) %>%
  
  add_model(
    logistic_spec
  )


final_logistic_fit <- fit(
  
  final_logistic_wf,
  
  data = train_full
  
)



final_xgb_spec <- boost_tree(
  
  trees =
    as.integer(
      best_params$trees
    ),
  
  tree_depth =
    as.integer(
      best_params$tree_depth
    ),
  
  learn_rate =
    best_params$learn_rate,
  
  min_n =
    as.integer(
      best_params$min_n
    ),
  
  loss_reduction =
    0
  
) %>%
  
  set_engine(
    "xgboost",
    verbosity = 0
  ) %>%
  
  set_mode(
    "classification"
  )


final_xgb_wf <- workflow() %>%
  
  add_recipe(
    final_recipe
  ) %>%
  
  add_model(
    final_xgb_spec
  )


final_xgb_fit <- fit(
  
  final_xgb_wf,
  
  data = train_full
  
)


logistic_test_preds <- predict(
  
  final_logistic_fit,
  
  test,
  
  type = "prob"
  
) %>%
  
  bind_cols(
    
    predict(
      final_logistic_fit,
      test,
      type = "class"
    )
    
  ) %>%
  
  bind_cols(
    
    test %>%
      
      select(
        season,
        round,
        race_name,
        driver_name,
        scored_points
      )
    
  )


xgb_test_preds <- predict(
  
  final_xgb_fit,
  
  test,
  
  type = "prob"
  
) %>%
  
  bind_cols(
    
    predict(
      final_xgb_fit,
      test,
      type = "class"
    )
    
  ) %>%
  
  bind_cols(
    
    test %>%
      
      select(
        season,
        round,
        race_name,
        driver_name,
        scored_points
      )
    
  )



calculate_metrics <- function(
    predictions,
    model_name
) {
  
  tibble(
    
    model =
      model_name,
    
    roc_auc =
      roc_auc(
        predictions,
        truth = scored_points,
        .pred_Yes
      ) %>%
      pull(
        .estimate
      ),
    
    accuracy =
      accuracy(
        predictions,
        truth = scored_points,
        estimate = .pred_class
      ) %>%
      pull(
        .estimate
      ),
    
    precision =
      precision(
        predictions,
        truth = scored_points,
        estimate = .pred_class
      ) %>%
      pull(
        .estimate
      ),
    
    recall =
      recall(
        predictions,
        truth = scored_points,
        estimate = .pred_class
      ) %>%
      pull(
        .estimate
      ),
    
    f1 =
      f_meas(
        predictions,
        truth = scored_points,
        estimate = .pred_class
      ) %>%
      pull(
        .estimate
      )
    
  )
  
}



benchmark_preds <- benchmark_test %>%
  
  transmute(
    
    scored_points =
      scored_points,
    
    .pred_Yes =
      .pred_Yes,
    
    .pred_No =
      1 -
      .pred_Yes,
    
    .pred_class =
      .pred_class
    
  )




benchmark_metrics <- calculate_metrics(
  
  benchmark_preds,
  
  "Grid-Position Benchmark"
  
)


logistic_metrics <- calculate_metrics(
  
  logistic_test_preds,
  
  "Logistic Regression"
  
)


xgb_metrics <- calculate_metrics(
  
  xgb_test_preds,
  
  "XGBoost"
  
)


model_metrics <- bind_rows(
  
  benchmark_metrics,
  logistic_metrics,
  xgb_metrics
  
)


cat(
  "\n========================================\n"
)

cat(
  "2026 OUT-OF-SAMPLE PERFORMANCE\n"
)

cat(
  "========================================\n"
)


print(
  model_metrics
)



write_csv(
  
  model_metrics,
  
  "data/processed/model_metrics.csv"
  
)


write_csv(
  
  logistic_test_preds,
  
  "data/processed/logistic_test_predictions.csv"
  
)


write_csv(
  
  xgb_test_preds,
  
  "data/processed/xgb_test_predictions.csv"
  
)


saveRDS(
  
  final_logistic_fit,
  
  "models/logistic_model.rds"
  
)


saveRDS(
  
  final_xgb_fit,
  
  "models/xgboost_model.rds"
  
)


cat(
  "\nModels and results saved successfully.\n"
)