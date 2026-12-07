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
  "figures",
  recursive = TRUE,
  showWarnings = FALSE
)



df <- read_csv(
  "data/processed/f1_ml_data.csv",
  show_col_types = FALSE
) %>%
  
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


test <- df %>%
  filter(
    data_split == "test"
  )


logistic_fit <- readRDS(
  "models/logistic_model.rds"
)


xgb_fit <- readRDS(
  "models/xgboost_model.rds"
)


baseline_predictions <- predict(
  
  logistic_fit,
  
  test,
  
  type = "prob"
  
) %>%
  
  bind_cols(
    
    test %>%
      select(
        scored_points
      )
    
  )


baseline_auc <- roc_auc(
  
  baseline_predictions,
  
  truth = scored_points,
  
  .pred_Yes
  
) %>%
  
  pull(
    .estimate
  )


cat(
  "\nBaseline Logistic ROC-AUC:",
  round(
    baseline_auc,
    4
  ),
  "\n"
)


features <- c(
  
  "qualifying_position",
  "grid_position",
  "missing_qualifying",
  "grid_top10",
  "grid_top5",
  "quali_grid_change",
  
  "previous_finish",
  "previous_points",
  
  "recent_avg_finish",
  "recent_avg_points",
  "recent_points_rate",
  "recent_dnf_rate",
  
  "constructor_recent_points",
  "constructor_recent_finish",
  
  "constructor_id",
  "circuit_id"
  
)



permutation_importance <- function(
    feature_name,
    repeats = 20
) {
  
  auc_values <- map_dbl(
    
    1:repeats,
    
    function(i) {
      
      permuted_data <- test
      
      
      permuted_data[[feature_name]] <-
        
        sample(
          permuted_data[[feature_name]]
        )
      
      
      permuted_predictions <- predict(
        
        logistic_fit,
        
        permuted_data,
        
        type = "prob"
        
      ) %>%
        
        bind_cols(
          
          test %>%
            select(
              scored_points
            )
          
        )
      
      
      roc_auc(
        
        permuted_predictions,
        
        truth = scored_points,
        
        .pred_Yes
        
      ) %>%
        
        pull(
          .estimate
        )
      
    }
    
  )
  
  
  tibble(
    
    feature =
      feature_name,
    
    permuted_auc =
      mean(
        auc_values
      ),
    
    importance =
      baseline_auc -
      mean(
        auc_values
      )
    
  )
  
}


logistic_importance <- map_dfr(
  
  features,
  
  permutation_importance
  
) %>%
  
  arrange(
    desc(
      importance
    )
  )


logistic_importance <- logistic_importance %>%
  
  mutate(
    
    display_feature = recode(
      
      feature,
      
      qualifying_position =
        "Qualifying Position",
      
      grid_position =
        "Grid Position",
      
      missing_qualifying =
        "Missing Qualifying",
      
      grid_top10 =
        "Started in Top 10",
      
      grid_top5 =
        "Started in Top 5",
      
      quali_grid_change =
        "Grid Penalty / Position Change",
      
      previous_finish =
        "Previous Race Finish",
      
      previous_points =
        "Previous Race Points",
      
      recent_avg_finish =
        "Recent Average Finish",
      
      recent_avg_points =
        "Recent Average Points",
      
      recent_points_rate =
        "Recent Points Rate",
      
      recent_dnf_rate =
        "Recent DNF Rate",
      
      constructor_recent_points =
        "Constructor Recent Points",
      
      constructor_recent_finish =
        "Constructor Recent Finish",
      
      constructor_id =
        "Constructor",
      
      circuit_id =
        "Circuit"
      
    )
    
  )


write_csv(
  
  logistic_importance,
  
  "data/processed/logistic_permutation_importance.csv"
  
)



logistic_plot <- logistic_importance %>%
  
  slice_head(
    n = 12
  )


fig1 <- ggplot(
  
  logistic_plot,
  
  aes(
    
    x = reorder(
      display_feature,
      importance
    ),
    
    y = importance
    
  )
  
) +
  
  geom_col(
    width = 0.7
  ) +
  
  coord_flip() +
  
  labs(
    
    title =
      "What Matters Most to the Logistic Model?",
    
    subtitle =
      "Importance measured by the drop in ROC-AUC after permuting each feature",
    
    x =
      NULL,
    
    y =
      "Decrease in ROC-AUC"
    
  ) +
  
  theme_minimal(
    base_size = 13
  )


ggsave(
  
  "figures/logistic_feature_importance.png",
  
  fig1,
  
  width = 9,
  
  height = 6,
  
  dpi = 300
  
)


print(
  fig1
)



xgb_engine <- extract_fit_engine(
  xgb_fit
)


xgb_importance <- xgb.importance(
  
  model =
    xgb_engine
  
) %>%
  
  as_tibble() %>%
  
  rename(
    
    feature =
      Feature,
    
    gain =
      Gain,
    
    cover =
      Cover,
    
    frequency =
      Frequency
    
  ) %>%
  
  arrange(
    desc(
      gain
    )
  )


write_csv(
  
  xgb_importance,
  
  "data/processed/xgb_feature_importance.csv"
  
)


xgb_top <- xgb_importance %>%
  
  slice_head(
    n = 15
  ) %>%
  
  mutate(
    
    display_feature =
      feature %>%
      
      str_replace_all(
        "_",
        " "
      ) %>%
      
      str_replace(
        "^constructor id ",
        "Constructor: "
      ) %>%
      
      str_replace(
        "^circuit id ",
        "Circuit: "
      )
    
  )


fig2 <- ggplot(
  
  xgb_top,
  
  aes(
    
    x = reorder(
      display_feature,
      gain
    ),
    
    y = gain
    
  )
  
) +
  
  geom_col(
    width = 0.7
  ) +
  
  coord_flip() +
  
  labs(
    
    title =
      "Which Features Matter Most to XGBoost?",
    
    subtitle =
      "Top 15 features ranked by gain",
    
    x =
      NULL,
    
    y =
      "Feature Importance (Gain)"
    
  ) +
  
  theme_minimal(
    base_size = 13
  )


ggsave(
  
  "figures/xgb_feature_importance.png",
  
  fig2,
  
  width = 9,
  
  height = 6,
  
  dpi = 300
  
)


print(
  fig2
)



cat(
  "\n========================================\n"
)

cat(
  "LOGISTIC FEATURE IMPORTANCE\n"
)

cat(
  "========================================\n"
)


print(
  
  logistic_importance %>%
    
    select(
      display_feature,
      importance
    ) %>%
    
    slice_head(
      n = 10
    )
  
)


cat(
  "\n========================================\n"
)

cat(
  "XGBOOST FEATURE IMPORTANCE\n"
)

cat(
  "========================================\n"
)


print(
  
  xgb_importance %>%
    
    select(
      feature,
      gain
    ) %>%
    
    slice_head(
      n = 10
    )
  
)