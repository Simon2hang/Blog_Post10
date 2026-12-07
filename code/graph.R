library(tidyverse)



dir.create(
  "figures",
  recursive = TRUE,
  showWarnings = FALSE
)



model_metrics <- read_csv(
  "data/processed/model_metrics.csv",
  show_col_types = FALSE
)



plot_data <- model_metrics %>%
  
  select(
    model,
    roc_auc,
    accuracy,
    f1
  ) %>%
  
  pivot_longer(
    
    cols = c(
      roc_auc,
      accuracy,
      f1
    ),
    
    names_to = "metric",
    
    values_to = "score"
    
  ) %>%
  
  mutate(
    
    metric = recode(
      
      metric,
      
      roc_auc =
        "ROC-AUC",
      
      accuracy =
        "Accuracy",
      
      f1 =
        "F1 Score"
      
    ),
    
    model = factor(
      
      model,
      
      levels = c(
        "Grid-Position Benchmark",
        "Logistic Regression",
        "XGBoost"
      )
      
    )
    
  )

fig <- ggplot(
  
  plot_data,
  
  aes(
    x = model,
    y = score,
    fill = model
  )
  
) +
  
  geom_col(
    width = 0.65
  ) +
  
  geom_text(
    
    aes(
      label = sprintf(
        "%.3f",
        score
      )
    ),
    
    vjust = -0.4,
    
    size = 4
    
  ) +
  
  facet_wrap(
    ~ metric
  ) +
  
  coord_cartesian(
    ylim = c(
      0.65,
      0.92
    )
  ) +
  
  labs(
    
    title =
      "Which Model Best Predicts an F1 Points Finish?",
    
    subtitle =
      "Performance on the untouched 2026 test season",
    
    x =
      NULL,
    
    y =
      "Out-of-Sample Score",
    
    fill =
      NULL
    
  ) +
  
  theme_minimal(
    base_size = 13
  ) +
  
  theme(
    
    legend.position =
      "none",
    
    axis.text.x =
      element_text(
        angle = 20,
        hjust = 1
      )
    
  )



ggsave(
  
  "figures/model_performance_comparison.png",
  
  fig,
  
  width = 11,
  
  height = 5.5,
  
  dpi = 300
  
)


print(
  fig
)