library(tidyverse)
library(slider)



race_results <- read_csv(
  "data/raw/f1_race_results.csv",
  show_col_types = FALSE
)

qualifying <- read_csv(
  "data/raw/f1_qualifying_results.csv",
  show_col_types = FALSE
)



df <- race_results %>%
  
  left_join(
    
    qualifying %>%
      select(
        season,
        round,
        driver_id,
        qualifying_position
      ),
    
    by = c(
      "season",
      "round",
      "driver_id"
    )
    
  ) %>%
  
  arrange(
    race_date,
    round
  )



df <- df %>%
  
  mutate(
    
    scored_points =
      if_else(
        points > 0,
        1L,
        0L
      ),
    
    # Grid = 0  represents pit-lane / unusual starts.

    grid_position =
      if_else(
        grid_position == 0,
        21L,
        grid_position
      ),
    
    
    missing_qualifying =
      if_else(
        is.na(qualifying_position),
        1L,
        0L
      ),
    
    
    qualifying_position =
      replace_na(
        qualifying_position,
        21L
      ),
    
    
    dnf =
      if_else(
        status %in%
          c(
            "Finished",
            "+1 Lap",
            "+2 Laps",
            "+3 Laps",
            "+4 Laps",
            "+5 Laps"
          ),
        0L,
        1L
      )
    
  )



df <- df %>%
  
  group_by(
    driver_id
  ) %>%
  
  arrange(
    race_date,
    .by_group = TRUE
  ) %>%
  
  mutate(
    
    # Previous race finish
    
    previous_finish =
      lag(
        finish_position
      ),
    
    
    # Previous race points
    
    previous_points =
      lag(
        points
      ),
    
    
    recent_avg_finish =
      slide_dbl(
        
        lag(
          finish_position
        ),
        
        mean,
        
        .before = 4,
        
        .complete = FALSE,
        
        na.rm = TRUE
        
      ),
    
    
    recent_avg_points =
      slide_dbl(
        
        lag(
          points
        ),
        
        mean,
        
        .before = 4,
        
        .complete = FALSE,
        
        na.rm = TRUE
        
      ),
    
    
    recent_points_rate =
      slide_dbl(
        
        lag(
          scored_points
        ),
        
        mean,
        
        .before = 4,
        
        .complete = FALSE,
        
        na.rm = TRUE
        
      ),
    
    
    # DNF rate during previous 5 races
    
    recent_dnf_rate =
      slide_dbl(
        
        lag(
          dnf
        ),
        
        mean,
        
        .before = 4,
        
        .complete = FALSE,
        
        na.rm = TRUE
        
      )
    
  ) %>%
  
  ungroup()



constructor_race <- df %>%
  
  group_by(
    season,
    round,
    race_date,
    constructor_id
  ) %>%
  
  summarise(
    
    constructor_points =
      sum(
        points,
        na.rm = TRUE
      ),
    
    constructor_avg_finish =
      mean(
        finish_position,
        na.rm = TRUE
      ),
    
    .groups = "drop"
    
  ) %>%
  
  group_by(
    constructor_id
  ) %>%
  
  arrange(
    race_date,
    .by_group = TRUE
  ) %>%
  
  mutate(
    

    constructor_recent_points =
      slide_dbl(
        
        lag(
          constructor_points
        ),
        
        mean,
        
        .before = 4,
        
        .complete = FALSE,
        
        na.rm = TRUE
        
      ),
    
    
    # Average finishing position of constructor
    constructor_recent_finish =
      slide_dbl(
        
        lag(
          constructor_avg_finish
        ),
        
        mean,
        
        .before = 4,
        
        .complete = FALSE,
        
        na.rm = TRUE
        
      )
    
  ) %>%
  
  ungroup()



df <- df %>%
  
  left_join(
    
    constructor_race %>%
      
      select(
        
        season,
        round,
        constructor_id,
        
        constructor_recent_points,
        constructor_recent_finish
        
      ),
    
    by = c(
      "season",
      "round",
      "constructor_id"
    )
    
  )



df <- df %>%
  
  mutate(
    

    grid_top10 =
      if_else(
        grid_position <= 10,
        1L,
        0L
      ),
    
    
    # Started near the front
    
    grid_top5 =
      if_else(
        grid_position <= 5,
        1L,
        0L
      ),
    
    
    quali_grid_change =
      grid_position -
      qualifying_position
    
  )




numeric_history_features <- c(
  
  "previous_finish",
  "previous_points",
  "recent_avg_finish",
  "recent_avg_points",
  "recent_points_rate",
  "recent_dnf_rate",
  "constructor_recent_points",
  "constructor_recent_finish"
  
)


for (
  variable in numeric_history_features
) {
  
  median_value <- median(
    df[[variable]],
    na.rm = TRUE
  )
  
  
  df[[variable]][
    is.na(
      df[[variable]]
    )
  ] <- median_value
  
}



model_data <- df %>%
  
  transmute(
    
    season,
    round,
    race_date,
    
    race_name,
    circuit_id,
    
    driver_id,
    driver_name =
      paste(
        driver_given_name,
        driver_family_name
      ),
    
    constructor_id,
    

    qualifying_position,
    grid_position,
    missing_qualifying,
    grid_top10,
    grid_top5,
    quali_grid_change,
    
    # Driver historical performance
    
    previous_finish,
    previous_points,
    recent_avg_finish,
    recent_avg_points,
    recent_points_rate,
    recent_dnf_rate,
    
    # Team historical performance
    
    constructor_recent_points,
    constructor_recent_finish,
    
    # Target
    
    scored_points
    
  ) %>%
  
  arrange(
    race_date,
    driver_id
  )


model_data <- model_data %>%
  
  mutate(
    
    data_split =
      case_when(
        
        season <= 2024 ~
          "train",
        
        season == 2025 ~
          "validation",
        
        season == 2026 ~
          "test"
        
      )
    
  )



cat(
  "\n========================================\n"
)

cat(
  "MODEL DATASET\n"
)

cat(
  "========================================\n"
)


cat(
  "Observations:",
  nrow(model_data),
  "\n"
)


cat(
  "\nSplit counts:\n"
)


print(
  
  model_data %>%
    
    count(
      data_split
    )
  
)


cat(
  "\nTarget distribution:\n"
)


print(
  
  model_data %>%
    
    count(
      data_split,
      scored_points
    ) %>%
    
    group_by(
      data_split
    ) %>%
    
    mutate(
      share =
        n /
        sum(n)
    )
  
)




cat(
  "\nPoints rate by starting position:\n"
)


print(
  
  model_data %>%
    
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
      
    ) %>%
    
    group_by(
      grid_group
    ) %>%
    
    summarise(
      
      observations =
        n(),
      
      points_rate =
        mean(
          scored_points
        ),
      
      .groups =
        "drop"
      
    )
  
)



write_csv(
  
  model_data,
  
  "data/processed/f1_ml_data.csv"
  
)


cat(
  "\nSaved:\n"
)

cat(
  "data/processed/f1_ml_data.csv\n"
)