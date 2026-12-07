library(tidyverse)
library(httr2)
library(jsonlite)


dir.create(
  "data/raw",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)



seasons <- 2022:2026

base_url <- "https://api.jolpi.ca/ergast/f1"

page_limit <- 100



`%||%` <- function(x, y) {
  
  if (
    is.null(x) ||
    length(x) == 0
  ) {
    
    return(y)
    
  }
  
  x
}


fetch_page <- function(
    endpoint,
    offset = 0
) {
  
  response <- request(endpoint) %>%
    
    req_url_query(
      limit = page_limit,
      offset = offset
    ) %>%
    
    req_user_agent(
      "UPenn-AEDS6400-BlogPost10"
    ) %>%
    
    req_timeout(
      30
    ) %>%
    
    req_retry(
      max_tries = 3
    ) %>%
    
    req_perform()
  
  
  resp_body_json(
    response,
    simplifyVector = FALSE
  )
  
}


fetch_all_pages <- function(endpoint) {
  
  first_page <- fetch_page(
    endpoint,
    offset = 0
  )
  
  
  total <- as.integer(
    first_page$MRData$total
  )
  
  
  cat(
    "Total records:",
    total,
    "\n"
  )
  
  
  if (
    is.na(total) ||
    total == 0
  ) {
    
    return(
      list(
        first_page
      )
    )
    
  }
  
  
  offsets <- seq(
    from = 0,
    to = total - 1,
    by = page_limit
  )
  
  
  pages <- list(
    first_page
  )
  
  
  additional_offsets <- offsets[
    offsets != 0
  ]
  
  
  if (
    length(additional_offsets) > 0
  ) {
    
    for (
      offset in additional_offsets
    ) {
      
      Sys.sleep(
        0.30
      )
      
      
      cat(
        "Downloading offset",
        offset,
        "\n"
      )
      
      
      pages[[length(pages) + 1]] <-
        
        fetch_page(
          endpoint,
          offset
        )
      
    }
    
  }
  
  
  pages
}


parse_results_page <- function(page) {
  
  races <-
    page$MRData$RaceTable$Races
  
  
  if (
    is.null(races) ||
    length(races) == 0
  ) {
    
    return(
      tibble()
    )
    
  }
  
  
  map_dfr(
    
    races,
    
    function(race) {
      
      results <-
        race$Results %||%
        list()
      
      
      if (
        length(results) == 0
      ) {
        
        return(
          tibble()
        )
        
      }
      
      
      map_dfr(
        
        results,
        
        function(result) {
          
          tibble(
            
            season =
              as.integer(
                race$season
              ),
            
            
            round =
              as.integer(
                race$round
              ),
            
            
            race_name =
              race$raceName %||%
              NA_character_,
            
            
            race_date =
              as.Date(
                race$date
              ),
            
            
            circuit_id =
              race$Circuit$circuitId %||%
              NA_character_,
            
            
            circuit_name =
              race$Circuit$circuitName %||%
              NA_character_,
            
            
            driver_id =
              result$Driver$driverId %||%
              NA_character_,
            
            
            driver_code =
              result$Driver$code %||%
              NA_character_,
            
            
            driver_given_name =
              result$Driver$givenName %||%
              NA_character_,
            
            
            driver_family_name =
              result$Driver$familyName %||%
              NA_character_,
            
            
            constructor_id =
              result$Constructor$constructorId %||%
              NA_character_,
            
            
            constructor_name =
              result$Constructor$name %||%
              NA_character_,
            
            
            grid_position =
              suppressWarnings(
                as.integer(
                  result$grid
                )
              ),
            
            
            finish_position =
              suppressWarnings(
                as.integer(
                  result$position
                )
              ),
            
            
            points =
              suppressWarnings(
                as.numeric(
                  result$points
                )
              ),
            
            
            laps_completed =
              suppressWarnings(
                as.integer(
                  result$laps
                )
              ),
            
            
            status =
              result$status %||%
              NA_character_
            
          )
          
        }
        
      )
      
    }
    
  )
  
}



parse_qualifying_page <- function(page) {
  
  races <-
    page$MRData$RaceTable$Races
  
  
  if (
    is.null(races) ||
    length(races) == 0
  ) {
    
    return(
      tibble()
    )
    
  }
  
  
  map_dfr(
    
    races,
    
    function(race) {
      
      results <-
        race$QualifyingResults %||%
        list()
      
      
      if (
        length(results) == 0
      ) {
        
        return(
          tibble()
        )
        
      }
      
      
      map_dfr(
        
        results,
        
        function(result) {
          
          tibble(
            
            season =
              as.integer(
                race$season
              ),
            
            
            round =
              as.integer(
                race$round
              ),
            
            
            driver_id =
              result$Driver$driverId %||%
              NA_character_,
            
            
            qualifying_position =
              suppressWarnings(
                as.integer(
                  result$position
                )
              ),
            
            
            q1 =
              result$Q1 %||%
              NA_character_,
            
            
            q2 =
              result$Q2 %||%
              NA_character_,
            
            
            q3 =
              result$Q3 %||%
              NA_character_
            
          )
          
        }
        
      )
      
    }
    
  )
  
}



all_race_results <- map_dfr(
  
  seasons,
  
  function(season) {
    
    cat(
      "\n========================================\n"
    )
    
    cat(
      "Downloading race results:",
      season,
      "\n"
    )
    
    cat(
      "========================================\n"
    )
    
    
    endpoint <- paste0(
      base_url,
      "/",
      season,
      "/results.json"
    )
    
    
    pages <- fetch_all_pages(
      endpoint
    )
    
    
    map_dfr(
      pages,
      parse_results_page
    )
    
  }
  
)



all_qualifying <- map_dfr(
  
  seasons,
  
  function(season) {
    
    cat(
      "\n========================================\n"
    )
    
    cat(
      "Downloading qualifying:",
      season,
      "\n"
    )
    
    cat(
      "========================================\n"
    )
    
    
    endpoint <- paste0(
      base_url,
      "/",
      season,
      "/qualifying.json"
    )
    
    
    pages <- fetch_all_pages(
      endpoint
    )
    
    
    map_dfr(
      pages,
      parse_qualifying_page
    )
    
  }
  
)




write_csv(
  
  all_race_results,
  
  "data/raw/f1_race_results.csv"
  
)


write_csv(
  
  all_qualifying,
  
  "data/raw/f1_qualifying_results.csv"
  
)



f1_data <- all_race_results %>%
  
  left_join(
    
    all_qualifying %>%
      
      select(
        
        season,
        round,
        driver_id,
        
        qualifying_position,
        q1,
        q2,
        q3
        
      ),
    
    by = c(
      "season",
      "round",
      "driver_id"
    )
    
  )



f1_data <- f1_data %>%
  
  mutate(
    
    scored_points =
      if_else(
        points > 0,
        1L,
        0L
      ),
    
    driver_name =
      paste(
        driver_given_name,
        driver_family_name
      ),
    
    grid_position =
      if_else(
        grid_position == 0,
        20L,
        grid_position
      )
    
  ) %>%
  
  arrange(
    season,
    round,
    finish_position
  )



cat(
  "\n========================================\n"
)

cat(
  "FINAL DATASET\n"
)

cat(
  "========================================\n"
)


cat(
  "Observations:",
  nrow(f1_data),
  "\n"
)


cat(
  "Seasons:",
  min(f1_data$season),
  "-",
  max(f1_data$season),
  "\n"
)


cat(
  "Drivers:",
  n_distinct(
    f1_data$driver_id
  ),
  "\n"
)


cat(
  "Races:",
  n_distinct(
    paste(
      f1_data$season,
      f1_data$round
    )
  ),
  "\n"
)


cat(
  "Share scoring points:",
  round(
    mean(
      f1_data$scored_points,
      na.rm = TRUE
    ) *
      100,
    2
  ),
  "%\n"
)



cat(
  "Missing qualifying positions:",
  sum(
    is.na(
      f1_data$qualifying_position
    )
  ),
  "\n"
)



print(
  
  f1_data %>%
    
    select(
      
      season,
      round,
      race_name,
      driver_name,
      constructor_name,
      qualifying_position,
      grid_position,
      finish_position,
      points,
      scored_points
      
    ) %>%
    
    slice_head(
      n = 20
    )
  
)



write_csv(
  
  f1_data,
  
  "data/processed/f1_results_2022_2026.csv"
  
)


cat(
  "\nData saved successfully:\n"
)

cat(
  "data/raw/f1_race_results.csv\n"
)

cat(
  "data/raw/f1_qualifying_results.csv\n"
)

cat(
  "data/processed/f1_results_2022_2026.csv\n"
)