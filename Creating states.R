library(stringr) # Loaded for str_detect (cleaner than grepl)

turnover <- c("Turnover", "+2 Points", "+3 Points")


duke_stjohn_clean <- duke_stjohn %>%
  mutate(
    is_free_throw = str_detect(short_description, "Free Throw"),
    is_final_ft   = str_detect(short_description, "1 of 1|2 of 2|3 of 3"),
    is_made       = str_detect(short_description, "made|\\+1 Point"),
    
    change_flag = case_when(
      str_detect(text, "End of 1st half") ~ 1,
      
      str_detect(text, "Violation|Shot Clock") ~ 1,
      
      short_description == "Turnover" ~ 1,
      
      short_description %in% c("+2 Points", "+3 Points") ~ 1,
      
      short_description == "Rebound" & type_text == "Defensive Rebound" & !str_detect(lag(text, 1), "misses free throw 1 of 1") ~ 1,
      
      short_description == "Rebound" & type_text == "Defensive Rebound" & str_detect(lag(text, 1), "misses free throw 1 of 1"),
      
      #      str_detect(lag(text, 1), "misses free throw 1 of 1") 
      
      is_free_throw & is_final_ft & is_made ~ 1,
      str_detect(text, "makes free throw (2 of 2|3 of 3)") &
        !str_detect(text, "Technical") ~ 1,
      
      str_detect(text, "makes|\\+2 Points|\\+3 Points") & 
        !str_detect(text, "free throw") ~ 1,
      
      TRUE ~ 0
    ),
    
    possession_id = cumsum(change_flag) + 1,
    current_possessor = possession_id %% 2,
    
    team_with_ball = if_else(current_possessor == 0, "Duke", "St. John's")
  )

total_changes <- sum(duke_stjohn_clean$change_flag)
print(paste("Total possession changes:", total_changes))

as.data.frame(select(duke_stjohn_clean, text, team_with_ball))







# 1. Broad lists to capture the players on the floor
# (Expand this if a player's name is missing!)
duke_players <- "Cayden Boozer|Cameron Boozer|Maliq Brown|Caleb Foster|Patrick Ngongba II|Khamenia|Sarr|Isaiah Evans"

st_johns_players <- "Dillon Mitchell|Zuby Ejiofor|Joson Sanon|Dylan Darling|Oziyah Sellers|Bryce Hopkins|Ian Jackson|Ruben Prey"

duke_stjohn_clean <- duke_stjohn %>%
  mutate(
    acting_team = case_when(
      str_detect(text, duke_players) ~ "Duke",
      str_detect(text, st_johns_players) ~ "St. John's",
      TRUE ~ NA_character_
    ),
    
    change_flag = case_when(
      str_detect(text, "End of 1st half") ~ 1,
      str_detect(text, "Violation|Shot Clock") ~ 1,
      str_detect(short_description, "Turnover") ~ 1,
      short_description %in% c("+2 Points", "+3 Points") ~ 1,
      
      # Step C: The Defensive Rebound Rule!
      # We ONLY flip if the acting team doesn't match the current possessor!
      short_description == "Rebound" & type_text == "Defensive Rebound" ~ 1,
      
      # Handle made final free throws
      str_detect(text, "makes free throw \\(2 of 2|3 of 3|1 of 1\\)") ~ 1,
      
      TRUE ~ 0
    ),
    
    # Step D: Create the ID and the raw possessor
    possession_id = cumsum(change_flag) + 1,
    current_possessor = possession_id %% 2,
    tentative_team = if_else(current_possessor == 0, "Duke", "St. John's"),
    
    # Step E: FORCE THE FIX FOR REBOUNDS
    # If the text explicitly says "Sellers Defensive Rebound" and Sellers is St. John's,
    # we force the team with the ball to be St. John's on that row.
    team_with_ball = case_when(
      str_detect(text, "Defensive Rebound") & acting_team == "St. John's" ~ "St. John's",
      str_detect(text, "Defensive Rebound") & acting_team == "Duke" ~ "Duke",
      TRUE ~ tentative_team
    )
  )
# Step F: Cascade that corrected team down through the next few dead-ball rows




R
library(dplyr)
library(stringr)
library(tidyr)

stjohn_clean <- duke_stjohn %>%
  mutate(
    # Step A: Identify who did the action on this SPECIFIC row
    acting_team = case_when(
      str_detect(text, duke_players) ~ "Duke",
      str_detect(text, st_johns_players) ~ "St. John's",
      TRUE ~ NA_character_
    ),
    
    # Step B: Establish the hard anchors of possession
    team_with_ball = case_when(
      # If a player turns it over, the OPPOSING team now has the ball!
      str_detect(short_description, "Turnover") & acting_team == "Duke" ~ "St. John's",
      str_detect(short_description, "Turnover") & acting_team == "St. John's" ~ "Duke",
      
      # If a player grabs a defensive rebound, THEIR team has the ball!
      str_detect(text, "Defensive Rebound") & acting_team == "Duke" ~ "Duke",
      str_detect(text, "Defensive Rebound") & acting_team == "St. John's" ~ "St. John's",
      
      # If a player scores, the OPPOSING team takes the ball out of bounds!
      short_description %in% c("+2 Points", "+3 Points") & acting_team == "Duke" ~ "St. John's",
      short_description %in% c("+2 Points", "+3 Points") & acting_team == "St. John's" ~ "Duke",
      
      # If a player makes a final free throw, the OPPOSING team takes the ball!
      str_detect(text, "makes free throw \\(2 of 2|3 of 3|1 of 1\\)") & acting_team == "Duke" ~ "St. John's",
      str_detect(text, "makes free throw \\(2 of 2|3 of 3|1 of 1\\)") & acting_team == "St. John's" ~ "Duke",
      
      # If a team calls a timeout, they are the ones holding the ball
      str_detect(text, "Duke Timeout") ~ "Duke",
      str_detect(text, "St. John's Timeout") ~ "St. John's",
      
      # For everything else (steals, subs, missed shots), leave it blank for now!
      TRUE ~ NA_character_
    )
  ) %>%
  # Step C: Fill in the gaps!
  # If a row is NA (like a steal or a sub), it inherits the team from the previous line.
  fill(team_with_ball, .direction = "down")

duke_stjohn_clean$short_description
