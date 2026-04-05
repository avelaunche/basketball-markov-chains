library(hoopR)
library(lubridate)
library(tidyverse)

#mbb_pbp <-  load_mbb_pbp()

head(mbb_pbp)

colnames(mbb_pbp)

mbb_pbp$game_date = ymd(mbb_pbp$game_date)

df_2026 = filter(mbb_pbp, year(game_date) == 2026)

duke_2026 = filter(mbb_pbp, home_team_name == "Duke" | away_team_name == "Duke" )

duke_2026
unique(duke_2026$game_date)

duke_stjohn = filter(duke_2026, game_date == "2026-03-27")

as.data.frame(duke_stjohn)

duke_stjohn = select(duke_stjohn, -c(
  sequence_number, period_display_value, wallclock, game_id, season, 
  season_type, home_team_id, home_team_mascot, home_team_abbrev, 
  home_team_name_alt,away_team_mascot, away_team_id, away_team_abbrev, 
  away_team_name_alt, start_period_seconds_remaining, start_game_seconds_remaining,
  end_period_seconds_remaining, end_game_seconds_remaining, game_spread_available))

as.data.frame(duke_stjohn)


select(duke_stjohn, type_text, athlete_id_2)
