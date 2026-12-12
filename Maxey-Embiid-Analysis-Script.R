library(tidyverse)
library(hoopR)
library(janitor)

#Setting up the base tables
nba_list <- nba_commonallplayers()
nba_table <- nba_list$CommonAllPlayers|>
  clean_names()

#Pulling the ids for both players
maxey_id <- nba_table |>
  filter(display_first_last == "Tyrese Maxey") |>
  pull(person_id)
embiid_id <-
  nba_table |>
  filter(display_first_last == "Joel Embiid") |>
  pull(person_id)

#Creating function to pull season stats
game_logs <- function(player_id, season, measure_type = "Base") {
  result <- nba_playergamelogs(player_id = player_id, season = season, measure_type = measure_type)
  result$PlayerGameLogs
}

seasons <- c("2021-22", "2022-23", "2023-24", "2024-25", "2025-26", "2026-27")

maxey_base_stats <- map2(maxey_id, seasons, game_logs) |>
  bind_rows() |>
  clean_names()
maxey_adv_stats <- map2(maxey_id, seasons, game_logs, measure_type = "Advanced") |>
  bind_rows() |>
  clean_names() |>
  select(game_id, usg_pct)

embiid_base_stats <- map2(embiid_id, seasons, game_logs) |>
  bind_rows() |>
  clean_names() |>
  select(game_id, embiid_minutes = min)


maxey_stats <- maxey_base_stats |>
  select(season_year, game_id, player_name, game_date, matchup, wl, min, fga, fta, plus_minus, ast, tov, pts) |>
  left_join(maxey_adv_stats, by = join_by(game_id)) 

maxey_embiid_stats <-
  maxey_stats |>
  left_join(embiid_base_stats, by = join_by(game_id)) |>
  mutate( pts = as.numeric(pts),
          min = as.numeric(min), 
          fga = as.numeric(fga), 
          fta = as.numeric(fta), 
          plus_minus = as.numeric(plus_minus), 
          ast = as.numeric(ast), 
          tov = as.numeric(tov), 
          usg_pct = as.numeric(usg_pct), 
          embiid_minutes = as.numeric(embiid_minutes), 
          game_date = as_date(game_date),
          embiid_played = !is.na(embiid_minutes) & embiid_minutes >= 12, 
         )

maxey_embiid_stats <- maxey_embiid_stats |>
  mutate(era = case_when(
    game_date < "2022-02-25" ~ "Rising Star", 
    game_date >= "2022-02-25" & game_date < "2023-05-14" ~ "Harden Co-star", 
    game_date >= "2023-10-16" & game_date < "2025-10-22" ~ "All-star Jump", 
    game_date >= "2025-10-22" & game_date < "2026-10-20" ~ "All NBA Jump", 
    game_date >= "2026-10-20" ~ "2026-2027 season so far"
  ))

maxey_embiid_analysis <- maxey_embiid_stats |>
  group_by(era, embiid_played) |>
  summarise(
    games = n(), 
    ppg = mean(pts), 
    apg = mean(ast), 
    tpg = mean(tov), 
    mpg   = mean(min),
    usage = mean(usg_pct), 
    plus_minus = mean(plus_minus),
    fga_g = mean(fga),
    ts = sum(pts) / (2 * (sum(fga) + 0.44 * sum(fta))), 
    win_rate = mean(wl == "W")
  )

maxey_embiid_analysis <- maxey_embiid_analysis |>
  mutate(era = factor(era, levels = c("Rising Star", "Harden Co-star", "All-star Jump", "All NBA Jump", "2026-2027 season so far")))

usage_graph <- maxey_embiid_analysis |>
  ggplot(
    aes(
      x = era, 
      y = usage, 
      fill = embiid_played
    ) ) +
  geom_col(position = "dodge") +
  labs(
    x = "Different Maxey Eras", 
    y = "Usage (%)", 
    title = "Maxey's usage (%) in his different eras, with and without Embiid", 
    fill = "Did Embiid play?", 
  ) +
  scale_fill_discrete(
    labels = c("FALSE" = "No", "TRUE" = "Yes") 
    ) +
  scale_y_continuous(labels = scales::percent) +
  scale_x_discrete(labels = scales::label_wrap(10)
                   )+
  theme_minimal()
 usage_graph

 
 ts_graph <- maxey_embiid_analysis |>
   filter(era %in% c("All-star Jump", "All NBA Jump", "2026-2027 season so far") ) |>
   ggplot(
     aes(
       x = era, 
       y = ts, 
       fill = embiid_played
     ) ) +
   geom_col(position = "dodge") +
   labs(
     x = "Different Maxey Eras", 
     y = "True Shooting Percent (%)", 
     title = "Maxey's true shooting (%) in his different eras, with and without Embiid", 
     fill = "Did Embiid play?", 
   ) +
   scale_fill_discrete(
     labels = c("FALSE" = "No", "TRUE" = "Yes") 
   ) +
   scale_y_continuous(labels = scales::percent) +
   theme_minimal()
 ts_graph
 
 ppg_graph <- maxey_embiid_analysis |>
   filter(era %in% c("All-star Jump", "All NBA Jump", "2026-2027 season so far") ) |>
   ggplot(
     aes(
       x = era, 
       y = ppg, 
       fill = embiid_played
     ) ) +
   geom_col(position = "dodge") +
   labs(
     x = "Different Maxey Eras", 
     y = "Points Per Game", 
     title = "Maxey's points per game in his different eras, with and without Embiid", 
     fill = "Did Embiid play?", 
   ) +
   scale_fill_discrete(
     labels = c("FALSE" = "No", "TRUE" = "Yes") 
   ) +
   theme_minimal()
 ppg_graph
 
 #Saving
 dir.create("data", showWarnings = FALSE)
 
 write_csv(maxey_embiid_analysis, "data/summary_table.csv")
 write_csv(maxey_embiid_stats, "data/game_level_data.csv")
 
 dir.create("charts", showWarnings = FALSE)
 
 ggsave("charts/usage_by_era.png", usage_graph, width = 8, height = 5, dpi = 300)
 ggsave("charts/ts_by_era.png", ts_graph, width = 8, height = 5, dpi = 300)
 ggsave("charts/ppg_by_era.png", ppg_graph, width = 8, height = 5, dpi = 300)
 