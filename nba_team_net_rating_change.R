library(hoopR)
library(tidyverse)
library(ggplot2)
library(RColorBrewer)
library(gt)
library(stringr)

################################################################################
# NBA team offensive and defensive rating change between two date ranges
################################################################################

# specify which season for which to get stats
season1 <- "2025-26"

# beginning dates of date ranges in season to consider
start_date1 <- "2025-10-21"
start_date2 <- start_date1

# ending dates of date ranges in season to consider
end_date1 <- "2025-11-04"
end_date2 <- "2025-11-14"

# get team stats for period 1 as specified by date parameters
team_stats1 <- nba_leaguedashteamstats(measure_type = "Advanced", season = season1,
                                       date_from = start_date1, date_to = end_date1)[[1]]

colnames(team_stats1) <- tolower(colnames(team_stats1))

# fix data types for columns that should be numeric
team_stats1 <- team_stats1 |> mutate_at(vars(-c("team_id", "team_name")), as.numeric)

# get team stats for period 2 as specified by date parameters
team_stats2 <- nba_leaguedashteamstats(measure_type = "Advanced", season = season1,
                                       date_from = start_date2, date_to = end_date2)[[1]]

colnames(team_stats2) <- tolower(colnames(team_stats2))

# fix data types for columns that should be numeric
team_stats2 <- team_stats2 |> mutate_at(vars(-c("team_id", "team_name")), as.numeric)

# merge team stats tables together
team_stats_merged <- team_stats1 |> left_join(team_stats2, by = c("team_id", "team_name"))

colnames(team_stats_merged) <- str_replace(colnames(team_stats_merged), ".x", "_date_range1")
colnames(team_stats_merged) <- str_replace(colnames(team_stats_merged), ".y", "_date_range2")

# calculate change in offensive rating, defensive rating, and net rating
team_stats_merged <- team_stats_merged |>
  mutate(games_played_in_time_period = gp_date_range2 - gp_date_range1) |>
  mutate(off_rating_change = off_rating_date_range2 - off_rating_date_range1) |>
  mutate(def_rating_change = def_rating_date_range2 - def_rating_date_range1) |>
  mutate(net_rating_change = net_rating_date_range2 - net_rating_date_range1)

# table showing net rating ---------------------------------------------------------------------------------------------

# columns to include in team rating table
cols_to_include <- c("team_name",
                     "games_played_in_time_period",
                     #"off_rating_date_range1", "off_rating_date_range2",
                     #"off_rating_change", 
                     #"off_rating_rank_date_range2",
                     #"def_rating_date_range1", "def_rating_date_range2",
                     #"def_rating_change", 
                     #"def_rating_rank_date_range2",
                     "net_rating_date_range1", 
                     "net_rating_date_range2",
                     "net_rating_change", 
                     "net_rating_rank_date_range2"
                     )

# create gt table to display team offensive, defensive, and net rating changes
team_stats_merged |>
  select(cols_to_include) |>
  gt(rowname_col = "team_name") |>
  fmt_number(columns = c(!contains(c("rank", "games_played"))),
             decimals = 1) |>
  fmt_number(columns = c(contains(c("rank", "games_played"))),
             decimals = 0) |>
  cols_label(team_name = "Team",
             games_played_in_time_period = "Games Played",
             net_rating_date_range1 = paste0("Net Rating on ", end_date1),
             net_rating_date_range2 = paste0("Net Rating on ", end_date2),
             net_rating_change = "Net Rating Change",
             net_rating_rank_date_range2 = paste0("Rank on ", end_date2)
             ) |>
  data_color(
    columns = c(contains("rank")),
    colors = scales::col_numeric(
      #palette = c("#000081", "#1974D1", "#FFFFFF", "#AD1115", "#850102"),
      #palette = c("#0145ED", "#4CB2F9", "#FFFFFF", "#FA7988", "#EB001C"),
      palette = c("#FF0000", "#FFFFFF"),
      domain = c(1, 30)
    )
  ) |>
  tab_header(title = "NBA Team Change in Net Rating",
             subtitle = paste0("Season: ", season1, ". Date Range 1: ", start_date1, " to ", end_date1, ". Date Range 2: ", start_date2, " to ", end_date2, ".")
  ) |>
  # add outer border to table (gray)
  opt_table_outline(style = "solid", width = px(3)) |>
  # add left and right borders to body
  tab_style(
    style = list(cell_text(weight = "bold")),
    locations = cells_column_labels(columns = everything())) |>
  tab_source_note(source_note = "Data from NBA Stats via hoopr package.") |>
  tab_source_note(source_note = "Table by TripleRStats.")

# graph of offensive and defensive rating ------------------------------------------------------------------------------

eastern_conference_teams <- c("Atlanta Hawks", "Boston Celtics", "Brooklyn Nets", "Charlotte Hornets", "Chicago Bulls", 
                              "Cleveland Cavaliers", "Detroit Pistons", "Indiana Pacers", "Miami Heat", "Milwaukee Bucks",
                              "New York Knicks", "Orlando Magic", "Philadelphia 76ers", "Toronto Raptors", "Washington Wizards")

team_stats_merged |>
  filter(team_name %in% eastern_conference_teams) |>
  ggplot(aes(x = off_rating_date_range2, y = def_rating_date_range2, hjust = 0.5, vjust = 1.2)) +
  geom_point(size = 2) +
  geom_text(aes(label = team_name)) +
  scale_y_reverse() +
  labs(title = "Eastern Conference Net Rating",
     subtitle = paste0("As of ", end_date2),
     x = "Offensive Rating",
     y = "Defensive Rating",
     caption = "Data from hoopR. Viz by TripleRStats.") +
  theme(text = element_text(size = 18),
        plot.title = element_text(hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5))