# Builds inst/play_stat_teams.csv, the correct teams of the play stats of the
# Jacksonville home games of 2001 and 2002 (nflverse/nflverse-pbp#92).
#
# The raw data of these games names the away team in every play stat, so the
# play stats (and the stat columns of the pbp, e.g. solo_tackle_1_team) of the
# Jaguars are wrong. The raw files can't be replaced: the NFL API doesn't have
# the play-by-play of these games anymore.
#
# The team of each stat is derived from the correct games of the same seasons:
#
# 1. Stat IDs that always belong to the team that snaps or kicks the ball (the
#    first team in prePlayByPlay), or always to the other team. A stat ID
#    counts as such if it has no exception in the correct games.
# 2. The team of the player from the stats of step 1 in the same game.
# 3. The team of the player in the correct games of the season, if it is one
#    of the two teams.
# 4. The team in the play description of penalties ("PENALTY on JAX-...") and
#    timeouts ("Timeout #1 by JAX").
# 5. The few stats left: tackles get the team of the player in the roster of
#    the season, timeouts after a challenge the challenging team, and safeties
#    the team that doesn't have the ball.
#
# The script checks the result against the rosters and the final scores, and
# writes the stats whose team differs from the raw data. Run it from the root
# of the package:
#
#   Rscript data-raw/play_stat_teams.R

library(dplyr, warn.conflicts = FALSE)

seasons <- 2001:2002

# Raw data ----------------------------------------------------------------

raw_dir <- file.path(tempdir(), "raw_pbp")
dir.create(raw_dir, showWarnings = FALSE)
games <- nflreadr::load_schedules(seasons) |>
  filter(!is.na(result))
invisible(nflfastR::save_raw_pbp(games$game_id, dir = raw_dir))

# One row per play stat, with the teams of the game and the play
game_stats <- function(id) {
  file <- file.path(raw_dir, substr(id, 1, 4), paste0(id, ".rds"))
  gd <- readRDS(file)$data$viewer$gameDetail
  plays <- gd$plays
  has <- which(vapply(plays$playStats, NROW, integer(1)) > 0)
  stats <- bind_rows(plays$playStats[has], .id = "i")
  tibble(
    game_id = id,
    play_id = plays$playId[has][as.integer(stats$i)],
    pre = plays$prePlayByPlay[has][as.integer(stats$i)],
    desc = plays$playDescription[has][as.integer(stats$i)],
    stat_id = as.integer(stats$statId),
    yards = stats$yards,
    raw_team = stats$team.abbreviation,
    player_name = stats$playerName,
    player_id = stats$gsisPlayer.id
  )
}

jax <- \(x) if_else(x == "JAC", "JAX", x)
stats <- lapply(games$game_id, game_stats) |>
  bind_rows() |>
  left_join(
    games |> select(game_id, season, home_team, away_team),
    by = "game_id"
  ) |>
  mutate(
    across(c(raw_team, home_team, away_team), jax),
    # the team that snaps or kicks the ball, e.g. "PIT  KO  PIT 30"
    pre_team = jax(stringr::str_extract(pre, "^[A-Z]+")),
    pre_team = if_else(pre_team %in% c(home_team, away_team), pre_team, NA),
    other_team = if_else(pre_team == home_team, away_team, home_team)
  )

# The games whose stats name one team only
bad_ids <- stats |>
  group_by(game_id) |>
  filter(n_distinct(raw_team, na.rm = TRUE) < 2) |>
  pull(game_id) |>
  unique()
good <- stats |> filter(!game_id %in% bad_ids)
bad <- stats |> filter(game_id %in% bad_ids)

# Rules -------------------------------------------------------------------

# 1. Stat IDs that belong to one side without exception
sides <- good |>
  filter(!is.na(pre_team)) |>
  group_by(stat_id) |>
  summarise(share = mean(raw_team == pre_team)) |>
  filter(share %in% c(0, 1)) |>
  transmute(stat_id, side = if_else(share == 1, "pre", "other"))

# 3. The team of each player in the correct games of the season
season_teams <- good |>
  filter(!is.na(player_id)) |>
  distinct(season, player_id, raw_team) |>
  group_by(season, player_id) |>
  filter(n() == 1) |>
  ungroup() |>
  select(season, player_id, season_team = raw_team)

# 5. The roster teams of each player
roster_teams <- nflreadr::load_rosters(seasons) |>
  filter(!is.na(gsis_id)) |>
  mutate(
    team = jax(nflreadr::clean_team_abbrs(team, current_location = FALSE))
  ) |>
  distinct(season, gsis_id, roster_team = team)

# The raw data has GSIS IDs in hex, e.g. "32013030-2d30-3031-3936-3334..."
# is "00-0019634"
decode_id <- function(id) {
  vapply(
    id,
    function(x) {
      if (is.na(x)) {
        return(NA_character_)
      }
      hex <- substr(gsub("-", "", x), 5, 24)
      bytes <- substring(hex, seq(1, 19, 2), seq(2, 20, 2))
      rawToChar(as.raw(strtoi(bytes, 16L)))
    },
    character(1),
    USE.NAMES = FALSE
  )
}

result <- bad |>
  left_join(sides, by = "stat_id") |>
  mutate(
    team_1 = case_when(
      side == "pre" ~ pre_team,
      side == "other" ~ other_team
    )
  )
# 2.
game_teams <- result |>
  filter(!is.na(team_1), !is.na(player_id)) |>
  distinct(game_id, player_id, team_1) |>
  group_by(game_id, player_id) |>
  filter(n() == 1) |>
  ungroup() |>
  select(game_id, player_id, team_2 = team_1)
# 5. The roster team of the players, if it is one of the two teams (a player
# traded during the season can have both)
game_roster_teams <- bad |>
  filter(!is.na(player_id)) |>
  distinct(game_id, season, home_team, away_team, player_id) |>
  mutate(gsis_id = decode_id(player_id)) |>
  inner_join(
    roster_teams,
    by = c("season", "gsis_id"),
    relationship = "many-to-many"
  ) |>
  filter(roster_team == home_team | roster_team == away_team) |>
  group_by(game_id, player_id) |>
  filter(n() == 1) |>
  ungroup() |>
  select(game_id, player_id, roster_team)

result <- result |>
  left_join(game_teams, by = c("game_id", "player_id")) |>
  left_join(season_teams, by = c("season", "player_id")) |>
  left_join(game_roster_teams, by = c("game_id", "player_id")) |>
  mutate(
    # 3.
    team_3 = if_else(season_team %in% c(home_team, away_team), season_team, NA),
    # 4.
    team_4 = jax(case_when(
      stat_id == 68 ~ stringr::str_match(desc, "Timeout #\\d by ([A-Z]+)")[, 2],
      stat_id == 93 ~ stringr::str_match(desc, "PENALTY on ([A-Z]+)")[, 2]
    )),
    team_4 = if_else(team_4 %in% c(home_team, away_team), team_4, NA),
    # 5.
    team_5 = case_when(
      stat_id %in% c(79, 80, 82) ~ roster_team,
      stat_id == 68 ~
        jax(stringr::str_match(desc, "Challenged by ([A-Z]+)")[, 2]),
      stat_id == 89 ~ other_team
    ),
    team = coalesce(team_1, team_2, team_3, team_4, team_5)
  )
stopifnot(nrow(result) == nrow(bad))

# Checks ------------------------------------------------------------------

cli::cli_inform(c(
  "{length(bad_ids)} game{?s} whose stats name one team: {.val {bad_ids}}",
  "Teams found by step: {.val {table(
    case_when(
      !is.na(result$team_1) ~ 1, !is.na(result$team_2) ~ 2,
      !is.na(result$team_3) ~ 3, !is.na(result$team_4) ~ 4,
      !is.na(result$team_5) ~ 5
    )
  )}}"
))

# every stat has one of the two teams
stopifnot(all(
  result$team == result$home_team | result$team == result$away_team
))

# every player has one team per game
stopifnot(
  result |>
    filter(!is.na(player_id)) |>
    distinct(game_id, player_id, team) |>
    count(game_id, player_id) |>
    pull(n) |>
    max() ==
    1
)

# every player is on the roster of their team, if the roster has them
roster_check <- result |>
  filter(!is.na(player_id)) |>
  distinct(game_id, season, player_id, player_name, team) |>
  mutate(gsis_id = decode_id(player_id)) |>
  inner_join(
    roster_teams,
    by = c("season", "gsis_id"),
    relationship = "many-to-many"
  ) |>
  group_by(game_id, player_name, team) |>
  summarise(on_roster = any(roster_team == team), .groups = "drop")
if (!all(roster_check$on_roster)) {
  print(filter(roster_check, !on_roster))
  stop("Players with a team that isn't in their roster")
}

# the points of the scoring stats are the final score
points <- c(
  `11` = 6,
  `16` = 6,
  `26` = 6,
  `28` = 6,
  `34` = 6,
  `36` = 6,
  `46` = 6,
  `56` = 6,
  `60` = 6,
  `62` = 6,
  `64` = 6,
  `70` = 3,
  `72` = 1,
  `75` = 2,
  `77` = 2,
  `89` = 2
)
score_check <- result |>
  filter(as.character(stat_id) %in% names(points)) |>
  mutate(points = points[as.character(stat_id)]) |>
  group_by(game_id) |>
  summarise(
    home = sum(points[team == home_team]),
    away = sum(points[team == away_team])
  ) |>
  left_join(games, by = "game_id")
if (!all(score_check$home == score_check$home_score)) {
  stop("Home scores don't match")
}
if (!all(score_check$away == score_check$away_score)) {
  stop("Away scores don't match")
}

# Save --------------------------------------------------------------------

out <- result |>
  filter(team != raw_team) |>
  distinct(game_id, play_id, stat_id, player_name, team) |>
  arrange(game_id, play_id, stat_id, player_name)
# player name, play and stat identify the stat in the game
stopifnot(anyDuplicated(select(out, -team)) == 0)

data.table::fwrite(out, "inst/play_stat_teams.csv")
cli::cli_alert_success(
  "Wrote {nrow(out)} stat{?s} of {length(bad_ids)} game{?s} to \
  {.path inst/play_stat_teams.csv}"
)
