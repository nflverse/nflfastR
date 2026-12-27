library(tidyverse)

pbp <- nflfastR::load_pbp(1999:2005) |>
  # plays that could plausibly be scramble
  filter(
    !is.na(rusher_player_id) | penalty == 1,
    is.na(passer_player_id),
    is.na(receiver_player_id)
  ) |>
  select(
    season,
    game_id,
    play_id,
    week,
    away_team,
    home_team,
    posteam,
    qtr,
    down,
    ydstogo,
    time,
    desc
  ) |>
  # not in scramble data this year
  mutate(
    time = case_when(
      nchar(time) == 3 ~ paste0("00", time),
      nchar(time) == 4 ~ paste0("0", time),
      TRUE ~ time
    )
  )

# Thank you to Aaron Schatz and Football Outsiders
# For the charting data to fix scrambles in 2005
s <- readxl::read_xlsx("data-raw/scrambles_2005.xlsx") |>
  as_tibble() |>
  janitor::clean_names() |>
  select(
    season = year,
    week,
    qtr,
    away_team = away,
    home_team = home,
    posteam = offense,
    down,
    ydstogo = togo,
    date_time = time
  )

# Thank you to Aaron Schatz
# For the charting data to fix scrambles in 1999 - 2004
s2 <- readxl::read_xlsx(
  "data-raw/Scrambles 1999-2004 UPDATE for NFLfastR.xlsx",
  sheet = 1
) |>
  as_tibble() |>
  janitor::clean_names() |>
  filter(type %in% c("scramble", "assume scramble")) |>
  select(
    season = year,
    week,
    qtr,
    away_team = away,
    home_team = home,
    posteam = offense,
    down,
    ydstogo = togo,
    date_time = time,
    yards_gained = yards
  )
# s3 is a correction. the plays are in s3 should be rushes and therefore excluded from scramble_fix
# see #475
s3 <- readxl::read_xlsx(
  "data-raw/Scrambles.1999-2003.FURTHER.UPDATE.for.NFLfastR.xlsx",
  sheet = 1
) |>
  as_tibble() |>
  janitor::clean_names() |>
  select(
    season = year,
    week,
    qtr,
    away_team = away,
    home_team = home,
    posteam = offense,
    down,
    ydstogo = togo,
    date_time = time,
    yards_gained = yards
  ) |>
  mutate(
    time = paste0(
      formatC(lubridate::hour(date_time), width = 2, flag = "0"),
      ":",
      formatC(lubridate::minute(date_time), width = 2, flag = "0")
    )
  ) |>
  select(-date_time) |>
  mutate_at(vars(home_team, away_team, posteam), nflfastR:::team_name_fn) |>
  dplyr::left_join(
    pbp,
    by = c(
      "week",
      "away_team",
      "home_team",
      "posteam",
      "qtr",
      "down",
      "ydstogo",
      "time",
      "season"
    )
  ) |>
  mutate(no_scramble_id = paste0(game_id, "_", play_id))

# The charting data has no play_id, so plays are matched by clock, down and
# distance. If the clock didn't change between two plays, a scramble also
# matches the other play. These are the plays that aren't the scramble (#683)
not_scrambles <- c(
  "2001_03_KC_WAS_1312",
  "2001_03_TB_MIN_1831",
  "2001_09_MIN_PHI_780",
  "2001_12_PHI_KC_103",
  "2002_20_TEN_OAK_615",
  "2003_05_DEN_KC_2774",
  "2004_10_MIN_GB_3597",
  "2005_09_CIN_BAL_1725"
)

dat <- bind_rows(
  s2,
  s
) |>
  mutate(
    time = paste0(
      formatC(lubridate::hour(date_time), width = 2, flag = "0"),
      ":",
      formatC(lubridate::minute(date_time), width = 2, flag = "0")
    )
  ) |>
  select(-date_time) |>
  mutate_at(vars(home_team, away_team, posteam), nflfastR:::team_name_fn)

d <- dat |>
  dplyr::left_join(
    pbp,
    by = c(
      "week",
      "away_team",
      "home_team",
      "posteam",
      "qtr",
      "down",
      "ydstogo",
      "time",
      "season"
    )
  ) |>
  mutate(scramble_id = paste0(game_id, "_", play_id)) |>
  filter(!scramble_id %in% not_scrambles) |>
  filter(!scramble_id %in% s3$no_scramble_id)

# number non-matched by season
nrow(d)
d |> filter(is.na(desc)) |> group_by(season) |> summarise(n = n())

# get rid of non-match
d <- d |>
  filter(!is.na(desc))
d |> group_by(season) |> summarise(n = n())

# every scramble must match one play only. Not checked before 2001, because the
# clock of these unsupported seasons is wrong on many plays
ambiguous <- d |>
  filter(season >= 2001) |>
  distinct(
    game_id,
    posteam,
    qtr,
    down,
    ydstogo,
    time,
    scramble_id
  ) |>
  filter(n() > 1, .by = c(game_id, posteam, qtr, down, ydstogo, time))
if (nrow(ambiguous) > 0) {
  stop(
    "Add the plays that aren't scrambles to `not_scrambles`: ",
    toString(ambiguous$scramble_id)
  )
}

scramble_fix <- d$scramble_id
scramble_fix <- scramble_fix |>
  unique()
length(scramble_fix)
saveRDS(scramble_fix, file = "data-raw/scramble_fix.rds")
