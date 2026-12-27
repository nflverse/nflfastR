# Print msg (cli markup, interpolated in .envir) with a time stamp, e.g.
# cli_message("added {n} rows", .cli_fct = cli::cli_alert_success).
# options(nflfastR.verbose = FALSE) turns the messages off, except warnings and
# dangers.
cli_message <- function(
  msg,
  .cli_fct = cli::cli_alert_info,
  .envir = parent.frame()
) {
  is_warning <- identical(.cli_fct, cli::cli_alert_warning) ||
    identical(.cli_fct, cli::cli_alert_danger)
  if (!is_verbose() && !is_warning) {
    return(invisible())
  }
  # One string, because cli_ul() makes one bullet per element
  time <- strftime(Sys.time(), format = "%H:%M:%S")
  .cli_fct(paste0(time, " | ", paste(msg, collapse = "")), .envir = .envir)
}

# custom mode function from https://stackoverflow.com/questions/2547402/is-there-a-built-in-function-for-finding-the-mode/8189441
custom_mode <- function(x, na.rm = TRUE) {
  if (na.rm) {
    x <- x[!is.na(x)]
  }
  ux <- unique(x)
  return(ux[which.max(tabulate(match(x, ux)))])
}

# A rule with the title x, e.g. at the start and end of build_nflfastR_pbp()
print_rule <- function(x, version = FALSE) {
  right <- if (version) {
    paste("nflfastR version", utils::packageVersion("nflfastR"))
  } else {
    ""
  }
  print(cli::rule(left = cli::style_bold(x), right = right))
}

# TRUE for each game ID with a plausible season, week and team abbreviations,
# e.g. "2021_02_LAC_KC"
is_valid_game_id <- function(game_ids) {
  seasons <- seq.int(1999, as.integer(format(Sys.Date(), "%Y")) + 1)
  teams <- c(nflfastR::teams_colors_logos$team_abbr, "OAK", "SD", "STL")
  team_check <- vapply(
    stringi::stri_extract_all_regex(
      game_ids,
      "(?<=_)[:upper:]{2,3}",
      omit_no_match = TRUE
    ),
    \(t) all(t %chin% teams),
    logical(1L)
  )
  substr(game_ids, 1, 4) %in%
    seasons &
    substr(game_ids, 6, 7) %chin% sprintf("%02d", 1:22) &
    team_check
}

# Identify sessions with sequential future resolving
is_sequential <- function() inherits(future::plan(), "sequential")

# take a time string of the format "MM:SS" and convert it to seconds
# strptime() is slow, so it only parses the distinct times (about 900 a season)
time_to_seconds <- function(time) {
  distinct <- unique(time)
  seconds <- as.numeric(strptime(distinct, format = "%M:%S")) -
    as.numeric(strptime("0", format = "%S"))
  seconds[match(time, distinct)]
}

# write season pbp to a connected db
write_pbp <- function(seasons, dbConnection, tablename) {
  p <- progressr::progressor(along = seasons)
  for (x in seasons) {
    pbp <- load_pbp(x)
    if (!DBI::dbExistsTable(dbConnection, tablename)) {
      # the default play defines the column types of the new table
      pbp <- data.table::rbindlist(list(default_play, pbp), fill = TRUE)
    }
    DBI::dbWriteTable(dbConnection, tablename, pbp, append = TRUE)
    p("loading...")
  }
}

# A data frame with the class of a tibble (not a data.table, so that users get
# the subsetting rules of data frames even without tibble loaded)
make_nflverse_data <- function(data, type = c("play by play")) {
  data.table::setDF(data)
  attr(data, "nflverse_timestamp") <- Sys.time()
  attr(data, "nflverse_type") <- type
  attr(data, "nflfastR_version") <- utils::packageVersion("nflfastR")
  class(data) <- c("nflverse_data", "tbl_df", "tbl", "data.frame")
  data
}

str_split_and_extract <- function(string, pattern, i) {
  split_list <- stringi::stri_split_regex(
    string,
    pattern,
    simplify = TRUE,
    n = i + 1
  )
  split_list[, i]
}

# The raw data of one game, from the local file in dir (see save_raw_pbp()) or
# downloaded if dir is NULL. A missing local file is an error, or is downloaded
# with download_missing = TRUE.
# THIS IS CALLED FROM INSIDE get_pbp_nfl
# MODIFY WITH CAUTION
fetch_raw <- function(
  game_id,
  dir = getOption("nflfastR.raw_directory", default = NULL),
  download_missing = FALSE
) {
  if (!is.null(dir)) {
    local_file <- file.path(dir, substr(game_id, 1, 4), paste0(game_id, ".rds"))
    if (file.exists(local_file)) {
      return(readRDS(local_file))
    }
    if (!download_missing) {
      cli::cli_abort("File {.path {local_file}} doesn't exist!")
    }
  }

  fetched <- curl::curl_fetch_memory(raw_pbp_urls(game_id))

  if (fetched$status_code == 404 && isTRUE(is_valid_game_id(game_id))) {
    cli::cli_abort(
      "The requested GameID {.val {game_id}} is not loaded yet, please try again later!"
    )
  } else if (fetched$status_code == 500) {
    cli::cli_abort(
      "The data hosting servers are down, please try again later!"
    )
  } else if (fetched$status_code == 404) {
    cli::cli_abort("The requested GameID {.val {game_id}} is invalid!")
  }

  con <- gzcon(rawConnection(fetched$content))
  on.exit(close(con))
  readRDS(con)
}

# Not called inside the package, but needed: devtools::release() calls it and
# adds these bullets to the release checklist. my_rhub_check(),
# my_cpu_time_check() and nflverse_thanks() are only used from there.
# jarl-ignore unused_function: called by devtools::release()
release_bullets <- function() {
  c(
    '`devtools::check_mac_release()`',
    '`nflfastR:::my_rhub_check()`',
    '`nflfastR:::my_cpu_time_check()`',
    '`pkgdown::check_pkgdown()`',
    '`nflfastR:::nflverse_thanks()`',
    NULL
  )
}

# Cache for objects that are expensive to create, e.g. loaded models
nflfastR_cache <- new.env(parent = emptyenv())

# A model of fastrmodels (stored as raw vectors since fastrmodels v2)
load_model <- function(name) {
  load_booster(
    paste0("fastrmodels_", name),
    switch(
      name,
      "cp" = fastrmodels::cp_model,
      "wp" = fastrmodels::wp_model,
      "xyac" = fastrmodels::xyac_model
    ),
    paste("fastrmodels", name, "model")
  )
}

# Loads an xgboost model that is stored as raw vector and caches it under
# `key`. raw is only evaluated if the model isn't cached yet. `what` is the
# name of the model in the error message and `version` the xgboost version
# that saved it (NULL if unknown).
load_booster <- function(key, raw, what, version = NULL) {
  if (is.null(nflfastR_cache[[key]])) {
    booster <- tryCatch(
      xgboost::xgb.load.raw(raw),
      error = function(e) {
        installed <- as.character(utils::packageVersion("xgboost"))
        cli::cli_abort(
          c(
            "Can't load the {what}.",
            "i" = if (!is.null(version)) {
              "It was saved with xgboost {.val {version}} and you have {.val {installed}}."
            },
            "x" = conditionMessage(e)
          ),
          call = NULL
        )
      }
    )
    assign(key, booster, envir = nflfastR_cache)
  }
  nflfastR_cache[[key]]
}

my_rhub_check <- function() {
  cli::cli_rule("Please run the following code")
  cli::cli_code(
    lines = c(
      "plts <- rhub::rhub_platforms()",
      "# rhub_platforms() still lists deprecated containers, which fail for",
      "# unrelated reasons. Keep only those still in r-hub/containers.",
      "containers <- jsonlite::fromJSON(",
      "  'https://api.github.com/repos/r-hub/containers/contents/containers'",
      ")$name",
      "plts <- plts$name[plts$type == 'os' | plts$name %in% containers]",
      "# nosuggests: tests need suggested packages; macos: the Intel runner",
      "# hangs in setup-r; rchk, valgrind: nflfastR has no compiled code",
      "plts <- setdiff(plts, c('nosuggests', 'macos', 'rchk', 'valgrind'))",
      "rhub::rhub_check(platforms = plts)"
    )
  )
  cli::cli_rule()
}

# CRAN notes tests and examples whose CPU time is more than 2.5 times their
# elapsed time. R-hub's runners have too few cores to show it, so this prints
# a local check that makes idle OpenMP threads spin like on CRAN's many-core
# machines. data.table and xgboost must be limited to 2 threads in
# tests/testthat/setup.R and in a \dontshow{} block of long examples.
my_cpu_time_check <- function() {
  cli::cli_rule("Please run the following code")
  cli::cli_code(
    lines = c(
      "# xgboost must use OpenMP: the CRAN binary for macOS doesn't. On a Mac:",
      "# brew install libomp, then install.packages('xgboost', type = 'source')",
      "pkg <- devtools::build(path = tempdir(), vignettes = FALSE, manual = FALSE)",
      "rcmdcheck::rcmdcheck(",
      "  pkg,",
      "  args = c('--as-cran', '--run-donttest', '--no-manual'),",
      "  env = c(",
      "    NOT_CRAN = 'false',",
      "    # run examples guarded by data.table having 2 threads",
      "    R_DATATABLE_NUM_THREADS = '2',",
      "    OMP_WAIT_POLICY = 'active',",
      "    KMP_BLOCKTIME = 'infinite',",
      "    `_R_CHECK_TEST_TIMING_CPU_TO_ELAPSED_THRESHOLD_` = '2.5',",
      "    `_R_CHECK_EXAMPLE_TIMING_CPU_TO_ELAPSED_THRESHOLD_` = '2.5'",
      "  )",
      ")",
      "# Must show no 'CPU time ... times elapsed time' for tests or examples"
    )
  )
  cli::cli_rule()
}

nflverse_thanks <- function() {
  cli::cli_text("Run the following code and copy/paste its output to NEWS.md")

  cli::cli_code(
    '
    contributors <- usethis::use_tidy_thanks()
    paste(
      "Thank you to",
      glue::glue_collapse(
        paste0("&#x0040;", contributors), sep = ", ", last = ", and "
      ),
      "for their questions, feedback, and contributions towards this release."
    )'
  )
}

check_for_dropped_seasons <- function(game_ids) {
  dropped <- substr(game_ids, 1, 4) %chin% c("1999", "2000")
  if (any(dropped)) {
    seasons <- substr(game_ids[dropped], 1, 4) |> unique() |> sort()
    cli::cli_alert_warning(
      "You have supplied game ID(s) of the {seasons} \\
      {cli::qty(length(seasons))}season{?s}. \\
      nflfastR v6 has discontinued support for the parser for {?this/these} \\
      season{?s} because of too many inconsistencies between the data sources. \\
      The data is still available for download, however. \\
      Please run {.run nflfastR::load_pbp(c({paste(seasons, collapse = ', ')}))}"
    )
    game_ids <- game_ids[!dropped]
  }
  game_ids
}

raw_pbp_urls <- function(game_ids) {
  # pattern
  # https://github.com/nflverse/nflverse-pbp/releases/download/raw_pbp_{season}/{game_id}.rds
  file.path(
    "https://github.com/nflverse/nflverse-pbp/releases/download",
    paste0("raw_pbp_", substr(game_ids, 1, 4)),
    paste0(game_ids, ".rds"),
    fsep = "/"
  )
}

# Same as dplyr::if_else(condition, fn(x), NA) but fn() only runs on the
# elements where condition is TRUE. Useful for expensive regular expressions.
apply_where <- function(condition, x, fn) {
  out <- rep(NA_character_, length(x))
  i <- which(condition)
  out[i] <- fn(x[i])
  out
}

# stringr::str_squish(): collapse white space to single blanks and trim.
# \p{WSpace} is the same set as \s in ICU regex, and the char class is faster.
squish <- function(x) {
  stringi::stri_trim_both(
    stringi::stri_replace_all_charclass(x, "\\p{WSpace}", " ", merge = TRUE)
  )
}

# A copy of a data frame as data.table with only the attributes of a plain data
# frame (like the output of dplyr verbs). It's a copy, so modifying it by
# reference never changes the input.
as_pbp_dt <- function(df) {
  dt <- data.table::as.data.table(df)
  extra <- setdiff(
    names(attributes(dt)),
    c("names", "row.names", "class", ".internal.selfref")
  )
  for (a in extra) {
    data.table::setattr(dt, a, NULL)
  }
  dt
}

# Columns used inside data.table calls of the parser
utils::globalVariables(
  c(
    "..by",
    "..chr",
    "..drive_cols",
    "..grp_vctr",
    "..stat_cols",
    ".BY",
    ".GRP",
    ".N",
    ".SD",
    "ExpPts",
    "GAME_ID",
    "SEASON",
    "SEASON_TYPE",
    "WEEK",
    "a_punt_downed",
    "a_punt_fair_catch",
    "a_punt_oob",
    "a_punt_return_td",
    "a_punt_returned",
    "aborted_play",
    "air_yards",
    "air_yards_share",
    "away_points_scored",
    "away_score",
    "away_team",
    "away_timeout_used",
    "away_wp_post",
    "conversion",
    "cpoe",
    "csum",
    "cum_prob",
    "def",
    "def_sack_yards_full",
    "def_sack_yards_half",
    "def_sacks_full",
    "def_sacks_half",
    "defensive_two_point_conv",
    "defteam",
    "defteam_score",
    "desc",
    "down",
    "driveSequenceNumber",
    "driveTimeOfPossession",
    "drive_how_ended_description",
    "drive_real_start_time",
    "end_game",
    "ep",
    "ep_conversion",
    "ep_end_saf_opp",
    "ep_end_saf_own",
    "ep_game_over",
    "ep_sv_fg_own",
    "ep_sv_td_opp",
    "ep_sv_td_own",
    "epa",
    "extra_point_aborted",
    "extra_point_attempt",
    "extra_point_blocked",
    "extra_point_failed",
    "extra_point_good",
    "extra_point_result",
    "fantasy_points",
    "fantasy_points_ppr",
    "fg_att",
    "fg_long",
    "fg_made",
    "fg_made_distance",
    "fg_pct",
    "fg_prob",
    "field_goal_attempt",
    "field_goal_made",
    "field_goal_result",
    "final_value",
    "first_down",
    "first_down_pass",
    "first_down_penalty",
    "first_down_rush",
    "fixed_drive",
    "fixed_drive_result",
    "fourth_down_converted",
    "fourth_down_failed",
    "fumble_lost",
    "fumble_recovery_1_team",
    "games",
    "grp",
    "fumbled_1_player_id",
    "fumbled_1_player_name",
    "game_id",
    "gameday",
    "goal_to_go",
    "home_ep",
    "home_epa",
    "home_opening_kickoff",
    "home_points_scored",
    "home_score",
    "home_team",
    "home_timeout_used",
    "home_wp",
    "home_wp_post",
    "home_wpa",
    "i.def",
    "i.distances",
    "i.games",
    "i.is_gwfg_attempt",
    "i.off",
    "i.passing_cpoe",
    "i.passing_epa",
    "i.player_name",
    "i.receiving_epa",
    "i.recent_team",
    "i.rushing_epa",
    "i.season_type",
    "i.special",
    "i.team",
    "i.team_air_yards",
    "i.team_targets",
    "is_gwfg_attempt",
    "is_timeout",
    "kick_distance",
    "kickoff_attempt",
    "kicking_team_ball",
    "lag_below_half",
    "lag_cum_prob",
    "last_down",
    "last_drive",
    "lead_ko",
    "med",
    "n",
    "new_drive",
    "new_series",
    "off",
    "official_name",
    "opp_fg_prob",
    "opp_safety_prob",
    "opp_td_prob",
    "opponent_team",
    "own_kickoff_recovery",
    "p_fumble",
    "p_fumble_lost",
    "pacr",
    "pass",
    "pass_attempt",
    "pass_oe",
    "passer",
    "passer_player_id",
    "passing_2pt_conversions",
    "passing_air_yards",
    "passing_air_yards_complete",
    "passing_cpoe",
    "passing_interceptions",
    "passing_tds",
    "passing_yards",
    "pat_att",
    "pat_made",
    "pat_pct",
    "penalty",
    "penalty_team",
    "penalty_type",
    "playDescription",
    "playDescriptionWithJerseyNumbers",
    "playId",
    "playStats",
    "play_clock",
    "play_description",
    "play_id",
    "play_punt_return_yards",
    "play_type",
    "play_type_nfl",
    "player_id",
    "player_name",
    "position",
    "posteam",
    "posteam_id",
    "posteam_type",
    "pre_play_by_play",
    "pt_long",
    "pt_return_yards",
    "pt_touchback",
    "pt_yards",
    "punt_return_yards",
    "qb_epa",
    "qb_scramble",
    "qb_spike",
    "qtr",
    "quarter_end",
    "racr",
    "receive_2h_ko",
    "receiver",
    "receiver_player_id",
    "receiving_2pt_conversions",
    "receiving_air_yards",
    "receiving_epa",
    "receiving_fumbles_lost",
    "receiving_tds",
    "receiving_yards",
    "recent_team",
    "receptions",
    "replay_or_challenge",
    "result",
    "return_team",
    "rush",
    "rush_attempt",
    "rusher",
    "rusher_id",
    "rusher_player_id",
    "rusher_player_name",
    "rushing_2pt_conversions",
    "rushing_epa",
    "rushing_fumbles_lost",
    "rushing_tds",
    "rushing_yards",
    "sack",
    "sack_fumbles_lost",
    "safety",
    "safety_prob",
    "safety_team",
    "score_differential",
    "scoring_team_abbreviation",
    "season",
    "season_type",
    "series",
    "series_result",
    "series_success",
    "sp",
    "special",
    "special_teams_tds",
    "spread_line",
    "st_play_type",
    "stat_id",
    "success",
    "t_first_down_pass",
    "t_first_down_rush",
    "target_share",
    "targets",
    "td_prob",
    "td_team",
    "team",
    "teamAbbr",
    "team_abbr",
    "team_air_yards",
    "team_play_air_yards",
    "team_targets",
    "third_down_converted",
    "third_down_failed",
    "time",
    "timeout",
    "timeout_team",
    "tmp_desc_lower",
    "tmp_next_desc",
    "tmp_next_end_game",
    "tmp_next_qtr",
    "tmp_posteam",
    "tmp_result",
    "touchback",
    "touchdown",
    "two_point_attempt",
    "two_point_conv_result",
    "two_point_pass_failed",
    "two_point_pass_good",
    "two_point_pass_reception_failed",
    "two_point_pass_reception_good",
    "two_point_rush_failed",
    "two_point_rush_good",
    "vegas_home_wp",
    "vegas_home_wpa",
    "vegas_wp",
    "vegas_wpa",
    "week",
    "wopr",
    "wp",
    "wpa",
    "x",
    "yardline",
    "yardline_100",
    "yardline_number",
    "yardline_side",
    "yards",
    "yardsPenalized",
    "yards_gained",
    "ydsnet"
  ),
  add = TRUE
)

# Progress messages can be turned off with options(nflfastR.verbose = FALSE)
is_verbose <- function() {
  !isFALSE(getOption("nflfastR.verbose", default = TRUE))
}

# Inside build_nflfastR_pbp() the steps change one data.table by reference.
# The exported steps can also be called by users. Then they work on a copy and
# return the type of the input (user input of class nflverse_data inherits
# from data.table, so is.data.table() alone isn't enough).
in_pipeline <- function(pbp, ...) {
  isTRUE(list(...)[["in_builder"]]) && data.table::is.data.table(pbp)
}

# Turn the data.table dt into the type of input (class and attributes), like
# the output of dplyr verbs
as_input_type <- function(dt, input) {
  data.table::setDF(dt)
  if (
    data.table::is.data.table(input) &&
      identical(class(input), c("data.table", "data.frame"))
  ) {
    return(data.table::setDT(dt))
  }
  keep <- setdiff(
    names(attributes(input)),
    c("names", "row.names", ".internal.selfref")
  )
  for (a in keep) {
    data.table::setattr(dt, a, attr(input, a))
  }
  dt
}

# Model input: a matrix of the feature columns of data, in the given order
model_matrix <- function(data, features) {
  m <- do.call(cbind, lapply(features, function(f) data[[f]]))
  colnames(m) <- features
  m
}
