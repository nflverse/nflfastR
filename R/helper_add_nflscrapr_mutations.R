add_nflscrapr_mutations <- function(pbp) {
  # pbp is the data.table of build_nflfastR_pbp(), changed by reference.
  # get_pbp_nfl() already removed duplicate plays.
  d <- pbp

  # Modify the time column for the game start and the quarter end:
  d[play_description == "GAME", time := "15:00"]
  d[
    quarter_end == 1 | (play_description == "END GAME" & is.na(time)),
    time := "00:00"
  ]
  # Create a column with the time in seconds remaining for the quarter:
  data.table::set(
    d,
    j = "quarter_seconds_remaining",
    value = time_to_seconds(d$time)
  )

  # put plays in the right order
  # the !is.na(drive), drive part is to make the initial GAME line show up first
  # https://stackoverflow.com/questions/43343590/how-to-sort-putting-nas-first-in-dplyr
  play_order <- order(
    d$game_id,
    d$order_sequence,
    d$quarter,
    !is.na(d$quarter_seconds_remaining),
    -d$quarter_seconds_remaining,
    !is.na(d$drive),
    d$drive,
    seq_len(nrow(d)),
    method = "radix"
  )
  # sort by reference (one column at a time) instead of copying the table
  if (is.unsorted(play_order)) {
    data.table::set(d, j = "tmp_order", value = order(play_order))
    data.table::setorderv(d, "tmp_order")
    data.table::set(d, j = "tmp_order", value = NULL)
  }
  kick_yards <- "(?<=kicks )[:alpha:]{1,}.[:alpha:]{1,}(?= yards)"
  d[
    stringi::stri_detect_regex(play_description, kick_yards),
    play_description := stringi::stri_replace_first_regex(
      play_description,
      kick_yards,
      as.character(kick_distance)
    )
  ]

  # helper, dropped below
  data.table::set(d, j = "tmp_desc_lower", value = tolower(d$play_description))
  # Using the various two point indicators, create a column denoting the result
  # outcome for two point conversions:
  # (later conditions win)
  two_point <- d$two_point_attempt == 1
  two_point_return <- two_point & d$two_point_return == 1
  two_point_safety <- two_point &
    (d$two_point_rush_safety == 1 | d$two_point_pass_safety == 1)
  two_point_failure <- two_point &
    (d$two_point_rush_failed == 1 |
      d$two_point_pass_failed == 1 |
      d$two_point_pass_reception_failed == 1)
  two_point_success <- two_point &
    (d$two_point_rush_good == 1 |
      d$two_point_pass_good == 1 |
      d$two_point_pass_reception_good == 1)
  data.table::set(
    d,
    j = "two_point_conv_result",
    value = data.table::fcase(
      two_point_return,
      "return",
      two_point_safety,
      "safety",
      two_point_failure,
      "failure",
      two_point_success,
      "success"
    )
  )
  # If the result was a success, make the yards_gained to be 2:
  d[two_point_conv_result %chin% "success", yards_gained := 2]
  # Fix yards_gained for plays with laterals
  passing_differs <- !is.na(d$passing_yards) &
    d$yards_gained != d$passing_yards &
    d$penalty == 0
  rushing_differs <- !is.na(d$rushing_yards) &
    !is.na(d$lateral_rushing_yards) &
    d$yards_gained != d$rushing_yards &
    d$penalty == 0
  data.table::set(
    d,
    j = "yards_gained",
    value = data.table::fcase(
      passing_differs,
      d$passing_yards,
      rushing_differs,
      d$rushing_yards + d$lateral_rushing_yards,
      default = d$yards_gained
    )
  )
  # Extract the penalty type (NA for plays without penalty):
  d[
    penalty == 1,
    penalty_type := play_description |>
      stringi::stri_extract_first_regex(
        "(?<=PENALTY on .{1,50}, ).{1,50}(?=, [0-9]{1,2} yard)"
      ) |>
      # Face Mask penalties include the yardage as string (either 5 Yards or 15 Yards)
      # We remove the 15 Yards part and just keep the additional info if it's a
      # 5 yard Face Mask penalty
      stringi::stri_replace_first_regex("\\([0-9]{2}+ Yards\\)", "") |>
      squish()
  ]
  # The new "dynamic Kickoff" in the 2024 season introduces new penalty types
  # (out of bounds wins if a play has both)
  d[
    penalty == 1 &
      stringi::stri_detect_fixed(
        tmp_desc_lower,
        "kickoff short of landing zone"
      ),
    penalty_type := "Kickoff Short of Landing Zone"
  ]
  d[
    penalty == 1 &
      stringi::stri_detect_fixed(tmp_desc_lower, "kickoff out of bounds"),
    penalty_type := "Kickoff Out of Bounds"
  ]
  # Make plays marked with down == 0 as NA:
  d[down == 0, down := NA_real_]
  # Using the field goal indicators make a column with the field goal result
  # (later conditions win):
  fg <- d$field_goal_attempt == 1
  data.table::set(
    d,
    j = "field_goal_result",
    value = data.table::fcase(
      fg & d$field_goal_blocked == 1,
      "blocked",
      fg & d$field_goal_missed == 1,
      "missed",
      fg & d$field_goal_made == 1,
      "made"
    )
  )
  # Using the indicators make a column with the extra point result (later
  # conditions win):
  xp <- d$extra_point_attempt == 1
  data.table::set(
    d,
    j = "extra_point_result",
    value = data.table::fcase(
      xp & d$extra_point_aborted == 1,
      "aborted",
      xp & d$extra_point_safety == 1,
      "safety",
      xp & d$extra_point_blocked == 1,
      "blocked",
      xp & d$extra_point_failed == 1,
      "failed",
      xp & d$extra_point_good == 1,
      "good"
    )
  )
  # find kickoffs with penalty: a play where the next play is a kickoff
  # and the prior play wasn't a safety or PAT
  # (the regexes only run on the few plays before a kickoff)
  d[,
    lead_ko := as.numeric(
      data.table::shift(kickoff_attempt, type = "lead") %in% 1
    ),
    by = "game_id"
  ]
  d[
    lead_ko == 1,
    lead_ko := as.numeric(
      (!stringi::stri_detect_regex(
        tmp_desc_lower,
        "(injured sf )|(tonight's attendance )|(injury update )|(end quarter)|(timeout)|( captains:)|( captains )|( captians:)|( humidity:)|(note - )|( deferred)|(game start )|( game has been suspended)"
      ) &
        !stringi::stri_detect_regex(play_description, "GAME ") &
        !play_description %chin%
          c("GAME", "Two-Minute Warning", "The game has resumed.") &
        is.na(two_point_conv_result) &
        is.na(extra_point_result) &
        is.na(field_goal_result) &
        (safety == 0 | is.na(safety)) &
        # because things too messed up before
        season > 2000) %in%
        TRUE
    )
  ]
  # we overwrite kickoff_attempt for kickoffs with penalties because
  # those mess with ep/epa/wp/wpa. Since this is inconsistent compared to
  # all other *_attempt variables, we will restore kickoff_attempt after
  # models are applied. That's done with a temporary copy of kickoff_attempt.
  # See #556, #202, #199 for example
  data.table::set(d, j = "copy_of_kickoff_attempt", value = d$kickoff_attempt)
  d[lead_ko == 1, kickoff_attempt := 1]
  # https://github.com/nflverse/nflfastR/issues/199#issuecomment-792321171
  d[game_id == "2014_02_ATL_CIN" & play_id == 3498, kickoff_attempt := 1]
  # Make the possession team for kickoffs be the return team, since that is
  # more intuitive from the EPA / WPA point of view:
  is_kickoff <- d$lead_ko == 1 |
    d$kickoff_attempt == 1 |
    # kickoff_finder is defined below
    stringi::stri_detect_regex(d$play_description, kickoff_finder)
  data.table::set(
    d,
    j = "posteam",
    value = data.table::fcase(
      is_kickoff & d$posteam == d$home_team,
      d$away_team,
      is_kickoff & d$posteam == d$away_team,
      d$home_team,
      default = d$posteam
    )
  )
  # Fill in the rows with missing posteam with the lead:
  d[,
    c("posteam", "posteam_id") := list(
      data.table::fifelse(
        quarter_end == 1 | posteam == "",
        data.table::shift(posteam, type = "lead"),
        posteam
      ),
      data.table::fifelse(
        quarter_end == 1 | posteam_id == "",
        data.table::shift(posteam_id, type = "lead"),
        posteam_id
      )
    ),
    by = "game_id"
  ]
  # remove posteam from END Q2 plays or END Q4 plays (when game goes in OT)
  # because it doesn't make sense and breaks fixed_drive and fixed_drive_result
  d[
    stringi::stri_detect_regex(
      play_description,
      "(END QUARTER 2)|(END QUARTER 4)"
    ),
    posteam := NA_character_
  ]
  # Denote whether the home or away team has possession:
  data.table::set(
    d,
    j = "posteam_type",
    value = data.table::fifelse(d$posteam == d$home_team, "home", "away")
  )
  # manual posteam adjustments for rare plays with issues related to game
  # delays.
  # 2025_01_CAR_JAX, 1317: Game resumed after weather delay
  # AND it was delayed right after a PAT.
  # Prior two plays were delay info that shouldn't have posteam in order
  # to get correct fixed drive results #529
  # https://github.com/nflverse/nflfastR/issues/529
  d[
    game_id == "2025_01_CAR_JAX" & play_id %in% c(1282, 1303),
    posteam := NA_character_
  ]
  # Column denoting which team is on defense:
  data.table::set(
    d,
    j = "defteam",
    value = data.table::fifelse(
      d$posteam == d$home_team,
      d$away_team,
      d$home_team
    )
  )
  d[stringi::stri_detect_fixed(yardline, "50"), yardline := "MID 50"]
  d[,
    yardline := data.table::fifelse(
      nchar(yardline) == 0 | yardline == "NULL" | is.na(yardline),
      data.table::shift(yardline, type = "lead"),
      yardline
    ),
    by = "game_id"
  ]
  # (yardline_number is NA where yardline is NA)
  d[yardline == "MID 50", yardline_number := 50]
  data.table::set(
    d,
    j = "yardline_100",
    value = data.table::fifelse(
      d$yardline_side == d$posteam | d$yardline == "MID 50",
      100 - d$yardline_number,
      d$yardline_number
    )
  )
  # Set the kick_distance for extra points by adding 18 to the yardline_100:
  d[extra_point_attempt == 1, kick_distance := yardline_100 + 18]
  # Create a column with the time in seconds remaining for each half:
  data.table::set(
    d,
    j = "half_seconds_remaining",
    value = data.table::fifelse(
      d$quarter %in% c(1, 3),
      d$quarter_seconds_remaining + 900,
      d$quarter_seconds_remaining
    )
  )
  # Create a column with the time in seconds remaining for the game:
  data.table::set(
    d,
    j = "game_seconds_remaining",
    value = data.table::fifelse(
      d$quarter %in% c(1, 2, 3, 4),
      d$quarter_seconds_remaining +
        (900 * (4 - as.numeric(d$quarter))),
      d$quarter_seconds_remaining
    )
  )
  # Add column for replay or challenge:
  data.table::set(
    d,
    j = "replay_or_challenge",
    value = stringi::stri_detect_regex(
      d$play_description,
      "(Replay Official reviewed)|( challenge(d)? )|(Challenged)"
    ) |>
      as.numeric()
  )
  # Result of replay or challenge:
  replay_result <- stringi::stri_extract_first_regex(
    d$tmp_desc_lower,
    " (upheld|reversed|confirmed)"
  )
  data.table::set(
    d,
    j = "replay_or_challenge_result",
    value = data.table::fifelse(
      d$replay_or_challenge == 1,
      data.table::fifelse(
        is.na(replay_result),
        "denied",
        stringi::stri_trim_both(replay_result)
      ),
      NA_character_
    )
  )
  # Create the columns denoting the categorical description of the pass length
  # and location (NA for other plays):
  d[
    two_point_attempt == 0 & sack == 0 & pass_attempt == 1,
    c("pass_length", "pass_location") := list(
      play_description |>
        stringi::stri_extract_first_regex("pass (incomplete )?(short|deep)") |>
        stringi::stri_extract_first_regex("short|deep"),
      play_description |>
        stringi::stri_extract_first_regex("(short|deep) (left|middle|right)") |>
        stringi::stri_extract_first_regex("left|middle|right")
    )
  ]
  # Indicator columns for both QB kneels, spikes, scrambles,
  # no huddle, shotgun plays:
  # A kneel down on a two point try after a touchdown that decides the game
  # ("rushes kneels. ATTEMPT FAILS.") stays a run, so the series still ends in
  # the touchdown
  data.table::set(
    d,
    j = "qb_kneel",
    value = as.numeric(
      is_qb_kneel(d$play_description) &
        d$kickoff_attempt != 1 &
        d$two_point_attempt != 1
    )
  )
  data.table::set(
    d,
    j = "qb_spike",
    value = as.numeric(is_qb_spike(d$play_description))
  )
  flags <- c(
    qb_scramble = " scrambles ",
    shotgun = "Shotgun",
    no_huddle = "No Huddle"
  )
  data.table::set(
    d,
    j = names(flags),
    value = lapply(flags, function(pattern) {
      as.numeric(stringi::stri_detect_fixed(d$play_description, pattern))
    })
  )
  # Create a play type column: either pass, run, field_goal, extra_point,
  # kickoff, punt, qb_kneel, qb_spike, or no_play (which includes timeouts and
  # penalties):
  data.table::set(
    d,
    j = "play_type",
    value = translate_play_type_nfl(
      d$play_type_nfl,
      qb_spike = d$qb_spike,
      qb_kneel = d$qb_kneel,
      pass_attempt = d$pass_attempt,
      rush_attempt = d$rush_attempt,
      punt_attempt = d$punt_attempt,
      field_goal_attempt = d$field_goal_attempt,
      extra_point_attempt = d$extra_point_attempt,
      penalty = d$penalty,
      is_penalty_enforced_between_downs = stringi::stri_detect_fixed(
        d$tmp_desc_lower,
        "enforced between downs"
      ),
      is_penalty_in_desc = stringi::stri_detect_fixed(
        d$tmp_desc_lower,
        "penalty on "
      ),
      is_no_play = is_no_play_ruling(d$tmp_desc_lower)
    )
  )
  # Scrambles from charting data, needed for qb_dropback
  d <- fix_scrambles(d)
  # Indicator for QB dropbacks (exclude spikes and kneels):
  data.table::set(
    d,
    j = "qb_dropback",
    value = as.numeric(
      d$play_type == "pass" | (d$play_type == "run" & d$qb_scramble == 1)
    )
  )
  # Columns denoting the run location and gap (NA for other plays):
  d[
    two_point_attempt == 0 & rush_attempt == 1,
    c("run_location", "run_gap") := list(
      play_description |>
        stringi::stri_extract_first_regex(" (left|middle|right) ") |>
        stringi::stri_trim_both(),
      play_description |>
        stringi::stri_extract_first_regex(" (guard|tackle|end) ") |>
        stringi::stri_trim_both()
    )
  ]
  data.table::set(
    d,
    j = "game_half",
    value = data.table::fcase(
      d$quarter %in% c(1, 2),
      "Half1",
      d$quarter %in% c(3, 4),
      "Half2",
      d$quarter >= 5,
      "Overtime"
    )
  )
  # Create columns to denote the timeouts remaining for each team, making
  # columns for both home/away and pos/def (this will involve creating
  # temporary columns that will not be included):
  # Initialize both home and away to have 3 timeouts for each
  # half except overtime where they have 2:
  # extract timeouts from failed challenges when it's not otherwise there
  d[
    replay_or_challenge == 1 & timeout == 1 & is.na(timeout_team),
    timeout_team := stringi::stri_extract_first_regex(
      play_description,
      "(?<=by\\s)[:upper:]{2,3}(?=\\s)"
    )
  ]
  timeouts_per_half <- data.table::fifelse(d$quarter %in% c(1, 2, 3, 4), 3, 2)
  data.table::set(
    d,
    j = c(
      "home_timeouts_remaining",
      "away_timeouts_remaining",
      "home_timeout_used",
      "away_timeout_used"
    ),
    value = list(
      timeouts_per_half,
      timeouts_per_half,
      data.table::fifelse(
        d$timeout == 1 & d$timeout_team == d$home_team,
        1,
        0,
        na = 0
      ),
      data.table::fifelse(
        d$timeout == 1 & d$timeout_team == d$away_team,
        1,
        0,
        na = 0
      )
    )
  )

  # replace empty strings in yard line variables
  # fix cases where a yardline variable misses the blank space between team name
  # and yard number. At the point of adding this, the only spot where this happened
  # was in the variable drive_start_yard_line in the games
  # "2000_01_CAR_WAS", "2000_02_NE_NYJ", and "2000_03_ATL_CAR"
  for (col in c("yardline", "drive_start_yard_line", "drive_end_yard_line")) {
    d[x == "", x := NA_character_, env = list(x = col)]
    d[
      stringi::stri_detect_regex(x, "[:upper:]{2,3}(?=[:digit:]{1,2})"),
      x := paste(
        stringi::stri_extract_first_regex(x, "[:upper:]{2,3}"),
        stringi::stri_extract_first_regex(x, "[:digit:]{1,2}")
      ),
      env = list(x = col)
    ]
  }

  # Create cumulative timeouts used for both the home and away teams per game
  # half:
  d[,
    c("total_home_timeouts_used", "total_away_timeouts_used") := list(
      pmin(cumsum(home_timeout_used), 3),
      pmin(cumsum(away_timeout_used), 3)
    ),
    by = c("game_id", "game_half")
  ]

  # Now just take the difference between the timeouts remaining
  # columns and the total timeouts used, and create the columns for both
  # the pos and def team timeouts remaining:
  data.table::set(
    d,
    j = "home_timeouts_remaining",
    value = d$home_timeouts_remaining -
      d$total_home_timeouts_used
  )
  data.table::set(
    d,
    j = "away_timeouts_remaining",
    value = d$away_timeouts_remaining -
      d$total_away_timeouts_used
  )
  data.table::set(
    d,
    j = "posteam_timeouts_remaining",
    value = data.table::fifelse(
      d$posteam == d$home_team,
      d$home_timeouts_remaining,
      d$away_timeouts_remaining
    )
  )
  data.table::set(
    d,
    j = "defteam_timeouts_remaining",
    value = data.table::fifelse(
      d$defteam == d$home_team,
      d$home_timeouts_remaining,
      d$away_timeouts_remaining
    )
  )
  # Same type of logic to calculate the score for each team and the score
  # differential in the game. First create columns to track how many points
  # were scored on a particular play based on various scoring indicators for
  # both the home and away teams:
  data.table::set(
    d,
    j = c("home_points_scored", "away_points_scored"),
    value = list(points_scored(d, d$home_team), points_scored(d, d$away_team))
  )
  # Now create cumulative totals and the score before the play:
  d[,
    c(
      "total_home_score",
      "total_away_score",
      "posteam_score",
      "defteam_score"
    ) := {
      home_score <- cumsum(home_points_scored)
      away_score <- cumsum(away_points_scored)
      list(
        home_score,
        away_score,
        data.table::fifelse(
          posteam == home_team,
          data.table::shift(home_score),
          data.table::shift(away_score)
        ),
        data.table::fifelse(
          defteam == home_team,
          data.table::shift(home_score),
          data.table::shift(away_score)
        )
      )
    },
    by = "game_id"
  ]
  data.table::set(
    d,
    j = "score_differential",
    value = d$posteam_score - d$defteam_score
  )
  data.table::set(
    d,
    j = "abs_score_differential",
    value = abs(d$score_differential)
  )
  # Make post score differential columns to be used for the final
  # game indicators in the win probability calculations:
  data.table::set(
    d,
    j = "posteam_score_post",
    value = data.table::fifelse(
      d$posteam == d$home_team,
      d$total_home_score,
      d$total_away_score
    )
  )
  data.table::set(
    d,
    j = "defteam_score_post",
    value = data.table::fifelse(
      d$defteam == d$home_team,
      d$total_home_score,
      d$total_away_score
    )
  )
  data.table::set(
    d,
    j = "score_differential_post",
    value = d$posteam_score_post -
      d$defteam_score_post
  )
  data.table::set(
    d,
    j = "abs_score_differential_post",
    value = abs(d$score_differential_post)
  )
  # Create a variable for whether or not a touchback occurred, this
  # will apply to any type of play:
  data.table::set(
    d,
    j = "touchback",
    value = as.numeric(stringi::stri_detect_regex(
      d$tmp_desc_lower,
      "touchback"
    ))
  )
  # There are a few plays with air_yards prior 2006 (most likely accidently)
  # To not crash the air_yac ep and wp calculation they are being set to NA
  d[season < 2006, air_yards := NA_real_]

  data.table::setnames(
    d,
    c(
      "yards_to_go",
      "play_description",
      "yardline",
      "yardline_side",
      "quarter"
    ),
    c("ydstogo", "desc", "yrdln", "side_of_field", "qtr")
  )
  # data.table can't remove rows by reference, so we only copy the table if
  # there are rows to remove
  empty <- is.na(d$desc) | d$desc == "" | is.na(d$qtr)
  if (any(empty)) {
    d <- d[!empty]
  }

  data.table::set(d, j = "game_id", value = as.character(d$game_id))
  # kick distance is NA on kickoffs and punts that result in touchbacks
  # (unless the kick/punt) was caught between endzones
  # we use yardline_100 to add it in those cases
  d[
    is.na(kick_distance) &
      touchback == 1 &
      play_type %chin% c("punt", "kickoff"),
    # gotta reverse yardline_100 on kickoffs
    kick_distance := data.table::fifelse(
      kickoff_attempt == 1,
      100 - yardline_100,
      yardline_100
    )
  ]
  # drop helper variables
  data.table::set(d, j = "tmp_desc_lower", value = NULL)

  d <- make_model_mutations(d)

  cli_message("added nflscrapR variables", .cli_fct = cli::cli_alert_success)
  d
}

# Points scored by team on each play (later conditions win)
points_scored <- function(d, team) {
  has_ball <- d$posteam == team
  safety <- d$safety_team == team & d$safety == 1
  defensive_two_point <- d$defteam == team &
    (d$two_point_return == 1 | d$defensive_two_point_conv == 1)
  two_point <- has_ball &
    (d$two_point_rush_good == 1 |
      d$two_point_pass_good == 1 |
      d$two_point_pass_reception_good == 1)
  one_point <- has_ball &
    (d$extra_point_good == 1 |
      d$extra_point_safety == 1 |
      d$two_point_rush_safety == 1 |
      d$two_point_pass_safety == 1)
  field_goal <- has_ball & d$field_goal_made == 1
  touchdown <- d$touchdown == 1 & d$td_team == team
  data.table::fcase(
    safety,
    2,
    defensive_two_point,
    2,
    two_point,
    2,
    one_point,
    1,
    field_goal,
    3,
    touchdown,
    6,
    default = 0
  )
}

# to help find kickoffs on plays with penalties
# otherwise win prob breaks down the road
kickoff_finder <- "(Offside on Free Kick)|(Delay of Kickoff)|(Onside Kick formation)|(kicks onside)|( kicks [:digit:]+ yards from)"


# 0/1 indicators of the eras of the EP, CP, WP and xYAC models. era5 is only
# used by the EP model, where the seasons since 2022 are an era of their own.
# era4 keeps these seasons, because the CP, WP and xYAC models use it.
model_eras <- function(season) {
  list(
    era0 = as.numeric(season <= 2001),
    era1 = as.numeric(season > 2001 & season <= 2005),
    era2 = as.numeric(season > 2005 & season <= 2013),
    era3 = as.numeric(season > 2013 & season <= 2017),
    era4 = as.numeric(season > 2017),
    era5 = as.numeric(season > 2021)
  )
}

# The roof of the models: open and closed retractable roofs and a missing roof
# are "retractable"
model_roof_type <- function(roof) {
  data.table::fifelse(
    is.na(roof) | roof == "open" | roof == "closed",
    "retractable",
    as.character(roof)
  )
}

##some steps to prepare the data for the EP/WP/CP models
make_model_mutations <- function(pbp) {
  #for EP, CP, and WP model, xgb needs 0/1 for eras
  model_roof <- model_roof_type(pbp$roof)
  cols <- c(
    model_eras(pbp$season),
    list(
      down1 = as.numeric(pbp$down == 1),
      down2 = as.numeric(pbp$down == 2),
      down3 = as.numeric(pbp$down == 3),
      down4 = as.numeric(pbp$down == 4),
      home = as.numeric(pbp$posteam == pbp$home_team),
      retractable = as.numeric(model_roof == "retractable"),
      dome = as.numeric(model_roof == "dome"),
      outdoors = as.numeric(model_roof == "outdoors")
    )
  )
  if (data.table::is.data.table(pbp)) {
    data.table::set(pbp, j = names(cols), value = cols)
  } else {
    pbp[names(cols)] <- cols
  }
  pbp
}


fix_scrambles <- function(pbp) {
  # skip below code if <= 2005 is not in the data
  if (min(pbp$season) > 2005) {
    return(pbp)
  }

  pbp[paste0(game_id, "_", play_id) %chin% scramble_fix, qb_scramble := 1]
  pbp

  # Some notes on the scramble_fix:
  # This marks scrambles in the 1999 - 2005 season using charting data
  # Because NFL did not put scramble in play description during this season
  # Data from Aaron Schatz!
}

# Kneel downs and spikes by their description. Most say "kneels" and "spiked
# the ball", but some feeds write "kneels," (e.g. San Diego home games until
# 2016), and in 2001 and 2002 they are free text notes after the play: "Took a
# knee.", "Kneel down", "dropped to one knee", "QB spikes ball", "Spiked ball"
# (#603). Those spike notes always follow "pass incomplete.", which keeps out
# the linebackers Takeo and Brandon Spikes ("T.Spikes"), penalties for
# "spiking the ball after the play" and injury notes. "Fake kneel by QB" is a
# run. Checked on every play since 2001.
is_qb_kneel <- function(play_description) {
  stringi::stri_detect_regex(
    play_description,
    paste0(
      "(?i)(?<!fake )\\bkneel(s|ed|ing)?\\b",
      "|\\b(take|takes|took|taking|drop|drops|dropped|dropping) ",
      "(a |one |to one |to a )?knee\\b"
    )
  )
}

# Two checks, because one regex with " spiked " as another alternative is twice
# as slow
is_qb_spike <- function(play_description) {
  stringi::stri_detect_fixed(play_description, " spiked ") |
    stringi::stri_detect_regex(
      play_description,
      "pass incomplete\\..*(?<![A-Z]\\. ?)\\b(?i:spik(e|es|ed))\\b"
    )
}

# A review can reverse an earlier "No Play" in the same description.
is_no_play_ruling <- function(desc_lower) {
  stringi::stri_detect_regex(desc_lower, "\\bno play\\b(?!.*\\breversed\\b)")
}

translate_play_type_nfl <- function(
  play_type_nfl,
  qb_spike,
  qb_kneel,
  pass_attempt,
  rush_attempt,
  punt_attempt,
  field_goal_attempt,
  extra_point_attempt,
  penalty,
  is_penalty_enforced_between_downs,
  is_penalty_in_desc,
  is_no_play = rep(FALSE, length(play_type_nfl))
) {
  # I want the arg name to be descriptive, but I want a short variable name
  # for the code below
  x <- play_type_nfl

  out <- data.table::fcase(
    x == "COMMENT",
    NA_character_,
    x == "END_GAME",
    NA_character_,
    x == "END_QUARTER",
    NA_character_,
    x == "FIELD_GOAL",
    "field_goal",
    x == "FREE_KICK",
    "kickoff",
    x == "GAME_START",
    NA_character_,
    x == "INTERCEPTION",
    "pass",
    x == "KICK_OFF",
    "kickoff",
    x == "PASS",
    "pass",
    x == "PAT2" & pass_attempt == 1,
    "pass",
    x == "PAT2" & rush_attempt == 1,
    "run",
    x == "PENALTY" & pass_attempt == 1 & is_penalty_enforced_between_downs,
    "pass",
    x == "PENALTY" & rush_attempt == 1 & is_penalty_enforced_between_downs,
    "run",
    # in 2003 and 2004, extra points aren't XP_KICK but UNSPECIFIED, or PENALTY
    # if there was a penalty on the try (#660)
    x == "PENALTY" &
      extra_point_attempt == 1 &
      is_penalty_enforced_between_downs,
    "extra_point",
    x == "PUNT",
    "punt",
    x == "RUSH",
    "run",
    x == "SACK",
    "pass",
    x == "TIMEOUT",
    "no_play",
    x == "XP_KICK",
    "extra_point",
    # For ambiguous raw types a nullification can arrive before the
    # attempt is removed from the play stats.
    is_no_play,
    "no_play",
    # In 2003 and 2004 the NFL also used PENALTY for punts and field goals.
    x == "PENALTY" & punt_attempt == 1,
    "punt",
    x == "PENALTY" & field_goal_attempt == 1,
    "field_goal",
    x == "PENALTY",
    "no_play",
    x == "UNSPECIFIED" & pass_attempt == 1,
    "pass",
    x == "UNSPECIFIED" & rush_attempt == 1,
    "run",
    x == "UNSPECIFIED" & penalty == 1,
    "no_play",
    x == "UNSPECIFIED" & punt_attempt == 1,
    "punt",
    x == "UNSPECIFIED" & field_goal_attempt == 1,
    "field_goal",
    x == "UNSPECIFIED" & extra_point_attempt == 1,
    "extra_point",
    # most of the remaining UNSPECIFIED plays will be declined penalties
    # from punt or fg formation. These don't really count as play so we define
    # them as no_play
    x == "UNSPECIFIED",
    "no_play",
    # default
    default = ""
  )

  # every play_type_nfl that we do not catch in the above cases
  # will be an empty string. We try to resolve these as good as we can
  # also need to replace passes and runs that were spikes and kneel downs
  data.table::fcase(
    out == "" & pass_attempt == 1,
    "pass",
    out == "" & rush_attempt == 1,
    "run",
    out == "" & penalty == 1,
    "no_play",
    out == "" & punt_attempt == 1,
    "punt",
    out == "" & field_goal_attempt == 1,
    "field_goal",
    # in 2001 and 2002, some plays without play stats miss the play type of
    # the raw data. Most are declined pre-snap penalties, which are
    # UNSPECIFIED and thus no_play in later seasons, the rest are notes (#674)
    out == "" & is_penalty_in_desc,
    "no_play",
    out == "",
    NA_character_,
    qb_spike == 1 & out %chin% c("pass", "run"),
    "qb_spike",
    qb_kneel == 1 & out %chin% c("pass", "run"),
    "qb_kneel",
    default = out
  )
}

# we overwrite kickoff_attempt for kickoffs with penalties because
# those mess with ep/epa/wp/wpa. Since this is inconsistent compared to
# all other *_attempt variables, we will restore kickoff_attempt after
# models are applied. That's done with a temporary copy of kickoff_attempt.
# See #556, #202, #199 for example
restore_kickoff_attempt <- function(pbp) {
  data.table::set(
    pbp,
    j = "kickoff_attempt",
    value = pbp$copy_of_kickoff_attempt
  )
  data.table::set(pbp, j = "copy_of_kickoff_attempt", value = NULL)
  pbp
}
