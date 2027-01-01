# pbp ---------------------------------------------------------------------

#' Get NFL Play by Play Data
#'
#' @description Load and parse NFL play-by-play data and add all of the original
#'   nflfastR variables. As nflfastR now provides multiple functions which add
#'   information to the output of this function, it is recommended to use
#'   \code{\link{build_nflfastR_pbp}} instead.
#'
#' @param game_ids Vector of character ids or a data frame including the variable
#' `game_id` (see details for further information).
#' @param dir Path to local directory (defaults to option "nflfastR.raw_directory")
#'   where nflfastR searches for raw game play-by-play data.
#'   See [save_raw_pbp()] for additional information.
#' @param ... Additional arguments passed to the scraping functions (for internal use)
#' @param in_builder If \code{TRUE}, the final message will be suppressed (for usage inside of \code{\link{build_nflfastR_pbp}}).
#' @details To load valid game_ids please use [nflreadr::load_schedules()]
#' (the function can directly handle the output of that function).
#' @seealso For information on parallel processing and progress updates please
#' see [nflfastR].
#' @seealso [build_nflfastR_pbp()], [save_raw_pbp()]
#' @return Data frame where each individual row represents a single play for
#' all passed game_ids. The variables are described in the
#' [nflverse data dictionary](https://nflverse.com/dictionary/#pbp), which also
#' includes the variables added by the other functions that
#' [build_nflfastR_pbp()] runs.
#' @export
#' @examples
#' \dontshow{
#' # limit threads in R CMD check (CRAN notes CPU time > 2.5 x elapsed)
#' old_dt_threads <- data.table::setDTthreads(2)
#' xgboost::xgb.set.config(nthread = 2)
#' }
#' \donttest{
#' # Get pbp data for two games
#' try({# to avoid CRAN test problems
#' fast_scraper(c("2019_01_GB_CHI", "2013_21_SEA_DEN"))
#' })
#'
#'
#' # It is also possible to directly use the
#' # output of `nflreadr::load_schedules()` as input
#' try({# to avoid CRAN test problems
#' nflreadr::load_schedules(2020) |>
#'   subset(game_type %in% c("CON", "SB")) |>
#'   fast_scraper()
#' })
#'
#' \dontshow{
#' # Close open connections for R CMD Check
#' future::plan("sequential")
#' }
#' }
#' \dontshow{
#' data.table::setDTthreads(old_dt_threads)
#' }
fast_scraper <- function(
  game_ids,
  dir = getOption("nflfastR.raw_directory", default = NULL),
  ...,
  in_builder = FALSE
) {
  if (!is.vector(game_ids) && is.data.frame(game_ids)) {
    game_ids <- game_ids$game_id
  }

  if (!is.vector(game_ids)) {
    cli::cli_abort("Param {.code game_ids} is not a valid vector!")
  }

  if (length(game_ids) > 1 && is_sequential() && is_verbose()) {
    cli::cli_alert_info(
      c(
        "It is recommended to use parallel processing when trying to load multiple games.",
        "Please consider running {.code future::plan(\"multisession\")}! ",
        "Will go on sequentially..."
      )
    )
  }

  # nflfastR v6 stopped supporting the 1999 and 2000 seasons because of
  # inconsistent data sources. Data is still available through load_pbp
  # but we will not fix any issues.
  # It's possible to install nflfastR v5.2.0 to parse those seasons.
  # try pak::pak("nflverse/nflfastR@v5.2.0")
  game_ids <- check_for_dropped_seasons(game_ids)

  p <- progressr::progressor(along = game_ids)
  # furrr has a fixed overhead that isn't worth it for a single game
  map_games <- if (length(game_ids) == 1) lapply else furrr::future_map
  pbp <- map_games(game_ids, load_game, p, dir = dir, ...) |>
    data.table::rbindlist(use.names = TRUE, fill = TRUE)

  # The parser can filter out all plays (e.g. of a game that just started).
  # Drop the columns as well, so this returns the same as a failed game.
  if (nrow(pbp) == 0) {
    pbp <- data.table::data.table()
  }

  if (length(pbp) != 0) {
    cli_message(
      "Download finished. Adding variables...",
      .cli_fct = cli::cli_alert_success
    )
    # from here on, all steps change this one data.table by reference
    pbp <- pbp |>
      add_game_data(...) |>
      add_nflscrapr_mutations() |>
      add_ep() |>
      add_air_yac_ep() |>
      add_wp() |>
      add_air_yac_wp() |>
      add_cp() |>
      add_drive_results() |>
      add_series_data() |>
      restore_kickoff_attempt() |>
      select_variables()
  }

  # build_nflfastR_pbp() continues with the data.table
  if (in_builder && data.table::is.data.table(pbp)) {
    return(pbp)
  }
  if (!in_builder) {
    cli_message("Procedure completed.", .cli_fct = cli::cli_alert_success)
  }
  make_nflverse_data(pbp)
}


# roster ------------------------------------------------------------------

# Parses one game for fast_scraper(). Defined here and not inside
# fast_scraper(), so furrr only sends this function to the workers and not the
# environment of fast_scraper() with its arguments. Patches that don't fit the
# raw data anymore are for the maintainers (check_pbp_patches()), not the
# users, so their warnings are muffled.
load_game <- function(x, p, dir, ...) {
  plays <- tryCatch(
    withCallingHandlers(
      get_pbp_nfl(x, dir = dir, ...),
      nflfastR_patch_not_applied = \(w) invokeRestart("muffleWarning")
    ),
    # a game that fails doesn't stop the others
    error = function(e) {
      cli::cli_alert_warning(conditionMessage(e))
      data.frame()
    }
  )
  p(sprintf("ID=%s", as.character(x)))
  plays
}

#' Load Team Rosters for Multiple Seasons
#'
#' @description
#' `r lifecycle::badge("deprecated")`
#'
#' `fast_scraper_roster()` was deprecated in nflfastR 5.2.0 and will be removed
#' in a future release. Please use [nflreadr::load_rosters()] instead.
#'
#' @details See [`nflreadr::load_rosters`] for details.
#' @inheritDotParams nflreadr::load_rosters
#' @inherit nflreadr::load_rosters
#' @seealso For information on parallel processing and progress updates please
#' see [nflfastR].
#' @keywords internal
#' @examples
#' \dontshow{
#' # limit threads in R CMD check (CRAN notes CPU time > 2.5 x elapsed)
#' old_dt_threads <- data.table::setDTthreads(2)
#' xgboost::xgb.set.config(nthread = 2)
#' }
#' \donttest{
#' try({# to avoid CRAN test problems
#' # fast_scraper_roster(2019:2020)
#' # ->
#' nflreadr::load_rosters(2019:2020)
#' })
#' }
#' \dontshow{
#' data.table::setDTthreads(old_dt_threads)
#' }
#' @export
fast_scraper_roster <- function(...) {
  lifecycle::deprecate_warn(
    "5.2.0",
    "fast_scraper_roster()",
    "nflreadr::load_rosters()"
  )
  nflreadr::load_rosters(...)
}

# schedules ---------------------------------------------------------------

#' Load NFL Season Schedules
#'
#' @description
#' `r lifecycle::badge("deprecated")`
#'
#' `fast_scraper_schedules()` was deprecated in nflfastR 5.2.0 and will be
#' removed in a future release. Please use [nflreadr::load_schedules()]
#' instead.
#'
#' @details See [`nflreadr::load_schedules`] for details.
#' @inheritDotParams nflreadr::load_schedules
#' @inherit nflreadr::load_schedules
#' @seealso For information on parallel processing and progress updates please
#' see [nflfastR].
#' @keywords internal
#' @examples
#'\donttest{
#' try({# to avoid CRAN test problems
#' # fast_scraper_schedules(2015:2018)
#' # ->
#' nflreadr::load_schedules(2015:2018)
#' })
#' }
#' @export
fast_scraper_schedules <- function(...) {
  lifecycle::deprecate_warn(
    "5.2.0",
    "fast_scraper_schedules()",
    "nflreadr::load_schedules()"
  )
  nflreadr::load_schedules(...)
}
