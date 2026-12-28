# The idea for this wrapper as well as some helper functions and the documentation
# style are heavily borrowed from the r-lib package pkgdown (https://github.com/r-lib/pkgdown/blob/master/R/build.r)

#' Build a Complete nflfastR Data Set
#'
#' @description
#' `build_nflfastR_pbp` is a convenient wrapper around 6 nflfastR functions:
#'
#' \itemize{
#'  \item{[fast_scraper()]}
#'  \item{[clean_pbp()]}
#'  \item{[add_qb_epa()]}
#'  \item{[add_xyac()]}
#'  \item{[add_xpass()]}
#'  \item{[decode_player_ids()]}
#' }
#'
#' Please see either the documentation of each function or
#' [the nflfastR Field Descriptions website](https://nflfastr.com/articles/field_descriptions.html)
#' to learn about the output.
#'
#' @inheritParams fast_scraper
#' @param add_xyac If `TRUE`, the function [add_xyac()] will be executed. Set
#'   to `FALSE` to skip the xyac columns and save computation time.
#' @param decode If `TRUE`, the function [decode_player_ids()] will be executed.
#' @param rules If `FALSE`, printing of the header and footer in the console output will be suppressed.
#' @return An nflfastR play-by-play data frame like it can be loaded from <https://github.com/nflverse/nflverse-data>.
#' @details To load valid game_ids please use the function [nflreadr::load_schedules()].
#' @seealso For information on parallel processing and progress updates please
#' see [nflfastR].
#' @export
#' @examples
#' \dontshow{
#' # limit threads in R CMD check (CRAN notes CPU time > 2.5 x elapsed)
#' old_dt_threads <- data.table::setDTthreads(2)
#' xgboost::xgb.set.config(nthread = 2)
#' }
#' \donttest{
#' # Build nflfastR pbp for the 2018 and 2019 Super Bowls
#' try({# to avoid CRAN test problems
#' build_nflfastR_pbp(c("2018_21_NE_LA", "2019_21_SF_KC"))
#' })
#'
#' # It is also possible to directly use the
#' # output of `load_schedules` as input
#' try({# to avoid CRAN test problems
#' nflreadr::load_schedules(2025) |>
#'   subset(game_type %in% c("CON", "SB")) |>
#'   build_nflfastR_pbp()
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
build_nflfastR_pbp <- function(
  game_ids,
  dir = getOption("nflfastR.raw_directory", default = NULL),
  ...,
  add_xyac = TRUE,
  decode = TRUE,
  rules = TRUE
) {
  if (!is.vector(game_ids) && is.data.frame(game_ids)) {
    game_ids <- game_ids$game_id
  }

  if (!is.vector(game_ids)) {
    cli::cli_abort("Param {.arg game_ids} is not a valid vector!")
  }

  if (isTRUE(decode) && !rlang::is_installed("gsisdecoder")) {
    cli::cli_abort(
      "Package {.pkg gsisdecoder} required for decoding. Please install it with {.code install.packages(\"gsisdecoder\")}."
    )
  }

  if (isTRUE(rules) && is_verbose()) {
    print_rule("Build nflfastR Play-by-Play Data", version = TRUE)
  }

  # nflfastR v6 stopped supporting the 1999 and 2000 seasons because of
  # inconsistent data sources. Data is still available through load_pbp
  # but we will not fix any issues.
  # It's possible to install nflfastR v5.2.0 to parse those seasons.
  # try pak::pak("nflverse/nflfastR@v5.2.0")
  game_ids <- check_for_dropped_seasons(game_ids)

  game_count <- if (is.vector(game_ids)) length(game_ids) else nrow(game_ids)
  builder <- TRUE

  cli_message(
    "Start download of {game_count} game{?s}...",
    .cli_fct = cli::cli_ul
  )

  ret <- fast_scraper(
    game_ids = game_ids,
    dir = dir,
    ...,
    in_builder = builder
  ) |>
    clean_pbp(in_builder = builder) |>
    add_qb_epa(in_builder = builder)

  if (isTRUE(add_xyac)) {
    ret <- add_xyac(ret, in_builder = builder)
  } else if (nrow(ret) == 0 && ncol(ret) > 0) {
    data.table::set(ret, j = drop.cols.xyac, value = NULL)
  }

  ret <- add_xpass(ret, in_builder = builder)

  if (isTRUE(decode)) {
    ret <- decode_player_ids(ret, in_builder = builder)
  }

  if (isTRUE(rules) && is_verbose()) {
    print_rule("DONE")
  }

  make_nflverse_data(ret)
}
