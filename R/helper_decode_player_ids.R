#' Decode the player IDs in nflfastR play-by-play data
#'
#' @inheritParams clean_pbp
#' @param fast If `TRUE` the IDs will be decoded with the high efficient
#' function [decode_ids][gsisdecoder::decode_ids]. If `FALSE` an nflfastR internal
#' function will be used for decoding (it is generally not recommended to do this,
#' unless there is a problem with [decode_ids][gsisdecoder::decode_ids]
#' which can take several days to fix on CRAN.)
#'
#' @description Takes all columns ending with \code{'player_id'} as well as the
#' variables \code{'passer_id'}, \code{'rusher_id'}, \code{'fantasy_id'},
#' \code{'receiver_id'}, and \code{'id'} of an nflfastR play-by-play data set
#' and decodes the player IDs to the commonly known GSIS ID format 00-00xxxxx.
#'
#' The function uses by default the high efficient [decode_ids][gsisdecoder::decode_ids]
#' of the package [`gsisdecoder`](https://cran.r-project.org/package=gsisdecoder).
#' In the unlikely event that there is a problem with this function, an nflfastR
#' internal decoder can be used with the option `fast = FALSE`.
#'
#' The 2022 play by play data introduced new player IDs that can't be decoded
#' with gsisdecoder. In that case, IDs are joined through [nflreadr::load_players].
#'
#' @return The input data frame of the parameter `pbp` with decoded player IDs.
#' @export
#' @examples
#' \donttest{
#' # Decode data frame consisting of some names and ids
#' decode_player_ids(data.frame(
#'   name = c("P.Mahomes", "B.Baldwin", "P.Mahomes", "S.Carl", "J.Jones"),
#'   id = c(
#'     "32013030-2d30-3033-3338-3733fa30c4fa",
#'     NA_character_,
#'     "00-0033873",
#'     NA_character_,
#'     "32013030-2d30-3032-3739-3434d4d3846d"
#'   )
#' ))
#' }
decode_player_ids <- function(pbp, ..., fast = TRUE) {
  id_cols <- intersect(
    c("passer_id", "rusher_id", "receiver_id", "id", "fantasy_id"),
    names(pbp)
  )
  id_cols <- c(id_cols, grep("player_id$", names(pbp), value = TRUE))
  if (nrow(pbp) == 0 || length(id_cols) == 0) {
    cli_message("Nothing to do. Return passed data frame.")
    return(pbp)
  }

  # need newer version of nflreadr to use load_players
  rlang::check_installed("nflreadr (>= 1.3.0)", "to decode player IDs.")

  if (isFALSE(fast)) {
    if (nrow(pbp) > 1000 && is_sequential() && is_verbose()) {
      cli::cli_alert_info(c(
        "It is recommended to use parallel processing when trying to to decode big data frames.",
        "Please consider running {.code future::plan(\"multisession\")}! ",
        "Will go on sequentially..."
      ))
    }
    decode_gsis <- decode_ids
  } else if (isTRUE(fast)) {
    rlang::check_installed("gsisdecoder", "to run fast decoding of player IDs.")
    decode_gsis <- gsisdecoder::decode_ids
  }

  cli_message("Decode player ids...", .cli_fct = cli::cli_ul)

  # an empty table if the download failed
  players <- stats_load_players()
  has_players <- nrow(players) > 0 &&
    all(c("gsis_id", "esb_id") %chin% names(players))
  if (has_players) {
    id_vector <- players$gsis_id
    names(id_vector) <- players$esb_id
  } else {
    warn_players_not_loaded()
  }

  decode_one <- function(id) {
    # this means it's gsis ID. 30 30 2d 30 30 translates to 00-00
    is_gsis <- stringi::stri_sub(id, 5, 16) == "3030-2d30-30"
    # if it's not gsis, it is likely elias. We drop names to avoid confusion
    is_elias <- nchar(id) == 36
    elias_id <- if (has_players) {
      unname(id_vector[extract_elias(id, decoder = decode_gsis)])
    } else {
      id
    }
    data.table::fcase(
      is.na(id),
      NA_character_,
      is_gsis,
      decode_gsis(id),
      is_elias,
      elias_id,
      default = id
    )
  }

  by_ref <- in_pipeline(pbp, ...)
  d <- if (by_ref) pbp else as_pbp_dt(pbp)

  # The same ids show up many times in many columns, so we decode every unique
  # id only once
  ids <- unique(unlist(lapply(id_cols, function(col) d[[col]])))
  decoded <- decode_one(ids)
  data.table::set(
    d,
    j = id_cols,
    value = lapply(id_cols, function(col) decoded[match(d[[col]], ids)])
  )

  cli_message(
    "Decoding of player ids completed",
    .cli_fct = cli::cli_alert_success
  )

  if (by_ref) d else as_input_type(d, pbp)
}

# Without the players data, Elias IDs can't be decoded. On CI (e.g. the jobs that
# publish the pbp) that's an error, because nobody sees a warning there before
# the data is published.
warn_players_not_loaded <- function(call = rlang::caller_env()) {
  msg <- "Can't load the players data with {.fun nflreadr::load_players}."
  retry <- "Check your internet connection, run \\
    {.run nflreadr::clear_cache()} and try again."
  if (is_ci()) {
    cli::cli_abort(
      c(
        msg,
        "x" = "Player IDs that can only be decoded with it (Elias IDs) would \\
        stay undecoded. This is an error on CI.",
        "i" = retry
      ),
      call = call
    )
  }
  cli::cli_warn(c(
    msg,
    "x" = "Player IDs that can only be decoded with it (Elias IDs) are left \\
    as they are.",
    "i" = retry
  ))
}

# GitHub Actions and other CI services set the environment variable CI
is_ci <- function() isTRUE(as.logical(Sys.getenv("CI")))

decode_ids <- function(var) {
  furrr::future_map_chr(var, convert_to_gsis_id)
}

convert_to_gsis_id <- function(new_id) {
  if (is.na(new_id) || stringi::stri_length(new_id) != 36) {
    ret <- new_id
  } else {
    to_decode <- new_id |>
      stringi::stri_sub(5, -9) |>
      stringi::stri_replace_all_fixed("-", "")
    hex_raw <- sapply(seq(1, nchar(to_decode), by = 2), function(x) {
      substr(to_decode, x, x + 1)
    })
    ret <- rawToChar(as.raw(strtoi(hex_raw, 16L)))
  }
  return(ret)
}

extract_elias <- function(smart_id, decoder) {
  name_abbr <- decoder(smart_id) |> substr(1, 3)
  id_no <- stringi::stri_replace_all_fixed(smart_id, "-", "") |>
    stringi::stri_sub(11, 16)
  elias_id <- paste0(name_abbr, id_no)
  elias_id
}
