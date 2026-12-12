#' Get a Situation Report on System, nflverse Package Versions and Dependencies
#'
#' @description
#' `r lifecycle::badge("defunct")`
#'
#' This function is defunct. Please use [nflreadr::nflverse_sitrep()] instead.
#'
#' @param ... Defunct.
#' @return Nothing. The function is defunct.
#' @keywords internal
#' @export
report <- function(...) {
  lifecycle::deprecate_stop(
    "5.2.0",
    "report()",
    "nflreadr::nflverse_sitrep()"
  )
}
