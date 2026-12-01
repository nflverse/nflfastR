test_that("decode_player_ids doesn't change its input and keeps its type", {
  skip_if_not_installed("gsisdecoder")
  skip_if_offline("github.com")
  expect_input_unchanged(decode_player_ids)
})

test_that("decode_player_ids returns data without rows or ID columns unchanged", {
  local_mocked_bindings(stats_load_players = \() stop("not needed"))
  no_rows <- data.frame(passer_id = character())
  no_ids <- data.frame(play_id = 1)
  expect_identical(
    suppressMessages(decode_player_ids(data.frame())),
    data.frame()
  )
  expect_identical(suppressMessages(decode_player_ids(no_rows)), no_rows)
  expect_identical(suppressMessages(decode_player_ids(no_ids)), no_ids)
})

test_that("decode_player_ids leaves Elias IDs alone (but fails on CI) if load_players fails", {
  skip_if_not_installed("gsisdecoder")
  local_mocked_bindings(stats_load_players = \() data.table::data.table())
  withr::local_options(nflfastR.verbose = FALSE)
  withr::local_envvar(CI = NA)
  # GSIS ID, Elias ID, decoded ID, missing ID
  ids <- data.frame(
    id = c(
      "32013030-2d30-3033-3338-3733fa30c4fa",
      "32004d41-4837-3137-3838-41a9f6d8a9b1",
      "00-0033873",
      NA
    )
  )
  expect_snapshot(decoded <- decode_player_ids(ids))
  expect_identical(
    decoded$id,
    c("00-0033873", ids$id[2], "00-0033873", NA)
  )

  withr::local_envvar(CI = "true")
  expect_snapshot(decode_player_ids(ids), error = TRUE)
})
