test_that("the switch branches of tidy_play_stats match stat_ids", {
  loop <- Find(
    \(e) is.call(e) && identical(e[[1]], as.name("for")),
    as.list(body(tidy_play_stats))
  )
  sw <- Find(
    \(e) is.call(e) && identical(e[[1]], as.name("switch")),
    as.list(loop[[4]])
  )
  branches <- names(as.list(sw))[-(1:2)]
  expect_identical(as.integer(branches), stat_ids$stat_id)
})

test_that("games without play stats give an empty play stats table", {
  plays <- data.frame(playId = c(1, 2))
  plays$playStats <- list(NULL, data.frame())
  stats <- unnest_play_stats(plays)
  expect_identical(nrow(stats), 0L)
  play_stats <- tidy_play_stats(stats)
  expect_identical(nrow(play_stats), 0L)
  expect_type(play_stats$play_id, "integer")
})

test_that("the penalty variables are of the first penalty of a play", {
  # Two teams penalized on one play and one team penalized on the next
  stats <- data.frame(
    playId = c(1726, 1726, 1),
    statId = 93,
    yards = c(6, 10, 5),
    teamAbbr = c("IND", "DEN", "DEN"),
    player.displayName = c("X.Howard", NA, "A.Player"),
    player.esbId = c("id1", NA, "id2")
  )
  out <- tidy_play_stats(stats)
  expect_equal(out$penalty, c(1, 1))
  expect_equal(out$penalty_yards, c(6, 5))
  expect_identical(out$penalty_team, c("IND", "DEN"))
  expect_identical(out$penalty_player_name, c("X.Howard", "A.Player"))
  expect_identical(out$penalty_player_id, c("id1", "id2"))
})
