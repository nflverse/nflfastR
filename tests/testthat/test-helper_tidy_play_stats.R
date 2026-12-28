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

test_that("yards_gained includes credited lateral yards, even on penalty plays", {
  stats <- data.frame(
    playId = rep(1:4, c(5, 3, 2, 4)),
    statId = c(15, 21, 23, 23, 93, 10, 12, 93, 10, 12, 10, 12, 12, 93),
    yards = c(-3, 7, -8, -2, 0, 25, 5, 0, 5, 5, 5, 2, 3, 0),
    teamAbbr = "BAL",
    player.displayName = NA_character_,
    player.esbId = NA_character_
  )
  plays <- tidy_play_stats(stats)
  expect_identical(plays$yards_gained, c(-3, 30, 10, 10))
  expect_identical(plays$lateral_rushing_yards, c(NA, 5, 5, 3))
})

test_that("a penalized pass needs a lateral to override receiving yards", {
  stats <- data.frame(
    playId = c(1, 1, 2, 2, 2, 3, 3, 3, 3),
    statId = c(15, 21, 15, 21, 93, 15, 21, 23, 93),
    yards = c(13, 12, 13, 12, 5, 42, 12, NA, 8),
    teamAbbr = "IND",
    player.displayName = NA_character_,
    player.esbId = NA_character_
  )
  expect_identical(tidy_play_stats(stats)$yards_gained, c(13, 12, 42))
})
