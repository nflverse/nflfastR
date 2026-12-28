test_that("build_nflfastR_pbp works (local data)", {
  # Uses locally available raw data, so it can't break because of failed
  # downloads. It only runs on CRAN, where the regression games test below is
  # skipped. Everywhere else the regression games test covers it.
  skip_if_not(is_on_cran(), "runs only on CRAN")
  pbp <- load_test_pbp()
  expect_s3_class(pbp, "nflverse_data")
  expect_pbp_unchanged(pbp, load_expected_pbp(), diff_name = "pbp_local")
})

test_that("build_nflfastR_pbp works (outside CRAN)", {
  # Same as above, but with downloaded raw data
  skip_on_cran()
  skip_if_offline("github.com")

  pbp <- load_test_pbp(dir = NULL)
  expect_pbp_unchanged(pbp, load_expected_pbp(), diff_name = "pbp_download")
})

test_that("build_nflfastR_pbp is quiet with option nflfastR.verbose = FALSE", {
  skip_if_not_installed("gsisdecoder")
  withr::local_options(nflfastR.verbose = FALSE)
  g <- readRDS(file.path(test_dir, "games.rds"))
  expect_no_message(
    build_nflfastR_pbp(game_ids, dir = test_dir, games = g, rules = FALSE)
  )
})

test_that("build_nflfastR_pbp() shows warnings of the build steps", {
  local_mocked_bindings(
    add_cp = function(pbp) {
      warning("a warning of add_cp()")
      pbp
    }
  )
  g <- readRDS(file.path(test_dir, "games.rds"))
  expect_warning(
    suppressMessages(build_nflfastR_pbp(
      "2019_01_GB_CHI",
      dir = test_dir,
      games = g
    )),
    "a warning of add_cp"
  )
})

test_that("the builder skips the models when filtering removes every row", {
  plays <- get_pbp_nfl("2019_01_GB_CHI", dir = test_dir)
  local_mocked_bindings(load_game = function(...) plays[0, ])
  games <- readRDS(test_path("games.rds"))
  pbp <- build_nflfastR_pbp("2019_01_GB_CHI", games = games, decode = FALSE)
  expect_s3_class(pbp, "nflverse_data")
  expect_equal(nrow(pbp), 0L)
  expect_identical(names(pbp), names(load_expected_pbp()))

  no_yac <- build_nflfastR_pbp(
    "2019_01_GB_CHI",
    games = games,
    add_xyac = FALSE
  )
  expect_named(no_yac, names(pbp)[!startsWith(names(pbp), "xyac_")])

  scraped <- fast_scraper("2019_01_GB_CHI", games = games)
  expect_contains(names(scraped), c("desc", "ep", "wp"))
  expect_disjoint(names(scraped), c("play_description", "qb_epa"))
})

test_that("build_nflfastR_pbp skips xyac with add_xyac = FALSE", {
  g <- readRDS(file.path(test_dir, "games.rds"))
  pbp <- build_nflfastR_pbp(
    game_ids,
    dir = test_dir,
    games = g,
    add_xyac = FALSE,
    decode = FALSE
  ) |>
    suppressMessages()
  expected <- load_expected_pbp()
  xyac_cols <- grep("^xyac_", names(expected), value = TRUE)
  expect_length(intersect(xyac_cols, names(pbp)), 0)
  expect_identical(nrow(pbp), nrow(expected))
})

test_that("default_play is synced with build_nflfastR_pbp", {
  # `default_play` is a table of 1 row that initializes the data table in pbp
  # DBs, so it must match the column names and types of build_nflfastR_pbp()
  pbp <- strip_nflverse_attributes(load_test_pbp())
  expect_identical(
    vapply(default_play, class, character(1)),
    vapply(pbp, class, character(1))
  )
})

test_that("build_nflfastR_pbp output is unchanged for the regression games", {
  # The regression games are ~100 games picked to cover (almost) every
  # condition in the parser, see data-raw/test_game_selection/. Their raw files
  # and expected output are downloaded from a GitHub release (see
  # helper-regression.R), so the test is skipped on CRAN and offline.
  # For what to do when this test fails and how to update the expected
  # output, see data-raw/test_game_selection/README.md
  skip_on_cran()
  skip_if_offline("github.com")
  skip_if_not_installed("gsisdecoder")

  reg <- regression_data(test_path("regression_data.dcf"))
  skip_if(is.null(reg), "download of regression test data failed")

  exp <- readRDS(reg$expected)
  pbp <- build_nflfastR_pbp(
    unique(exp$game_id),
    dir = reg$raw_dir,
    games = readRDS(reg$games),
    rules = FALSE
  ) |>
    suppressMessages()

  expect_pbp_unchanged(pbp, exp, diff_name = "regression")
})
