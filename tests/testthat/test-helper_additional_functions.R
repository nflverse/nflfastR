test_that("clean_pbp doesn't change its input and returns a tibble", {
  expect_input_unchanged(clean_pbp, same_class = FALSE)
  expect_s3_class(clean_pbp(pbp_input_types()$data.table), "tbl_df")
})

test_that("add_qb_epa doesn't change its input and keeps its type", {
  expect_input_unchanged(add_qb_epa)
})

test_that("add_qb_epa only needs location and defteam if they matter", {
  pbp <- pbp_input_types()$data.frame
  # first downs in a game that wasn't at a neutral site
  pbp <- pbp[
    pbp$game_id == "2019_01_GB_CHI" &
      pbp$complete_pass %in% 1 &
      pbp$first_down %in% 1,
  ]
  pbp$fumble_lost <- 1
  reduced <- pbp[setdiff(names(pbp), c("location", "defteam"))]
  reduced$location_id <- NA
  expect_equal(add_qb_epa(reduced)$qb_epa, add_qb_epa(pbp)$qb_epa)
})

test_that("a fourth-down fumble uses the other team's home field", {
  p <- subset(load_expected_pbp(), complete_pass == 1 & location == "Home")
  p$down <- 4
  p$fumble_lost <- 1
  p$yards_gained <- 0
  p$ydstogo <- 1
  reduced <- p
  reduced$defteam <- NULL
  reduced$location <- NA_character_
  expect_equal(add_qb_epa(reduced)$qb_epa, add_qb_epa(p)$qb_epa)
})
