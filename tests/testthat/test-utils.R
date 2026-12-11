test_that("squish collapses the same white space as str_squish", {
  x <- c(" a\u000b\u0085b  c\t\n", " ", "", NA)
  expect_identical(squish(x), c("a b c", "", "", NA))
})

test_that("load_booster loads a model once", {
  withr::defer(rm(list = "test", envir = nflfastR_cache))
  b <- load_booster("test", xpass_model$trees_raw, "test model")
  expect_s3_class(b, "xgb.Booster")
  # cached: the raw vector isn't used again
  expect_identical(
    load_booster("test", stop("not cached"), "test model"),
    b
  )
})

test_that("load_booster names the model and the xgboost versions", {
  expect_snapshot(
    load_booster("test_error", stop("boom"), "test model", "0.0.1"),
    error = TRUE,
    transform = \(x) {
      gsub(
        as.character(packageVersion("xgboost")),
        "<installed>",
        x,
        fixed = TRUE
      )
    }
  )
  expect_snapshot(
    load_booster("test_error", stop("boom"), "test model"),
    error = TRUE
  )
  expect_null(nflfastR_cache$test_error)
})

test_that("fetch_raw reads the local file and errors if it is missing", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "2021"))
  saveRDS(list(x = 1), file.path(dir, "2021", "2021_01_DAL_TB.rds"))
  expect_identical(fetch_raw("2021_01_DAL_TB", dir = dir), list(x = 1))
  expect_snapshot(
    fetch_raw("2021_02_DAL_LAC", dir = dir),
    error = TRUE,
    transform = \(x) gsub(dir, "<dir>", x, fixed = TRUE)
  )
})

test_that("is_valid_game_id checks season, week and teams", {
  expect_identical(
    is_valid_game_id(c(
      "2021_02_LAC_KC",
      "2002_17_OAK_SD",
      "Hello World",
      "2028_01_LAC_JAX",
      "2022_27_LAC_BUF",
      "2021_02_LAC_KAC"
    )),
    c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE)
  )
})

test_that("cli_message interpolates in the caller and respects verbose", {
  f <- function() {
    n <- 2
    cli_message(
      "{n} season{?s} \\
      and more",
      .cli_fct = cli::cli_ul
    )
    cli_message("done", .cli_fct = cli::cli_alert_success)
    cli_message("careful", .cli_fct = cli::cli_alert_warning)
  }
  mask_time <- \(x) gsub("[0-9]{2}:[0-9]{2}:[0-9]{2}", "<time>", x)
  withr::local_options(nflfastR.verbose = TRUE)
  expect_snapshot(f(), transform = mask_time)
  withr::local_options(nflfastR.verbose = FALSE)
  expect_snapshot(f(), transform = mask_time)
})
