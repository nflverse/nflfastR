# Get NFL Play by Play Data

Load and parse NFL play-by-play data and add all of the original
nflfastR variables. As nflfastR now provides multiple functions which
add information to the output of this function, it is recommended to use
[`build_nflfastR_pbp`](https://nflfastr.com/reference/build_nflfastR_pbp.md)
instead.

## Usage

``` r
fast_scraper(
  game_ids,
  dir = getOption("nflfastR.raw_directory", default = NULL),
  ...,
  in_builder = FALSE
)
```

## Arguments

- game_ids:

  Vector of character ids or a data frame including the variable
  `game_id` (see details for further information).

- dir:

  Path to local directory (defaults to option "nflfastR.raw_directory")
  where nflfastR searches for raw game play-by-play data. See
  [`save_raw_pbp()`](https://nflfastr.com/reference/save_raw_pbp.md) for
  additional information.

- ...:

  Additional arguments passed to the scraping functions (for internal
  use)

- in_builder:

  If `TRUE`, the final message will be suppressed (for usage inside of
  [`build_nflfastR_pbp`](https://nflfastr.com/reference/build_nflfastR_pbp.md)).

## Value

Data frame where each individual row represents a single play for all
passed game_ids. The variables are described in the [nflverse data
dictionary](https://nflverse.com/dictionary/#pbp), which also includes
the variables added by the other functions that
[`build_nflfastR_pbp()`](https://nflfastr.com/reference/build_nflfastR_pbp.md)
runs.

## Details

To load valid game_ids please use
[`nflreadr::load_schedules()`](https://nflreadr.nflverse.com/reference/load_schedules.html)
(the function can directly handle the output of that function).

## See also

For information on parallel processing and progress updates please see
[nflfastR](https://nflfastr.com/reference/nflfastR-package.md).

[`build_nflfastR_pbp()`](https://nflfastr.com/reference/build_nflfastR_pbp.md),
[`save_raw_pbp()`](https://nflfastr.com/reference/save_raw_pbp.md)

## Examples

``` r
# \donttest{
# Get pbp data for two games
try({# to avoid CRAN test problems
fast_scraper(c("2019_01_GB_CHI", "2013_21_SEA_DEN"))
})
#> ℹ It is recommended to use parallel processing when trying to load multiple games.Please consider running `future::plan("multisession")`! Will go on sequentially...
#> ✔ 19:25:53 | Download finished. Adding variables...
#> ✔ 19:25:53 | added game variables
#> ✔ 19:25:53 | added nflscrapR variables
#> ✔ 19:25:53 | added ep variables
#> ✔ 19:25:53 | added air_yac_ep variables
#> ✔ 19:25:53 | added wp variables
#> ✔ 19:25:53 | added air_yac_wp variables
#> ✔ 19:25:53 | added cp and cpoe
#> ✔ 19:25:53 | added fixed drive variables
#> ✔ 19:25:53 | added series variables
#> ✔ 19:25:53 | Procedure completed.
#> ── nflverse play by play ───────────────────────────────────────────────────────
#> ℹ Data updated: 2027-01-01 19:25:53 UTC
#> # A tibble: 337 × 339
#>    play_id game_id     old_game_id home_team away_team season_type  week posteam
#>      <dbl> <chr>       <chr>       <chr>     <chr>     <chr>       <int> <chr>  
#>  1       1 2013_21_SE… 2014020200  DEN       SEA       POST           21 NA     
#>  2      37 2013_21_SE… 2014020200  DEN       SEA       POST           21 DEN    
#>  3      61 2013_21_SE… 2014020200  DEN       SEA       POST           21 DEN    
#>  4      83 2013_21_SE… 2014020200  DEN       SEA       POST           21 DEN    
#>  5     119 2013_21_SE… 2014020200  DEN       SEA       POST           21 SEA    
#>  6     141 2013_21_SE… 2014020200  DEN       SEA       POST           21 SEA    
#>  7     162 2013_21_SE… 2014020200  DEN       SEA       POST           21 SEA    
#>  8     183 2013_21_SE… 2014020200  DEN       SEA       POST           21 SEA    
#>  9     210 2013_21_SE… 2014020200  DEN       SEA       POST           21 SEA    
#> 10     232 2013_21_SE… 2014020200  DEN       SEA       POST           21 SEA    
#> # ℹ 327 more rows
#> # ℹ 331 more variables: posteam_type <chr>, defteam <chr>, side_of_field <chr>,
#> #   yardline_100 <dbl>, game_date <chr>, quarter_seconds_remaining <dbl>,
#> #   half_seconds_remaining <dbl>, game_seconds_remaining <dbl>,
#> #   game_half <chr>, quarter_end <dbl>, drive <dbl>, sp <dbl>, qtr <dbl>,
#> #   down <dbl>, goal_to_go <dbl>, time <chr>, yrdln <chr>, ydstogo <dbl>,
#> #   ydsnet <dbl>, desc <chr>, play_type <chr>, yards_gained <dbl>, …


# It is also possible to directly use the
# output of `nflreadr::load_schedules()` as input
try({# to avoid CRAN test problems
nflreadr::load_schedules(2020) |>
  subset(game_type %in% c("CON", "SB")) |>
  fast_scraper()
})
#> ℹ It is recommended to use parallel processing when trying to load multiple games.Please consider running `future::plan("multisession")`! Will go on sequentially...
#> ✔ 19:25:54 | Download finished. Adding variables...
#> ✔ 19:25:54 | added game variables
#> ✔ 19:25:54 | added nflscrapR variables
#> ✔ 19:25:54 | added ep variables
#> ✔ 19:25:54 | added air_yac_ep variables
#> ✔ 19:25:54 | added wp variables
#> ✔ 19:25:54 | added air_yac_wp variables
#> ✔ 19:25:54 | added cp and cpoe
#> ✔ 19:25:54 | added fixed drive variables
#> ✔ 19:25:54 | added series variables
#> ✔ 19:25:54 | Procedure completed.
#> ── nflverse play by play ───────────────────────────────────────────────────────
#> ℹ Data updated: 2027-01-01 19:25:54 UTC
#> # A tibble: 539 × 339
#>    play_id game_id     old_game_id home_team away_team season_type  week posteam
#>      <dbl> <chr>       <chr>       <chr>     <chr>     <chr>       <int> <chr>  
#>  1       1 2020_20_BU… 2021012401  KC        BUF       POST           20 NA     
#>  2      42 2020_20_BU… 2021012401  KC        BUF       POST           20 BUF    
#>  3      57 2020_20_BU… 2021012401  KC        BUF       POST           20 BUF    
#>  4      78 2020_20_BU… 2021012401  KC        BUF       POST           20 BUF    
#>  5     102 2020_20_BU… 2021012401  KC        BUF       POST           20 BUF    
#>  6     123 2020_20_BU… 2021012401  KC        BUF       POST           20 BUF    
#>  7     145 2020_20_BU… 2021012401  KC        BUF       POST           20 BUF    
#>  8     174 2020_20_BU… 2021012401  KC        BUF       POST           20 BUF    
#>  9     207 2020_20_BU… 2021012401  KC        BUF       POST           20 BUF    
#> 10     236 2020_20_BU… 2021012401  KC        BUF       POST           20 BUF    
#> # ℹ 529 more rows
#> # ℹ 331 more variables: posteam_type <chr>, defteam <chr>, side_of_field <chr>,
#> #   yardline_100 <dbl>, game_date <chr>, quarter_seconds_remaining <dbl>,
#> #   half_seconds_remaining <dbl>, game_seconds_remaining <dbl>,
#> #   game_half <chr>, quarter_end <dbl>, drive <dbl>, sp <dbl>, qtr <dbl>,
#> #   down <dbl>, goal_to_go <dbl>, time <chr>, yrdln <chr>, ydstogo <dbl>,
#> #   ydsnet <dbl>, desc <chr>, play_type <chr>, yards_gained <dbl>, …

# }
```
