# NFL Stats Variables

The variables returned by
[`calculate_stats()`](https://nflfastr.com/reference/calculate_stats.md)
are described in the **[nflverse data
dictionary](https://nflverse.com/dictionary/)**. There is one table for
each combination of `stat_type` and `summary_level`:

- [player stats by
  week](https://nflverse.com/dictionary/#player_stats_week)
- [player stats by
  season](https://nflverse.com/dictionary/#player_stats_reg)
- [team stats by week](https://nflverse.com/dictionary/#team_stats_week)
- [team stats by
  season](https://nflverse.com/dictionary/#team_stats_reg)

## Differences from the deprecated functions

Compared to the old `calculate_player_stats*()` functions that have been
deprecated, practically all variables (and their names) have been
preserved. However, there are a few differences. These are

- `recent_team`: renamed to `team` (recent team in weekly data never
  made sense)
- `interceptions`: renamed to `passing_interceptions` (all passing stats
  have the passing prefix)
- `sacks`: renamed to `sacks_suffered` (to make clear it’s not on
  defensive side)
- `sack_yards`: renamed to `sack_yards_lost` (to make clear it’s not on
  defensive side)
- `dakota`: not implemented at the moment
- `def_tackles`: there is `def_tackles_solo` and
  `def_tackles_with_assist`
- `def_fumble_recovery_own`: renamed to `fumble_recovery_own` (it is not
  exclusive to defense)
- `def_fumble_recovery_yards_own`: renamed to
  `fumble_recovery_yards_own` (it is not exclusive to defense)
- `def_fumble_recovery_opp`: renamed to `fumble_recovery_opp` (it is not
  exclusive to defense)
- `def_fumble_recovery_yards_opp`: renamed to
  `fumble_recovery_yards_opp` (it is not exclusive to defense)
- `def_safety`: renamed to `def_safeties` (we use plural everywhere)
- `def_penalty`: renamed to `penalties` (it is not exclusive to defense)
- `def_penalty_yards`: renamed to `penalty_yards` (it is not exclusive
  to defense)
