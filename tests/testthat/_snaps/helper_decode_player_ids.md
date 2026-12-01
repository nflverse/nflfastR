# decode_player_ids leaves Elias IDs alone (but fails on CI) if load_players fails

    Code
      decoded <- decode_player_ids(ids)
    Condition
      Warning:
      Can't load the players data with `nflreadr::load_players()`.
      x Player IDs that can only be decoded with it (Elias IDs) are left as they are.
      i Check your internet connection, run `nflreadr::clear_cache()` and try again.

---

    Code
      decode_player_ids(ids)
    Condition
      Error in `decode_player_ids()`:
      ! Can't load the players data with `nflreadr::load_players()`.
      x Player IDs that can only be decoded with it (Elias IDs) would stay undecoded. This is an error on CI.
      i Check your internet connection, run `nflreadr::clear_cache()` and try again.

